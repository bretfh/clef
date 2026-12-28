// Only the Karabiner output client runs privileged. No config, path arguments,
// listening socket, input capture, Lisp evaluator or dynamically loaded plugins.
#include <array>
#include <atomic>
#include <cerrno>
#include <chrono>
#include <csignal>
#include <cstdint>
#include <cstdio>
#include <poll.h>
#include <thread>
#include <unistd.h>
#include <pqrs/karabiner/driverkit/virtual_hid_device_driver/hid_report/keyboard_input.hpp>
#include <pqrs/karabiner/driverkit/virtual_hid_device_driver/hid_report/consumer_input.hpp>
#include <pqrs/karabiner/driverkit/virtual_hid_device_driver/hid_report/apple_vendor_keyboard_input.hpp>
#include <pqrs/karabiner/driverkit/virtual_hid_device_driver/hid_report/apple_vendor_top_case_input.hpp>
#include <pqrs/karabiner/driverkit/virtual_hid_device_driver/hid_report/pointing_input.hpp>
#ifndef KEYWAY_TEST_SINK
#include <pqrs/karabiner/driverkit/virtual_hid_device_driver.hpp>
#include <pqrs/karabiner/driverkit/virtual_hid_device_service.hpp>
#endif

using namespace std::chrono_literals;
namespace hid = pqrs::karabiner::driverkit::virtual_hid_device_driver::hid_report;

#ifdef KEYWAY_TEST_SINK
// Keep the real v8 report types and pipe protocol in the Linux test build.
struct Sink {
  bool ready() const { return true; }
  void post(const hid::keyboard_input& r) {
    std::fprintf(stderr, "key %u", unsigned(r.modifiers.get_raw_value()));
    for (auto k : r.keys.get_raw_value()) if (k) std::fprintf(stderr, " %u", unsigned(k));
    std::fputc('\n', stderr);
  }
  void post(const hid::pointing_input& r) {
    std::fprintf(stderr, "pointer %u %d %d %d %d\n", unsigned(r.buttons.get_raw_value()),
                 int8_t(r.x), int8_t(r.y), int8_t(r.horizontal_wheel), int8_t(r.vertical_wheel));
  }
  template<class T> void post(const T& r) {
    std::fprintf(stderr, "aux %u\n", unsigned(r.keys.get_raw_value()[0]));
  }
};
#else
namespace service = pqrs::karabiner::driverkit::virtual_hid_device_service;

struct Dispatcher {
  Dispatcher() { pqrs::dispatcher::extra::initialize_shared_dispatcher(); }
  ~Dispatcher() { pqrs::dispatcher::extra::terminate_shared_dispatcher(); }
};

class Sink {
  std::atomic<bool> keyboard{false}, pointer{false}, failed{false};
  service::client client; // destroyed before callback state and dispatcher
public:
  Sink() {
    client.connected.connect([this] {
      service::virtual_hid_keyboard_parameters params;
      params.set_country_code(pqrs::hid::country_code::us);
      client.async_virtual_hid_keyboard_initialize(params);
      client.async_virtual_hid_pointing_initialize();
    });
    client.closed.connect([this] { failed = true; });
    client.connect_failed.connect([this](auto&&) { failed = true; });
    client.error_occurred.connect([this](auto&&) { failed = true; });
    client.driver_version_mismatched.connect([this](bool v) { if (v) failed = true; });
    client.virtual_hid_keyboard_ready.connect([this](bool v) { keyboard = v; });
    client.virtual_hid_pointing_ready.connect([this](bool v) { pointer = v; });
    client.async_start();
    auto until = std::chrono::steady_clock::now() + 6s;
    while (!failed && !ready() && std::chrono::steady_clock::now() < until)
      std::this_thread::sleep_for(10ms);
  }
  bool ready() const { return !failed && keyboard && pointer; }
  template<class T> void post(const T& report) { client.async_post_report(report); }
};
#endif

using Frame = std::array<uint8_t, 6>;
static volatile std::sig_atomic_t stopping = 0;
static void stop(int) { stopping = 1; }

// 'K', opcode, two 16-bit big-endian arguments. The Lisp engine owns
// duplicate suppression. A hardware keyboard generates no repeat reports.
struct Reports {
  hid::keyboard_input keyboard;
  hid::consumer_input consumer;
  hid::apple_vendor_keyboard_input apple;
  hid::apple_vendor_top_case_input top;
  hid::pointing_input pointer;

  template<class T> static bool key(Sink& sink, T& report, uint16_t usage, bool down) {
    if (down) report.keys.insert(usage);
    else report.keys.erase(usage);
    if (report.keys.exists(usage) != down) return false; // rollover capacity
    sink.post(report);
    return true;
  }

  bool apply(Sink& sink, const Frame& f) {
    if (f[0] != 'K') return false;
    const uint16_t a = (f[2] << 8) | f[3], b = (f[4] << 8) | f[5];
    if (f[1] == 0) return !a && !b;
    if (f[1] == 3 || f[1] == 4) {
      if (int16_t(a) < -127 || int16_t(a) > 127 ||
          int16_t(b) < -127 || int16_t(b) > 127) return false;
      auto pulse = pointer;
      if (f[1] == 3) { pulse.x = uint8_t(a); pulse.y = uint8_t(b); }
      else { pulse.horizontal_wheel = uint8_t(a); pulse.vertical_wheel = uint8_t(b); }
      sink.post(pulse);
      return true;
    }
    if ((f[1] != 1 && f[1] != 2) || !b) return false;
    const bool down = f[1] == 1;
    switch (a) {
    case 7:
      if (b < 4 || b > 0xe7) return false;
      if (b < 0xe0) return key(sink, keyboard, b, down);
      {
        auto mod = static_cast<hid::modifier>(1u << (b - 0xe0));
        if (down) keyboard.modifiers.insert(mod);
        else keyboard.modifiers.erase(mod);
        sink.post(keyboard);
        return true;
      }
    case 9:
      if (b > 16) return false;
      if (down) pointer.buttons.insert(uint8_t(b));
      else pointer.buttons.erase(uint8_t(b));
      sink.post(pointer);
      return true;
    case 0x0c: return key(sink, consumer, b, down);
    case 0xff01: return key(sink, apple, b, down);
    case 0x00ff: return key(sink, top, b, down);
    default: return false;
    }
  }

  void clear(Sink& sink) {
    sink.post(hid::keyboard_input{});
    sink.post(hid::consumer_input{});
    sink.post(hid::apple_vendor_keyboard_input{});
    sink.post(hid::apple_vendor_top_case_input{});
    sink.post(hid::pointing_input{});
  }
};

static bool serve(Sink& sink) {
  Reports reports;
  if (!sink.ready()) {
    std::fputs("Clef: Karabiner v8 keyboard and pointer did not become ready.\n", stderr);
    return false;
  }
  bool clean = false;
  Frame f{};
  size_t used = 0;
  auto last = std::chrono::steady_clock::now();
  if (write(1, "K", 1) != 1) return false;
  while (!stopping && sink.ready()) {
    pollfd fd{0, POLLIN, 0};
    int rc = poll(&fd, 1, 100);
    if (std::chrono::steady_clock::now() - last > 2s) break;
    if (!rc || (rc < 0 && errno == EINTR)) continue;
    if (rc < 0) break;
    auto n = read(0, f.data() + used, f.size() - used);
    if (n <= 0) { clean = !n && !used; break; }
    used += size_t(n);
    if (used != f.size()) continue;
    if (!reports.apply(sink, f) || !sink.ready() || write(1, "+", 1) != 1) break;
    last = std::chrono::steady_clock::now();
    used = 0;
  }
  reports.clear(sink);
  // The upstream client queues reports asynchronously. Its connection's
  // lifetime also bounds the lifetime of its virtual devices.
  std::this_thread::sleep_for(40ms);
  return clean;
}

int main(int argc, char**) {
  if (argc != 1 || isatty(0) || isatty(1)) return 2;
  std::signal(SIGPIPE, SIG_IGN);
  std::signal(SIGTERM, stop);
  std::signal(SIGINT, stop);
  try {
#ifndef KEYWAY_TEST_SINK
    if (geteuid() != 0) return 2;
    Dispatcher dispatcher;
#endif
    Sink sink;
    return serve(sink) ? 0 : 1;
  } catch (...) {
    std::fputs("Clef: virtual HID service failed.\n", stderr);
    return 1;
  }
}
