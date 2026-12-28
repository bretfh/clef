// Linux-only ABI fixture. No macOS framework, input device or root privileges.
#include <cassert>
#include <cstdint>
#include <cstring>

using Ref = uintptr_t;
using Port = uint32_t;
using Input = void(*)(Ref, uint32_t, Ref, Ref);
using Remove = void(*)(Ref, uint32_t, Ref);

static Port index_now;
static Ref context;
static Input input;
static Remove removal;
static unsigned opened, scheduled, retained, scenario;
static const Ref keyboard = 0x10000;
static const Ref identity = 0x100000001ULL;
static char property[40];

extern "C" {
void fixture_set(unsigned n) { scenario = n; }
unsigned fixture_busy() { return opened + scheduled + retained; }
Ref kCFRunLoopDefaultMode = 51;
Ref CFRunLoopGetCurrent() { return 99; }
Ref CFRetain(Ref r) { if (r == keyboard) ++retained; return r; }
void CFRelease(Ref r) { if (r == keyboard) --retained; }
Ref CFStringCreateWithCString(Ref, const char* text, unsigned) {
  std::strncpy(property, text, sizeof(property) - 1);
  return Ref(property);
}
Ref CFGetTypeID(Ref r) { return r == 0x3434 || r == 0x0100 ? 2 : 1; }
Ref CFNumberGetTypeID() { return 2; }
uint8_t CFNumberGetValue(Ref r, long kind, int64_t* out) {
  assert(kind == 4);
  *out = r;
  return 1;
}
Ref CFStringGetTypeID() { return 1; }
uint8_t CFStringGetCString(Ref r, char* buffer, long n, unsigned) {
  std::strncpy(buffer, reinterpret_cast<const char*>(r), n);
  return 1;
}
long CFArrayGetCount(Ref) { return 1; }
Ref CFArrayGetValueAtIndex(Ref, long) { return 4; }
Ref IOServiceMatching(const char* name) { return !std::strcmp(name, "IOHIDDevice"); }
unsigned IOServiceGetMatchingServices(Port, Ref, Port* iter) {
  *iter = 12;
  index_now = 0;
  return 0;
}
Port IOIteratorNext(Port) { return ++index_now <= 2 ? index_now : 0; }
unsigned IOObjectRelease(Port) { return 0; }
unsigned IORegistryEntryGetRegistryEntryID(Port p, uint64_t* id) {
  *id = identity + p - 1;
  return 0;
}
Ref IOHIDDeviceCreate(Ref, Port p) {
  if (p == 1) return CFRetain(keyboard);
  return keyboard + 1;
}
uint8_t IOHIDDeviceConformsTo(Ref, unsigned page, unsigned usage) {
  return page == 1 && usage == 6;
}
Ref IOHIDDeviceGetProperty(Ref r, Ref) {
  if (!std::strcmp(property, "VendorID")) return 0x3434;
  if (!std::strcmp(property, "ProductID")) return 0x0100;
  if (!std::strcmp(property, "Transport")) return Ref("USB");
  return r == keyboard ? Ref("Test board") : Ref("Karabiner VirtualHIDKeyboard");
}
unsigned IOHIDDeviceOpen(Ref r, unsigned flags) {
  assert(r == keyboard && flags == 1);
  if (scenario == 3) return 1;
  ++opened;
  return 0;
}
unsigned IOHIDDeviceClose(Ref, unsigned flags) {
  assert(opened == 1 && scheduled == 0 && flags == 1);
  --opened;
  return 0;
}
Ref IOHIDDeviceCopyMatchingElements(Ref, Ref, unsigned) { return 10; }
unsigned IOHIDElementGetType(Ref) { return 2; }
unsigned IOHIDDeviceGetValue(Ref, Ref, Ref* value) {
  *value = scenario == 2 ? 0x104 : 4;
  return 0;
}
Ref IOHIDValueGetElement(Ref value) { return value & 0xff; }
long IOHIDValueGetIntegerValue(Ref value) { return value >> 8; }
unsigned IOHIDElementGetUsagePage(Ref) { return 7; }
unsigned IOHIDElementGetUsage(Ref element) { return element; }
void IOHIDDeviceRegisterInputValueCallback(Ref, Input callback, Ref c) {
  assert(c == identity);
  input = callback;
  context = c;
}
void IOHIDDeviceRegisterRemovalCallback(Ref, Remove callback, Ref c) {
  assert(c == context);
  removal = callback;
}
void IOHIDDeviceScheduleWithRunLoop(Ref, Ref loop, Ref mode) {
  assert(loop == 99 && mode == 51);
  ++scheduled;
}
void IOHIDDeviceUnscheduleFromRunLoop(Ref, Ref, Ref) { --scheduled; }
int CFRunLoopRunInMode(Ref, double, uint8_t) {
  assert(scheduled && input && removal);
  input(context, 0, keyboard, 0x139); // Caps Lock -> Escape
  if (scenario == 1) removal(context, 0, keyboard);
  else if (scenario == 4) input(context, 1, keyboard, 0);
  else {
    input(context, 0, keyboard, 0x39);
    input(context, 0, keyboard, 0x1e1);
    input(context, 0, keyboard, 0x1e5);
    input(context, 0, keyboard, 0x129); // raw panic chord
  }
  return 4;
}
}
