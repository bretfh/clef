"""Boot a disposable Linux guest with Keyway and its synthetic input fixture."""
import gzip
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess

root = Path(__file__).resolve().parents[1]


def kernel():
    if os.getenv("KEYWAY_KERNEL"):
        return Path(os.environ["KEYWAY_KERNEL"])
    for path in sorted(Path("/gnu/store").glob("*-linux-[0-9]*/bzImage"), reverse=True):
        for manifest in path.parent.glob("lib/modules/*/modules.builtin"):
            modules = manifest.read_text().splitlines()
            if all(any(m.endswith("/" + name + ".ko") for m in modules)
                   for name in ("uinput", "evdev")):
                return path
    raise SystemExit("Set KEYWAY_KERNEL to a bzImage with evdev and uinput built in")


def archive(stream):
    seen = set()

    def put(path, data=b"", mode=stat.S_IFDIR | 0o755):
        name = str(path).lstrip("/")
        if name in seen or not name:
            return
        if "/" in name:
            put(name.rsplit("/", 1)[0])
        seen.add(name)
        name = name.encode() + b"\0"
        fields = (len(seen), mode, 0, 0, 1, 0, len(data), 0, 0, 0, 0, len(name), 0)
        header = b"070701" + b"".join(b"%08x" % n for n in fields) + name
        for chunk in (header, data):
            stream.write(chunk)
            stream.write(b"\0" * (-len(chunk) % 4))

    regular = stat.S_IFREG | 0o644
    executable = stat.S_IFREG | 0o755
    for directory in ("proc", "dev", "sys", "tmp"):
        put(directory)
    for program in ("bash", "mount", "sbcl"):
        path = Path(shutil.which(program)).resolve()
        put(program, path.read_bytes(), executable)
        libs = subprocess.check_output([path], env={"LD_TRACE_LOADED_OBJECTS": "1"}, text=True)
        for lib in re.findall(r"(/[^\s]+) \(0x", libs):
            put(os.path.normpath(lib), Path(lib).read_bytes(), executable)
    home = Path(shutil.which("sbcl")).resolve().parents[1] / "lib/sbcl"
    for part in ("sbcl.core", "contrib/sb-posix.fasl"):
        put(part, (home / part).read_bytes(), regular)
    for source in ("keys", "notation", "maps", "engine", "shortcuts", "dispatch", "runtime", "linux"):
        put(source + ".lisp", (root / "src" / (source + ".lisp")).read_bytes(), regular)
    put("travel.lisp", (root / "examples/travel.lisp").read_bytes(), regular)
    put("test.lisp", (root / "tests/guest.lisp").read_bytes(), regular)
    put("init", b"""#!/bash
export HOME=/tmp SBCL_HOME=/
/mount -t proc proc /proc
/mount -t sysfs sysfs /sys
/mount -t devtmpfs devtmpfs /dev
/sbcl --core /sbcl.core --noinform --no-userinit --script /test.lisp
echo o > /proc/sysrq-trigger
while true; do read -t 1 -r || :; done
""", executable)
    put("TRAILER!!!", mode=0)


def main():
    with os.fdopen(os.memfd_create("keyway-guest"), "w+b") as ram:
        with gzip.GzipFile(fileobj=ram, mode="wb", compresslevel=1) as image:
            archive(image)
        ram.seek(0)
        command = ["qemu-system-x86_64", "-accel", "kvm" if os.access("/dev/kvm", os.W_OK)
                   else "tcg", "-m", "768", "-display", "none", "-nic", "none",
                   "-monitor", "none", "-serial", "stdio", "-no-reboot", "-kernel", kernel(),
                   "-initrd", f"/proc/self/fd/{ram.fileno()}", "-append",
                   "console=ttyS0 panic=1 quiet keyway_fixture=1"]
        result = subprocess.run(command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                pass_fds=(ram.fileno(),), timeout=75, check=True)
    print(result.stdout.decode(errors="replace"))
    if b"PASS guest evdev" not in result.stdout or b"Kernel panic" in result.stdout:
        raise SystemExit("Guest input test failed")


if __name__ == "__main__":
    main()
