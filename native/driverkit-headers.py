"""Stage only the v8 client headers pinned by Kanata 1.13.0."""
from hashlib import sha256
from pathlib import Path
import tarfile
from urllib.request import urlopen

root = Path("build/driverkit")
root.mkdir(parents=True, exist_ok=True)
archive = root / "kanata.crate"
if not archive.exists():
    with urlopen("https://static.crates.io/crates/karabiner-driverkit/karabiner-driverkit-0.4.0.crate",
                 timeout=60) as response:
        data = response.read()
else:
    data = archive.read_bytes()
if sha256(data).hexdigest() != "4f670d53bddbec6ca268f774aabbe22a14a5a8d7c76108337e4751e374dd5973":
    raise SystemExit("Unexpected karabiner-driverkit 0.4.0 checksum")
if not archive.exists():
    archive.write_bytes(data)
prefix = "karabiner-driverkit-0.4.0/c_src/Karabiner-DriverKit-VirtualHIDDevice/"
with tarfile.open(archive) as source:
    for entry in source:
        if not entry.isfile() or not entry.name.startswith(prefix):
            continue
        name = entry.name[len(prefix):]
        if not name.startswith(("include/", "vendor/vendor/include/", "src/Daemon/vendor/include/")):
            continue
        if ".." in Path(name).parts:
            raise SystemExit("Invalid header path")
        target = root / "sdk" / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(source.extractfile(entry).read())
