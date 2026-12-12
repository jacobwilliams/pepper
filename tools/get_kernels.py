"""Download the real kernels of PEPPER's benchmarks from NAIF's generic kernels.

    pixi run get-kernels                 # into build/compare/kernels
    python tools/get_kernels.py [DIR] [--refresh]

The kernels are those of bench/compare_spicelib.py, bench/compare_anise.py and
`pixi run bench-queries` (test/core/bench_queries.f90):

    naif0012.tls                 leapseconds
    pck00011.tpc                 planetary constants (text PCK)
    de421.bsp                    planets and the Moon (DE421)
    earth_latest_high_prec.bpc   Earth orientation (ITRF93; NAIF updates it)
    moon_pa_de440_200625.bpc     Moon orientation (MOON_PA)
    moon_de440_250416.tf         Moon frames (MOON_ME, MOON_PA)

from https://naif.jpl.nasa.gov/pub/naif/generic_kernels/. A kernel already in
DIR is kept (--refresh downloads it again). Each file is written to a
temporary name and renamed when complete, so an interrupted download leaves no
partial kernel. DIR/MANIFEST.txt lists each kernel's size, SHA-256 and source:
earth_latest_high_prec.bpc changes as NAIF updates it, so results made with
different copies can differ slightly.

The Python tests and py-bench use SpiceyPy's test kernels instead (a DE405
subset, Cassini kernels), which SpiceyPy's own downloader fetches.
"""

import argparse
import hashlib
import os
import sys
import urllib.request

BASE = "https://naif.jpl.nasa.gov/pub/naif/generic_kernels"
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_DIR = os.path.join(ROOT, "build", "compare", "kernels")

# file name: path under BASE
KERNELS = {
    "naif0012.tls": "lsk/naif0012.tls",
    "pck00011.tpc": "pck/pck00011.tpc",
    "de421.bsp": "spk/planets/a_old_versions/de421.bsp",
    "earth_latest_high_prec.bpc": "pck/earth_latest_high_prec.bpc",
    "moon_pa_de440_200625.bpc": "pck/moon_pa_de440_200625.bpc",
    "moon_de440_250416.tf": "fk/satellites/moon_de440_250416.tf",
}


def sha256(path):
    """The SHA-256 of a file, as hex."""
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for block in iter(lambda: f.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def download(url, dest):
    """Download URL to DEST through a temporary file."""
    tmp = dest + ".part"
    req = urllib.request.Request(url, headers={"User-Agent": "pepper-get-kernels"})
    with urllib.request.urlopen(req, timeout=120) as r, open(tmp, "wb") as f:
        total = int(r.headers.get("Content-Length") or 0)
        done = 0
        while True:
            block = r.read(1 << 20)
            if not block:
                break
            f.write(block)
            done += len(block)
            if total and sys.stdout.isatty():
                print(f"\r  {os.path.basename(dest)}: {done * 100 // total:3d}%", end="", flush=True)
    if total and done != total:
        os.remove(tmp)
        raise IOError(f"{url}: received {done} of {total} bytes")
    os.replace(tmp, dest)
    print(f"\r  {os.path.basename(dest)}: downloaded ({done} bytes)")


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("dir", nargs="?", default=DEFAULT_DIR, help="where to put the kernels (default: %(default)s)")
    ap.add_argument("--refresh", action="store_true", help="download the kernels again, even if present")
    args = ap.parse_args()
    os.makedirs(args.dir, exist_ok=True)
    lines = []
    for name, path in KERNELS.items():
        dest = os.path.join(args.dir, name)
        url = f"{BASE}/{path}"
        if os.path.exists(dest) and not args.refresh:
            print(f"  {name}: present")
        else:
            try:
                download(url, dest)
            except Exception as e:  # noqa: BLE001 - report and stop
                print(f"\nerror: {name}: {e}", file=sys.stderr)
                return 1
        lines.append(f"{name}  {os.path.getsize(dest)}  {sha256(dest)}  {url}")
    with open(os.path.join(args.dir, "MANIFEST.txt"), "w") as f:
        f.write("# name  bytes  sha256  source\n" + "\n".join(lines) + "\n")
    print(f"kernels in {args.dir}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
