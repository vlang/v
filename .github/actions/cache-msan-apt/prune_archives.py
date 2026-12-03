"""Validate restored packages and prefetch missing archives from the APT plan."""

from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
import hashlib
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import tempfile
import threading
import time


def matches_archive(archive, checksums):
    if not checksums or archive.is_symlink() or not archive.is_file():
        return False
    digest = hashlib.sha256()
    try:
        with archive.open("rb") as package:
            for block in iter(lambda: package.read(1024 * 1024), b""):
                digest.update(block)
    except OSError:
        return False
    return digest.hexdigest() in checksums


def prefetch_missing(cache, expected, missing):
    helper = shutil.which("apt-helper")
    plan = cache / "plan"
    if len(missing) < 2 or not helper or not plan.is_file():
        return
    downloads = {}
    for line in plan.read_text(encoding="ascii").splitlines():
        uri, name, size, checksum = shlex.split(line)
        if name in missing and checksum.startswith("SHA256:") and checksum[7:] in expected[name]:
            downloads.setdefault(name, (int(size), uri, checksum))
    if len(downloads) < 2:
        return

    # Leave time for the normal APT mirror fallback when a download stalls.
    deadline = time.monotonic() + 25
    stop = threading.Event()
    original_count = len(missing)
    archives = cache / "archives"
    partial = archives / "partial"
    with tempfile.TemporaryDirectory(dir=cache) as temporary, ThreadPoolExecutor(max_workers=3) as pool:
        def fetch(name):
            seconds = deadline - time.monotonic()
            if stop.is_set() or seconds < 0.001:
                return False
            size, uri, checksum = downloads[name]
            target = Path(temporary) / name
            try:
                result = subprocess.run(
                    ["timeout", "--kill-after=1s", f"{seconds:.3f}s", helper,
                     "-o", "Acquire::Retries=0", "-o", "Acquire::http::Timeout=12",
                     "-o", "Acquire::https::Timeout=12", "download-file", uri, str(target), checksum],
                    stdout=subprocess.DEVNULL,
                )
                if result.returncode == 0:
                    target.replace(archives / name)
                    return True
                if (result.returncode in (124, 137) and not target.is_symlink() and target.is_file()
                        and 0 < target.stat().st_size < size and not partial.is_symlink()):
                    # Leave incomplete files where APT can resume and verify them.
                    partial.mkdir(exist_ok=True)
                    resume_target = partial / name
                    if not resume_target.exists():
                        os.link(target, resume_target)
            except OSError as error:
                print(f"APT parallel prefetch unavailable: {error}", file=sys.stderr)
            stop.set()
            return False

        # Start large archives while the other workers have more downloads to overlap.
        ordered = sorted(downloads, key=lambda name: downloads[name][0], reverse=True)
        results = pool.map(fetch, ordered)
        missing.difference_update(name for name, ok in zip(ordered, results) if ok)
    if len(missing) < original_count:
        print(f"APT parallel prefetch left {len(missing)} archive(s) for APT", file=sys.stderr)


def main():
    cache = Path(sys.argv[1])
    expected = defaultdict(set)
    with (cache / "manifest").open(encoding="ascii") as manifest:
        for line in manifest:
            digest, filename = line.split()
            expected[filename].add(digest)
    missing = set(expected)
    for archive in (cache / "archives").iterdir():
        if archive.name.startswith(".") or not archive.name.endswith(".deb"):
            continue
        if matches_archive(archive, expected.get(archive.name)):
            missing.discard(archive.name)
        else:
            archive.unlink(missing_ok=True)
    try:
        prefetch_missing(cache, expected, missing)
    except (OSError, ValueError) as error:
        print(f"APT parallel prefetch unavailable: {error}", file=sys.stderr)
    print(len(missing))


if __name__ == "__main__":
    main()
