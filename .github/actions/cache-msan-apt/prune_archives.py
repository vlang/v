"""Validate restored packages and prefetch missing archives from the APT plan."""

from collections import defaultdict, deque
from concurrent.futures import ThreadPoolExecutor
import hashlib
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import tempfile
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
    """Prefetch missing archives and report repeated stalls or a stall with no progress."""
    helper = shutil.which("apt-helper")
    plan = cache / "plan"
    if not missing or not helper or not plan.is_file():
        return False
    downloads = {}
    for line in plan.read_text(encoding="ascii").splitlines():
        uri, name, size, checksum = shlex.split(line)
        if name in missing and checksum.startswith("SHA256:") and checksum[7:] in expected[name]:
            downloads.setdefault(name, (int(size), uri, checksum))
    if not downloads:
        return False

    # Keep the usual regional download budget for a single active transfer.
    # Multiple transfers leave time for an APT retry if only some of them stall.
    deadline = time.monotonic() + (60 if len(downloads) == 1 else 25)
    original_count = len(missing)
    archives = cache / "archives"
    partial = archives / "partial"
    workers = min(3, len(downloads))
    helper_env = dict(os.environ, LC_ALL="C")
    with tempfile.TemporaryDirectory(dir=cache) as temporary, ThreadPoolExecutor(max_workers=workers) as pool:
        # A None result means a connection failed or the shared deadline expired.
        def fetch(name):
            seconds = deadline - time.monotonic()
            if seconds < 0.001:
                return False
            size, uri, checksum = downloads[name]
            target = Path(temporary) / name
            try:
                result = subprocess.run(
                    ["timeout", "--kill-after=1s", f"{seconds:.3f}s", helper,
                     "-o", "Acquire::Retries=0", "-o", "Acquire::http::Timeout=12",
                     "-o", "Acquire::https::Timeout=12", "download-file", uri, str(target), checksum],
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.PIPE,
                    text=True,
                    errors="replace",
                    env=helper_env,
                )
                sys.stderr.write(result.stderr)
                if result.returncode == 0:
                    target.replace(archives / name)
                    return True
                if (not target.is_symlink() and target.is_file()
                        and 0 < target.stat().st_size < size and not partial.is_symlink()):
                    # APT leaves resumable bytes at the target and marks rejected files separately.
                    partial.mkdir(exist_ok=True)
                    resume_target = partial / name
                    if not resume_target.exists():
                        os.link(target, resume_target)
                error = result.stderr.lower()
                if (result.returncode in (124, 137) or "connection timed out" in error
                        or "connection failed [ip:" in error):
                    return None
            except OSError as error:
                print(f"APT archive prefetch unavailable: {error}", file=sys.stderr)
            return False

        # Start large archives while the other workers have more downloads to overlap.
        pending = deque(sorted(downloads, key=lambda name: downloads[name][0], reverse=True))

        def prefetch():
            completed = []
            while True:
                try:
                    name = pending.popleft()
                except IndexError:
                    return completed, False
                # Stop this worker on failure without interrupting the others.
                fetched = fetch(name)
                if not fetched:
                    return completed, fetched is None
                completed.append(name)

        results = [pool.submit(prefetch) for _ in range(workers)]
        stalled_workers = 0
        for result in results:
            completed, worker_stalled = result.result()
            missing.difference_update(completed)
            stalled_workers += int(worker_stalled)
    if len(missing) < original_count:
        print(f"APT archive prefetch left {len(missing)} archive(s) for APT", file=sys.stderr)
    return stalled_workers >= 2 or (stalled_workers == 1 and len(missing) == original_count)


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
    stalled = False
    try:
        stalled = prefetch_missing(cache, expected, missing)
    except (OSError, ValueError) as error:
        print(f"APT archive prefetch unavailable: {error}", file=sys.stderr)
    print(len(missing), "true" if stalled else "false")


if __name__ == "__main__":
    main()
