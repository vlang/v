"""Validate restored packages and prefetch missing archives from the APT plan."""

from collections import defaultdict, deque
from concurrent.futures import ThreadPoolExecutor
from enum import Enum, auto
import hashlib
import os
from pathlib import Path
import re
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
from threading import Lock
import time


class FetchResult(Enum):
    COMPLETE = auto()
    FAILED = auto()
    DEADLINE = auto()
    MIRROR_FAILURE = auto()
    SLOW_TRANSFER = auto()


MIRROR_HTTP_FAILURE = re.compile(r"^e: failed to fetch \S+[ \t]+(?:404|408|429|500|502|503|504)(?:[ \t]|$)", re.M)
MIN_SLOW_SAMPLE_SECONDS = 12
SLOW_SAMPLE_INTERVAL_SECONDS = 3
SLOW_ARCHIVE_RATE = 128 * 1024
MIN_SLOW_REMAINING_SECONDS = 10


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


def slow_archive_rate(received, size, elapsed):
    if 0 < received < size and elapsed >= MIN_SLOW_SAMPLE_SECONDS:
        rate = received / elapsed
        if rate < SLOW_ARCHIVE_RATE and (size - received) / rate > MIN_SLOW_REMAINING_SECONDS:
            return rate
    return None


def downloaded_bytes(target):
    return target.stat().st_size if not target.is_symlink() and target.is_file() else 0


def run_archive_download(command, options, should_switch):
    if should_switch is None:
        return subprocess.run(command, **options)
    with subprocess.Popen(command, **options) as process:
        delay = MIN_SLOW_SAMPLE_SECONDS
        while True:
            try:
                _, stderr = process.communicate(timeout=delay)
                break
            except subprocess.TimeoutExpired:
                if should_switch():
                    # Ask GNU timeout to expire now, using its normal process-group cleanup.
                    process.send_signal(signal.SIGALRM)
                    _, stderr = process.communicate()
                    break
                # Another archive may finish after the first check.
                delay = SLOW_SAMPLE_INTERVAL_SECONDS
    return subprocess.CompletedProcess(command, process.returncode, stderr=stderr)


def prefetch_missing(cache, expected, missing):
    """Prefetch missing archives and report when the remaining downloads should switch mirrors."""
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
    missing_lock = Lock()
    options = dict(stdout=subprocess.DEVNULL, stderr=subprocess.PIPE, text=True, errors="replace",
                   env=dict(os.environ, LC_ALL="C"))
    with tempfile.TemporaryDirectory(dir=cache) as temporary, ThreadPoolExecutor(max_workers=workers) as pool:
        def fetch(name):
            started = time.monotonic()
            seconds = deadline - started
            if seconds < 0.001:
                return FetchResult.FAILED
            size, uri, checksum = downloads[name]
            target = Path(temporary) / name

            def should_switch_mirror():
                with missing_lock:
                    if missing != {name}:
                        return False
                rate = slow_archive_rate(downloaded_bytes(target), size, time.monotonic() - started)
                if rate is None:
                    return False
                mirrors = Path(__file__).resolve().parents[2] / "workflows" / "disable_azure_mirror.sh"
                return subprocess.run(["bash", str(mirrors), "--can-defer-regional"]).returncode == 0

            try:
                command = ["timeout", "--kill-after=1s", f"{seconds:.3f}s", helper,
                           "-o", "Acquire::Retries=0", "-o", "Acquire::http::Timeout=12",
                           "-o", "Acquire::https::Timeout=12", "download-file", uri, str(target), checksum]
                # A concurrently fetched package can become the last one still missing.
                check = should_switch_mirror if uri.startswith("mirror+file:/etc/apt/apt-mirrors.txt/") else None
                result = run_archive_download(command, options, check)
                sys.stderr.write(result.stderr)
                if result.returncode == 0:
                    target.replace(archives / name)
                    return FetchResult.COMPLETE
                received = downloaded_bytes(target)
                if 0 < received < size and not partial.is_symlink():
                    # APT leaves resumable bytes at the target and marks rejected files separately.
                    partial.mkdir(exist_ok=True)
                    resume_target = partial / name
                    if not resume_target.exists():
                        os.link(target, resume_target)
                error = result.stderr.lower()
                if ("connection timed out" in error or "connection failed [ip:" in error
                        or MIRROR_HTTP_FAILURE.search(error)):
                    return FetchResult.MIRROR_FAILURE
                if result.returncode in (124, 137):
                    rate = slow_archive_rate(received, size, time.monotonic() - started)
                    if rate is not None:
                        print(f"APT archive {name} reached the prefetch deadline at {rate / 1024:.0f} KiB/s",
                              file=sys.stderr)
                        return FetchResult.SLOW_TRANSFER
                    return FetchResult.DEADLINE
            except OSError as error:
                print(f"APT archive prefetch unavailable: {error}", file=sys.stderr)
            return FetchResult.FAILED

        # Start large archives while the other workers have more downloads to overlap.
        pending = deque(sorted(downloads, key=lambda name: downloads[name][0], reverse=True))

        def prefetch():
            while True:
                try:
                    name = pending.popleft()
                except IndexError:
                    return FetchResult.COMPLETE
                # Stop this worker on failure without interrupting the others.
                fetched = fetch(name)
                if fetched is not FetchResult.COMPLETE:
                    return fetched
                with missing_lock:
                    missing.remove(name)

        results = [pool.submit(prefetch) for _ in range(workers)]
        failed_workers = 0
        mirror_problems = (FetchResult.MIRROR_FAILURE, FetchResult.SLOW_TRANSFER)
        last_archive_should_switch = False
        for result in results:
            outcome = result.result()
            failed_workers += int(outcome is FetchResult.DEADLINE or outcome in mirror_problems)
            last_archive_should_switch = last_archive_should_switch or outcome in mirror_problems
    if len(missing) < original_count:
        print(f"APT archive prefetch left {len(missing)} archive(s) for APT", file=sys.stderr)
    # Let the last archive resume on an alternate after a mirror error or a slow transfer.
    return (
        failed_workers >= 2
        or (failed_workers == 1 and len(missing) == original_count)
        or (last_archive_should_switch and len(missing) == 1)
    )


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
    switch_mirrors = False
    try:
        switch_mirrors = prefetch_missing(cache, expected, missing)
    except (OSError, ValueError) as error:
        print(f"APT archive prefetch unavailable: {error}", file=sys.stderr)
    print(len(missing), "true" if switch_mirrors else "false")


if __name__ == "__main__":
    main()
