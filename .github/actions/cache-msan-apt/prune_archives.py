"""Keep restored packages whose filenames and checksums match the APT plan."""

from collections import defaultdict
import hashlib
from pathlib import Path
import sys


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
    print(len(missing))


if __name__ == "__main__":
    main()
