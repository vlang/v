#!/usr/bin/env python3
"""Split the normal example builds and keep the live builds together."""

import argparse
import os
from pathlib import Path
import subprocess
import tempfile


def example_filters(targets, hot_reload_prefix):
    """Return two VTEST_ONLY filters if they select disjoint sets of targets."""
    hot_reload = {path for path in targets if path.startswith(hot_reload_prefix)}
    ordinary = sorted(set(targets) - hot_reload)
    first, second = ordinary[::2], ordinary[1::2]
    # Each hot-reload target builds twice on shard zero. Move one ordinary
    # target per live target to balance the planned build counts.
    keep = max(0, len(first) - len(hot_reload))
    second.extend(first[keep:])
    first = first[:keep]
    filters = [[hot_reload_prefix, *first], second]
    expected = [hot_reload | set(first), set(second)]
    # VTEST_ONLY uses comma-separated substrings. A project directory can
    # also match a file in the other shard, so check the actual selections.
    if any("," in path for shard in filters for path in shard):
        return None
    for shard, paths in zip(filters, expected):
        if {path for path in targets if any(part in path for part in shard)} != paths:
            return None
    return [",".join(shard) for shard in filters]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("shard", choices=("examples-0", "examples-1"))
    index = int(parser.parse_args().shard[-1])
    command = ["./v", "-silent", "build-examples"]
    env = os.environ.copy()
    with tempfile.TemporaryDirectory(prefix="msan-examples-") as tmp:
        units = Path(tmp) / "units"
        subprocess.run(command, env=dict(env, VTEST_LIST_UNITS=str(units)), check=True)
        targets = [line for line in units.read_text(encoding="utf-8").splitlines() if line]

    hot_reload_prefix = str(Path("examples/hot_reload").resolve()) + os.sep
    filters = example_filters(targets, hot_reload_prefix)
    if filters is None:
        print("The targets cannot be split with VTEST_ONLY. The first shard builds all examples.", flush=True)
        return subprocess.run(command, env=env).returncode if index == 0 else 0
    if not filters[index]:
        return 0
    env["VTEST_ONLY"] = filters[index]
    return subprocess.run(command, env=env).returncode


if __name__ == "__main__":
    raise SystemExit(main())
