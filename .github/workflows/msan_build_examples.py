#!/usr/bin/env python3
"""Run both example batches and keep the live builds together."""

import argparse
import os
from pathlib import Path
import subprocess
import tempfile


# Relative build costs for the Veb examples that compile the HTTP/TLS stack.
EXAMPLE_BUILD_WEIGHTS = {
    "js_dom_cube/main.v": 16,
    "js_dom_draw/main.v": 16,
    "wasm/change_color_by_id/serve_folder.v": 14,
    "wasm/mandelbrot/serve_folder.v": 13,
}


def example_filters(targets, hot_reload_prefix):
    """Return two VTEST_ONLY filters if they select disjoint sets of targets."""
    hot_reload = {path for path in targets if path.startswith(hot_reload_prefix)}
    example_root = str(Path(hot_reload_prefix).parent) + os.sep
    weights = {
        path: EXAMPLE_BUILD_WEIGHTS.get(path.removeprefix(example_root), 1)
        for path in targets
    }
    ordinary = sorted(set(targets) - hot_reload, key=lambda path: (-weights[path], path))
    shards = [[], []]
    # Start shard zero with the cost of both passes through the hot-reload examples.
    loads = [2 * sum(weights[path] for path in hot_reload), 0]
    for path in ordinary:
        shard = 0 if loads[0] <= loads[1] else 1
        shards[shard].append(path)
        loads[shard] += weights[path]
    first, second = shards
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
    parser.add_argument("shard", nargs="?", choices=("examples-0", "examples-1"))
    shard = parser.parse_args().shard
    indices = [0, 1] if shard is None else [int(shard[-1])]
    command = ["./v", "-silent", "build-examples"]
    env = os.environ.copy()
    with tempfile.TemporaryDirectory(prefix="msan-examples-") as tmp:
        units = Path(tmp) / "units"
        subprocess.run(command, env=dict(env, VTEST_LIST_UNITS=str(units)), check=True)
        targets = [line for line in units.read_text(encoding="utf-8").splitlines() if line]

    hot_reload_prefix = str(Path("examples/hot_reload").resolve()) + os.sep
    filters = example_filters(targets, hot_reload_prefix)
    if filters is None:
        if 0 not in indices:
            return 0
        print("The targets cannot be split with VTEST_ONLY. Building all examples.", flush=True)
        return subprocess.run(command, env=env).returncode

    # Finish the two batches independently even when a build fails in the first.
    status = 0
    for index in indices:
        if filters[index]:
            result = subprocess.run(command, env=dict(env, VTEST_ONLY=filters[index]))
            status = result.returncode or status
    return status


if __name__ == "__main__":
    raise SystemExit(main())
