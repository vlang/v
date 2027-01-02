#!/usr/bin/env python3
"""Preserve master-push path filters for the reusable CI suites.

GitHub's workflow_call trigger cannot have a paths filter. The manifests store
the original, ordered on.push paths/paths-ignore patterns. The caller runs this
script in each master-push lane. It selects suites from the changes since that
lane's newest finished run whose suites started. Later runs cover changes from
intervening pushes whose gates did not succeed. The independently queued MSan
compiler suite uses its own successful ancestor even if portability is pending.
No external Python packages are required.
"""
import argparse
from concurrent.futures import FIRST_COMPLETED, CancelledError, ThreadPoolExecutor, wait
from functools import cache
from itertools import islice
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from threading import Event
from urllib.error import HTTPError, URLError
from urllib.request import Request, urlopen

ROOT = Path(".github/workflows")
MANIFEST_DIR = ROOT / "ci_gate_filters"
CALLER = ROOT / "ci_master.yml"
LANE_WORKFLOWS = {"master": CALLER, "portability": ROOT / "ci_master_portability.yml"}
STATUS_WORKFLOW = ROOT / "ci_master_status.yml"
# GitHub rejects a workflow that calls more, before any of its jobs start.
MAX_REUSABLE_WORKFLOWS = 50
SHARED_COMPILER_FILES = {
    ".github/workflows/bootstrapping_ci.yml",
    ".github/workflows/build_test_compilers.sh",
    ".github/workflows/install_test_compilers.sh",
    ".github/workflows/prepare_v.sh",
    ".github/workflows/prepare_v.ps1",
    "cmd/tools/build_vprod.sh",
}
# Uploaded by record-tested-commit once all bootstrap and VC gates for the lane pass.
TESTED_MARK = "ci-tested-commit"
# The artifact identifies runs that built the compiler. Only the job results
# establish that all of its tests passed.
MSAN_COMPILER_ARTIFACT = "v-msan-linux-x64"
MSAN_BASELINE_BATCH_SIZE = 3
MSAN_API_TIMEOUT = 5
MSAN_EXAMPLES_JOB = "memory-sanitizer / sanitize-memory-clang-examples"
MSAN_LEGACY_EXAMPLE_JOBS = {f"{MSAN_EXAMPLES_JOB}-{shard}" for shard in range(2)}
MSAN_COMPILER_JOBS = {
    f"memory-sanitizer / sanitize-memory-clang-compiler (shard {shard}/2)"
    for shard in range(2)
}
MSAN_PAIRED_COMPILER_JOBS = {
    f"memory-sanitizer / sanitize-memory-clang-compiler (shards {first} and {second})"
    for first, second in ((0, 3), (1, 2))
}
MSAN_LEGACY_COMPILER_JOBS = {
    f"memory-sanitizer / sanitize-memory-clang-compiler (shard {shard})"
    for shard in range(4)
}
MSAN_TEST_JOBS = MSAN_COMPILER_JOBS | {MSAN_EXAMPLES_JOB}
# Conclusions of runs whose started suites all ran to the end.
FINISHED = {"success", "failure"}
MAX_RUNS = 50
MAX_DIFF_COMMITS = 1000


def glob_pattern(pattern):
    """Translate the * and ** portions of GitHub path globs to a regex."""
    parts = ["^"]
    i = 0
    while i < len(pattern):
        char = pattern[i]
        if char == "*":
            if pattern[i:i + 2] == "**":
                if pattern[i + 2:i + 3] == "/":
                    parts.append("(?:.*/)?")
                    i += 3
                else:
                    parts.append(".*")
                    i += 2
            else:
                parts.append("[^/]*")
                i += 1
        elif char == "?":
            parts.append("[^/]")
            i += 1
        elif char == "[":
            end = pattern.find("]", i + 1)
            if end != -1:
                body = pattern[i + 1:end]
                if body.startswith("!"):
                    body = "^" + body[1:]
                parts.append("[" + body + "]")
                i = end + 1
            else:
                parts.append(r"\[")
                i += 1
        else:
            parts.append(re.escape(char))
            i += 1
    return re.compile("".join(parts) + "$")


def path_is_selected(path, mode, patterns):
    if mode == "all":
        return True
    selected = mode == "paths-ignore"
    for pattern in patterns:
        exclude = pattern.startswith("!")
        raw = pattern[1:] if exclude else pattern
        if glob_pattern(raw).fullmatch(path):
            selected = exclude if mode == "paths-ignore" else not exclude
    return selected


def should_run(changed, entry):
    return changed is None or any(
        path in SHARED_COMPILER_FILES or path.startswith(".github/actions/setup-v/")
        for path in changed
    ) or entry["mode"] == "all" or any(
        path_is_selected(path, entry["mode"], entry["patterns"]) for path in changed
    )


def should_run_in_lane(changed, entry, lane):
    return (entry["shard"] == lane or entry["workflow"] == "gen_vc_ci.yml") and should_run(
        changed, entry
    )


def load_entries():
    entries = []
    for file in sorted(MANIFEST_DIR.glob("*.json")):
        entries.extend(json.loads(file.read_text(encoding="utf-8")))
    names = [entry["workflow"] for entry in entries]
    if len(names) != len(set(names)):
        raise ValueError("duplicate workflow in CI gate manifests")
    return entries


def reusable_workflows(path):
    """Return every workflow that path calls, including nested calls, as GitHub counts them."""
    called = set()
    pending = [path]
    while pending:
        source = pending.pop().read_text(encoding="utf-8")
        for name in re.findall(r"(?m)^    uses: ([^\s#]+)", source):
            if name not in called:
                called.add(name)
                if name.startswith("./"):
                    pending.append(ROOT / Path(name).name)
    return called


def validate(entries):
    """Catch direct-push bypasses, missing inlined tests and call-limit overflows."""
    if not entries:
        raise ValueError("CI gate manifests are empty")
    known = {entry["workflow"] for entry in entries}
    caller = CALLER.read_text(encoding="utf-8")
    for entry in entries:
        name = entry["workflow"]
        if entry["shard"] not in LANE_WORKFLOWS:
            raise ValueError(f"unknown shard: {name}")
        if entry["mode"] not in ("all", "paths", "paths-ignore"):
            raise ValueError(f"unknown filter mode: {name}")
        source_path = ROOT / name
        key = Path(name).stem
        if entry.get("inline"):
            if source_path.exists():
                raise ValueError(f"inlined workflow must not remain active: {name}")
            if not re.search(rf"(?m)^  inline_{re.escape(key)}:$", caller):
                raise ValueError(f"{name} has no inlined gated job")
        else:
            if not source_path.exists():
                raise ValueError(f"missing reusable workflow: {name}")
            source = source_path.read_text(encoding="utf-8")
            if not re.search(r"(?m)^  workflow_call:\s*$", source):
                raise ValueError(f"{name} must expose workflow_call")
            if f"uses: ./.github/workflows/{name}" not in caller:
                raise ValueError(f"{name} missing from master CI caller")
            if not re.search(rf"(?m)^  {re.escape(key)}:$", caller):
                raise ValueError(f"{name} missing a caller job")
        if f"needs.preflight.outputs.{key} == 'true'" not in caller:
            raise ValueError(f"{name} can bypass preflight")
    for path in ROOT.glob("*.yml"):
        # The status reporter surfaces the suite queues without running a suite.
        if path == STATUS_WORKFLOW:
            continue
        if path.name in known or path in LANE_WORKFLOWS.values():
            continue
        push = re.search(r"(?m)^  push:[ \t]*$(?:\n    branches: \[([^\n]*)\]$)?",
                         path.read_text(encoding="utf-8"))
        if not push:
            continue
        # A standalone push workflow must list literal branches outside master.
        branches = [branch.strip() for branch in (push[1] or "").split(",")]
        if any(branch == "master" or not re.fullmatch(r"[a-zA-Z0-9_./-]+", branch)
               for branch in branches):
            raise ValueError(f"ungated master-push workflow: {path.name}")
    for path in LANE_WORKFLOWS.values():
        count = len(reusable_workflows(path))
        if count > MAX_REUSABLE_WORKFLOWS:
            raise ValueError(f"too many unique reusable workflows in {path.name} "
                             f"({count} > {MAX_REUSABLE_WORKFLOWS})")
    assert path_is_selected("cmd/tools/builders/build.v", "paths-ignore",
                            ["cmd/tools/**", "!cmd/tools/builders/**.v"])
    assert not path_is_selected("cmd/tools/oldv.v", "paths-ignore",
                                ["cmd/tools/**", "!cmd/tools/builders/**.v"])
    assert path_is_selected("vlib/net/http/h2spec/test.v", "paths",
                            ["vlib/net/http/**", "!**.md"])
    assert not path_is_selected("vlib/net/http/readme.md", "paths",
                                ["vlib/net/http/**", "!**.md"])


def changed_paths(before, after, expand_history=None):
    if not before or not after or set(before) == {"0"}:
        print("No tested base commit; conservatively run all suites", file=sys.stderr)
        return None
    try:
        # Mirrors GitHub's >1000-commit safety rule (run rather than skip).
        history = subprocess.run(
            ["git", "rev-list", f"--max-count={MAX_DIFF_COMMITS + 1}", f"{before}..{after}"],
            check=True, capture_output=True, text=True,
        ).stdout.splitlines()
        if len(history) > MAX_DIFF_COMMITS:
            return None
        shallow_path = subprocess.run(
            ["git", "rev-parse", "--git-path", "shallow"],
            check=True, capture_output=True, text=True,
        ).stdout.rstrip("\n")
        try:
            shallow_commits = Path(shallow_path).read_text().splitlines()
        except FileNotFoundError:
            shallow_commits = []
        # Even with a known ancestor, a merged branch may extend past the checkout depth.
        if set(history).intersection(shallow_commits):
            if expand_history is not None and expand_history():
                return changed_paths(before, after)
            print("Shallow history crosses the tested range; conservatively run all suites", file=sys.stderr)
            return None
        # Path filters need both names of a moved file. Skip rename detection
        # so a sparse checkout does not have to fetch blobs for similarity checks.
        result = subprocess.run(
            ["git", "diff", "--no-renames", "--name-only", "-z", before, after, "--"],
            check=True, capture_output=True,
        )
        return [x.decode("utf-8") for x in result.stdout.split(b"\0") if x]
    except (OSError, subprocess.CalledProcessError, ValueError) as exc:
        print(f"Cannot determine changed paths ({exc}); run all", file=sys.stderr)
        return None


class GitHubAPI:
    def __init__(self, token, repository, *, timeout=30):
        if not token or not repository:
            raise ValueError("GH_TOKEN and GITHUB_REPOSITORY are required")
        self.token = token
        self.repository = repository
        self.timeout = timeout

    def get(self, path, *, cancel=None, missing_ok=False):
        request = Request(
            f"https://api.github.com/repos/{self.repository}/{path}",
            headers={
                "Accept": "application/vnd.github+json",
                "Authorization": f"Bearer {self.token}",
                "X-GitHub-Api-Version": "2022-11-28",
                "User-Agent": "vlang-ci-gate-paths",
            },
        )
        last_error = None
        for _ in range(3):
            if cancel is not None and cancel.is_set():
                raise CancelledError()
            try:
                with urlopen(request, timeout=self.timeout) as response:
                    return json.load(response)
            except (HTTPError, URLError, OSError, ValueError) as error:
                if missing_ok and isinstance(error, HTTPError) and error.code == 404:
                    error.close()
                    return None
                last_error = error
        raise RuntimeError(f"GitHub API GET {path} failed: {last_error}")


def is_ancestor(commit, after):
    return subprocess.run(
        ["git", "merge-base", "--is-ancestor", commit, after], capture_output=True,
    ).returncode == 0


def msan_history_expander(after):
    """Return a fetch operation that can expand the selector's history once."""
    @cache
    def expand():
        if not re.fullmatch(r"[0-9a-f]{40}", after):
            return False
        try:
            shallow = subprocess.check_output(["git", "rev-parse", "--is-shallow-repository"], text=True)
            if shallow.strip() != "true":
                return False
            subprocess.run(
                ["git", "fetch", "--quiet", "--no-tags", "--no-write-fetch-head",
                 f"--depth={MAX_DIFF_COMMITS + 1}", "--filter=blob:none", "origin", after],
                check=True, capture_output=True, timeout=30,
                env=dict(os.environ, GIT_TERMINAL_PROMPT="0"),
            )
        except (OSError, subprocess.SubprocessError) as exc:
            print(f"Cannot expand MemorySanitizer history ({exc})", file=sys.stderr)
            return False
        return True

    return expand


def tested_base(api, after, run_id, lane, ancestor=is_ancestor):
    """Return the head of the newest finished run in the lane that started its suites."""
    def list_runs(status):
        runs = api.get(
            f"actions/workflows/{LANE_WORKFLOWS[lane].name}/runs"
            f"?branch=master&event=push&status={status}&per_page={MAX_RUNS}"
        ).get("workflow_runs")
        if not isinstance(runs, list):
            raise ValueError("invalid workflow run listing")
        return runs

    checked = set()

    def find_marked(runs):
        for run in runs:
            sha = run.get("head_sha")
            candidate_id = run["id"]
            if (candidate_id == run_id or candidate_id in checked or run.get("conclusion") not in FINISHED
                    or not isinstance(sha, str) or sha == after or not ancestor(sha, after)):
                continue
            checked.add(candidate_id)
            artifacts = api.get(
                f"actions/runs/{candidate_id}/artifacts?name={TESTED_MARK}"
            ).get("artifacts")
            if any(a.get("name") == TESTED_MARK and not a.get("expired")
                   for a in artifacts or []):
                print(f"Selecting suites from changes since run {candidate_id} at {sha}", file=sys.stderr)
                return sha
        return None

    completed = list_runs("completed")
    base = find_marked(completed)
    if base is None and len(completed) == MAX_RUNS:
        # A full page of cancelled runs can hide a recent baseline.
        with ThreadPoolExecutor(max_workers=2) as pool:
            successful = pool.submit(list_runs, "success")
            failed = pool.submit(list_runs, "failure")
            finished = successful.result() + failed.result()
        finished.sort(key=lambda run: run["run_number"], reverse=True)
        base = find_marked(finished[:MAX_RUNS])
    if base is None:
        print("No recent finished run marked its suites as started", file=sys.stderr)
    return base


def msan_shards_passed(api, run_id, sha, *, cancel=None):
    compiler_matrices = (MSAN_COMPILER_JOBS, MSAN_PAIRED_COMPILER_JOBS, MSAN_LEGACY_COMPILER_JOBS)
    recognized = MSAN_TEST_JOBS | MSAN_PAIRED_COMPILER_JOBS | MSAN_LEGACY_COMPILER_JOBS | MSAN_LEGACY_EXAMPLE_JOBS
    passed = set()
    # The other portability jobs can put the test shards beyond the first page.
    for page in range(1, 11):
        listing = api.get(f"actions/runs/{run_id}/jobs?filter=latest&per_page=100&page={page}",
                          cancel=cancel, missing_ok=True)
        if listing is None:
            return False
        jobs = listing.get("jobs")
        if not isinstance(jobs, list):
            raise ValueError("invalid MemorySanitizer job listing")
        for job in jobs:
            name = job.get("name")
            if name in recognized:
                if (job.get("head_sha") != sha or job.get("status") != "completed"
                        or job.get("conclusion") != "success"):
                    return False
                passed.add(name)
        compiler_passed = any(matrix <= passed for matrix in compiler_matrices)
        examples_passed = MSAN_EXAMPLES_JOB in passed or MSAN_LEGACY_EXAMPLE_JOBS <= passed
        if compiler_passed and examples_passed:
            return True
        if len(jobs) < 100:
            break
    return False


def msan_baseline_candidates(artifacts, after, run_id, ancestor, expand_history):
    for artifact in artifacts:
        if artifact.get("name") != MSAN_COMPILER_ARTIFACT or artifact.get("expired") is not False:
            continue
        source = artifact.get("workflow_run") or {}
        candidate_id = source.get("id")
        sha = source.get("head_sha")
        if (type(candidate_id) is not int or candidate_id <= 0 or candidate_id == run_id
                or source.get("head_branch") != "master" or not isinstance(sha, str)
                or not re.fullmatch(r"[0-9a-f]{40}", sha) or sha == after):
            continue
        known_ancestor = ancestor(sha, after)
        if known_ancestor or expand_history is not None:
            yield candidate_id, sha, known_ancestor


def msan_tested_base(api, after, run_id, ancestor=is_ancestor, artifacts=None, expand_history=None):
    """Find a successful MSan compiler suite even while its workflow continues."""
    if not isinstance(artifacts, list):
        artifacts = api.get(f"actions/artifacts?name={MSAN_COMPILER_ARTIFACT}&per_page={MAX_RUNS}").get("artifacts")
    if not isinstance(artifacts, list):
        raise ValueError("invalid MemorySanitizer artifact listing")
    repository = api.repository.casefold()
    candidates = msan_baseline_candidates(artifacts, after, run_id, ancestor, expand_history)
    # The newest candidate usually passes. Only look up several runs after a miss.
    batch_size = 1
    cancellations = []
    with ThreadPoolExecutor(max_workers=2 * MSAN_BASELINE_BATCH_SIZE) as pool:
        try:
            while batch := list(islice(candidates, batch_size)):
                batch_size = MSAN_BASELINE_BATCH_SIZE
                lookups = []
                for candidate_id, sha, known_ancestor in batch:
                    cancel = Event()
                    cancellations.append(cancel)
                    details = pool.submit(api.get, f"actions/runs/{candidate_id}",
                                          cancel=cancel, missing_ok=True)
                    shards = pool.submit(msan_shards_passed, api, candidate_id, sha, cancel=cancel)
                    lookups.append((candidate_id, sha, known_ancestor, details, shards, cancel))
                for candidate_id, sha, known_ancestor, details, shards, cancel in lookups:
                    completed, _ = wait((details, shards), return_when=FIRST_COMPLETED)
                    if shards in completed and shards.exception() is None and not shards.result():
                        cancel.set()
                        continue
                    run = details.result()
                    if run is None or not (
                            run.get("path") == str(LANE_WORKFLOWS["portability"]) and run.get("event") == "push"
                            and run.get("head_branch") == "master" and run.get("head_sha") == sha
                            and all(((run.get(key) or {}).get("full_name") or "").casefold() == repository
                                    for key in ("repository", "head_repository"))):
                        cancel.set()
                        continue
                    if not shards.result():
                        continue
                    if not known_ancestor and not (expand_history() and ancestor(sha, after)):
                        continue
                    print(f"Selecting MemorySanitizer from changes since run {candidate_id} at {sha}", file=sys.stderr)
                    return sha
        finally:
            # Let pending lookups stop retrying or fetching pages before the pool joins its workers.
            for cancel in cancellations:
                cancel.set()
    return None


def main_base(after, lane, msan_compiler=False, expand_history=None):
    try:
        api = GitHubAPI(os.environ.get("GH_TOKEN"), os.environ.get("GITHUB_REPOSITORY"),
                        timeout=MSAN_API_TIMEOUT if msan_compiler else 30)
        run_id = int(os.environ.get("GITHUB_RUN_ID") or 0)
        if msan_compiler:
            artifacts = None
            if artifact_file := os.environ.get("CI_MSAN_ARTIFACTS"):
                try:
                    artifacts = json.loads(Path(artifact_file).read_text(encoding="utf-8"))
                except (OSError, ValueError):
                    print("Cannot read the prefetched MemorySanitizer artifact list. Looking it up again.",
                          file=sys.stderr)
            return msan_tested_base(api, after, run_id, artifacts=artifacts, expand_history=expand_history)
        return tested_base(api, after, run_id, lane)
    except (RuntimeError, ValueError, KeyError, AttributeError, TypeError) as exc:
        print(f"Cannot find the last tested commit ({exc})", file=sys.stderr)
        return None


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("shard", choices=("master", "msan-compiler", "validate"))
    args = parser.parse_args()
    entries = load_entries()
    validate(entries)
    if args.shard == "validate":
        print(f"Validated {len(entries)} gated push suites")
        return
    msan_compiler = args.shard == "msan-compiler"
    if msan_compiler:
        entries = [entry for entry in entries if entry["workflow"] == "sanitized_ci.yml"]
        if len(entries) != 1 or entries[0]["shard"] != "portability":
            raise ValueError("MemorySanitizer needs its portability path filter")
    after = os.environ.get("CI_AFTER")
    lane = "portability" if msan_compiler else os.environ.get("CI_LANE", "master")
    if lane not in LANE_WORKFLOWS:
        parser.error(f"unknown CI_LANE: {lane}")
    expand_history = msan_history_expander(after) if msan_compiler and after else None
    before = main_base(after, lane, msan_compiler, expand_history=expand_history) if after else None
    changed = changed_paths(before, after, expand_history=expand_history)
    output_path = os.environ.get("GITHUB_OUTPUT")
    lines = []
    for entry in entries:
        enabled = should_run_in_lane(changed, entry, lane)
        key = Path(entry["workflow"]).stem
        lines.append(f"{key}={'true' if enabled else 'false'}")
        print(f"{entry['workflow']}: {'run' if enabled else 'skip'}")
    if output_path:
        with open(output_path, "a", encoding="utf-8") as output:
            output.write("\n".join(lines) + "\n")
    else:
        print("\n".join(lines))


if __name__ == "__main__":
    main()
