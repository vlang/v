#!/usr/bin/env python3
"""Focused regression checks for CI push path selectors and gated callers."""
from concurrent.futures import CancelledError
from io import BytesIO, StringIO
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile
import textwrap
from threading import Barrier, Event
import unittest
from unittest.mock import Mock, patch
from urllib.error import HTTPError
import ci_gate_paths as gate
import select_compiler_tests


class GatePathsTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.entries = {e["workflow"]: e for e in gate.load_entries()}

    def test_manifest_and_callers_are_complete(self):
        gate.validate(list(self.entries.values()))
        self.assertEqual(len(self.entries), 55)
        self.assertEqual(sum(bool(e.get("inline")) for e in self.entries.values()), 9)

    def test_reusable_workflow_limit_counts_nested_calls(self):
        called = gate.reusable_workflows(gate.LANE_WORKFLOWS["portability"])
        self.assertIn("./.github/workflows/ci_master.yml", called)
        # Only docker_ci.yml calls this one.
        self.assertIn("./.github/workflows/headerless_darwin_target_ci.yml", called)
        entries = list(self.entries.values())
        with patch.object(gate, "MAX_REUSABLE_WORKFLOWS", len(called)):
            gate.validate(entries)
        with patch.object(gate, "MAX_REUSABLE_WORKFLOWS", len(called) - 1):
            with self.assertRaisesRegex(ValueError, "too many unique reusable workflows in ci_master_portability.yml"):
                gate.validate(entries)

    def test_standalone_push_workflows_must_list_literal_non_master_branches(self):
        with tempfile.TemporaryDirectory() as directory:
            workflow = Path(directory) / "standalone.yml"
            entries = list(self.entries.values())
            with patch.object(Path, "glob", return_value=[workflow]):
                workflow.write_text("on:\n  push:\n    branches: [dev, ci-investigation]\n")
                gate.validate(entries)
                for filter_ in ("", "    branches: [master]\n", "    branches: [dev, master]\n",
                                "    branches: ['mas*']\n", "    branches-ignore: [dev]\n"):
                    with self.subTest(branch_filter=filter_):
                        workflow.write_text("on:\n  push:\n" + filter_)
                        with self.assertRaisesRegex(ValueError, "ungated master-push workflow"):
                            gate.validate(entries)

    def test_posix_capture_runs_on_dev_and_cancels_superseded_runs(self):
        workflow = (gate.ROOT / "posix_capture_abi_ci.yml").read_text(encoding="utf-8")
        self.assertIn("  push:\n    branches: [dev]\n", workflow)
        self.assertIn("  workflow_dispatch:\n", workflow)
        self.assertIn("group: posix-capture-abi-${{ github.ref == 'refs/heads/master' "
                      "&& github.sha || github.ref }}\n  cancel-in-progress: true\n", workflow)

    def test_posix_capture_builds_s390x_compilers_on_the_host(self):
        workflow = (gate.ROOT / "posix_capture_abi_ci.yml").read_text(encoding="utf-8")
        lane = workflow[workflow.index("  s390x_linux:\n"):workflow.index("\n  linux:\n")]
        # The C compilers of a bootstrap take half an hour under QEMU.
        self.assertNotRegex(lane, r"(?m)^ +make$")
        steps = [lane.index(step) for step in (
            "bootstrap_emulated.sh snapshot s390x", "bootstrap_emulated.sh generate s390x",
            "make --no-print-directory -C vbootstrap.project",
            "bootstrap_emulated.sh install s390x", "V_CI_VPROD_STAGE=generate",
            "make --no-print-directory -C vprod.project", "V_CI_VPROD_STAGE=install",
            "            ./v test vlib/os\n")]
        self.assertEqual(steps, sorted(steps))
        # The s390x job of master covers the rest for a pull request.
        self.assertIn("            if test '${{ github.event_name }}' != pull_request; then\n"
                      "              ./v test vlib/builtin vlib/encoding/binary\n"
                      "              ./v test vlib/v/tests/fns/closure_test.v\n"
                      "            fi\n", lane)
        master = (gate.ROOT / "s390x_linux_ci.yml").read_text(encoding="utf-8")
        for tests in ("vlib/builtin", "vlib/os vlib/encoding/binary",
                      "vlib/v/tests/fns/closure_test.v"):
            self.assertIn(f"            ./v test {tests}\n", master)

    def test_pull_requests_run_the_whole_compiler_suite_once(self):
        suite = re.compile(r"(?m)^ +(?:run: )?\./v (?:-\S+ )*test vlib/v/?$")
        users = {path.name for path in gate.ROOT.glob("*.yml")
                 if suite.search(path.read_text(encoding="utf-8"))}
        self.assertEqual(users, set())
        workflow = (gate.ROOT / "compiler_suite_ci.yml").read_text(encoding="utf-8")
        # An unoptimized compiler or fewer workers make the suite up to twice as slow.
        self.assertIn("run: xargs ./v -silent test <", workflow)
        self.assertEqual([path.name for path in gate.ROOT.glob("*.yml")
                          if "select_compiler_tests.py" in path.read_text(encoding="utf-8")],
                         ["compiler_suite_ci.yml"])
        self.assertNotIn("bootstrap-fallback", workflow)
        self.assertNotIn("VJOBS", workflow)
        # Without a compiler for -autofree, dozens of tests fail half an hour later.
        self.assertLess(workflow.index("./v -autofree run examples/hello_world.v"),
                        workflow.index("- name: Install native compiler-test dependencies"))
        self.assertIn("cancel-in-progress: true\n", workflow)

    def test_ownership_only_changes_run_the_tests_that_use_the_mode(self):
        ownership = "vlib/v/types/checker_ownership_d_ownership.v"
        users = ["vlib/v/gen/c/b_test.v"]
        existing = {"vlib/v/gen/c/b_test.v", "vlib/v/tests/a_test.v", "vlib/v/tests/c_test.c.v"}
        whole = ["vlib/v/"]
        for changed, expected in (
            ([ownership], users),
            ([ownership, "vlib/v/tests/a_test.v", "vlib/v/tests/c_test.c.v", "doc/docs.md"],
             ["vlib/v/gen/c/b_test.v", "vlib/v/tests/a_test.v", "vlib/v/tests/c_test.c.v"]),
            ([ownership, "vlib/v/tests/removed_test.v"], users),
            ([ownership, "vlib/v/types/checker.v"], whole),
            ([ownership, "vlib/v/types/checker_ownership_notd_ownership.v"], whole),
            ([ownership, "vlib/builtin/array.v"], whole),
            ([ownership, "vlib/v/compiler_tests/testdata/x.vv"], whole),
            ([ownership, ".github/workflows/compiler_suite_ci.yml"], whole),
            (["vlib/v/tests/a_test.v"], whole),
            ([], whole),
        ):
            with self.subTest(changed=changed):
                self.assertEqual(select_compiler_tests.select(changed, users, existing), expected)

    def test_autofree_workflow_starts_for_the_tests_that_it_runs(self):
        # Test discovery leaves these tests out: one that is not named here runs nowhere.
        workflow = (gate.ROOT / "autofree_ci.yml").read_text(encoding="utf-8")
        triggers, jobs = workflow.split("\njobs:\n", 1)
        repository = gate.ROOT.parents[1]
        tests = [path for path in re.findall(r"- '(\S+_test\.v)'", triggers)]
        self.assertGreater(len(tests), 20)
        # The preflight job checks out only a part of the files, but the index has them all.
        tracked = subprocess.run(["git", "ls-files", "--", *tests], cwd=repository, check=True,
                                 capture_output=True, text=True).stdout.splitlines()
        for path in tests:
            with self.subTest(path=path):
                self.assertIn(path, tracked)
                name = Path(path).name.removesuffix("_test.v").removeprefix("autofree_")
                self.assertIn(name, jobs.split("- name: Verify formatting", 1)[0])
        # Only one pull request workflow builds V for these compiler sources and tests.
        users = {path.name for path in gate.ROOT.glob("*.yml")
                 if re.search(r"compiler_tests/autofree_\w+_test\.v", path.read_text(encoding="utf-8"))}
        self.assertEqual(users, {"autofree_ci.yml"})

    def test_checks_of_a_step_all_run_and_fail_the_step(self):
        script = ". ./run_checks.sh; check true one; check sh -c 'exit 3'; check echo last"
        for command, code in ((script, 1), (". ./run_checks.sh; check true", 0),
                              (". ./run_checks.sh; check true; false", 1)):
            with self.subTest(command=command):
                result = subprocess.run(["bash", "-e", "-o", "pipefail", "-c", command], cwd=gate.ROOT,
                                        capture_output=True, text=True, timeout=20)
                self.assertEqual(result.returncode, code, result.stdout + result.stderr)
                if command == script:
                    self.assertIn("last", result.stdout)
                    self.assertEqual(result.stdout.count("::error::"), 1)
                    self.assertIn("exit code 3", result.stdout)

    def test_checks_that_run_at_once_keep_their_order_and_results(self):
        script = (". ./run_checks.sh; check sh -c 'sleep 0.5; echo first'; check sh -c 'exit 3'; "
                  "{} check echo last")
        for middle, code in (("", 1), ("wait_checks; ", 1), ("RUN_CHECKS_JOBS=1", 1)):
            with self.subTest(middle=middle):
                result = subprocess.run(
                    ["bash", "-e", "-o", "pipefail", "-c", script.format(middle)], cwd=gate.ROOT,
                    env={**os.environ, "RUN_CHECKS_JOBS": "2"}, capture_output=True, text=True, timeout=20)
                self.assertEqual(result.returncode, code, result.stdout + result.stderr)
                self.assertEqual(re.findall(r"^(ok|FAIL) ", result.stdout, re.MULTILINE).count("ok"), 2)
                self.assertEqual(result.stdout.count("::error::"), 1)
                self.assertIn("exit code 3", result.stdout)
                if middle != "RUN_CHECKS_JOBS=1":
                    self.assertLess(result.stdout.index("\nfirst\n"), result.stdout.index("exit code 3"))
                    self.assertLess(result.stdout.index("exit code 3"), result.stdout.index("\nlast\n"))
        # A killed check has no result, and a step without failures passes.
        for command, code in ((". ./run_checks.sh; check sh -c 'kill -9 $PPID'; check true", 1),
                              (". ./run_checks.sh; check true; check true; check true", 0),
                              (". ./run_checks.sh; check true; false", 1)):
            with self.subTest(command=command):
                result = subprocess.run(
                    ["bash", "-e", "-o", "pipefail", "-c", command], cwd=gate.ROOT,
                    env={**os.environ, "RUN_CHECKS_JOBS": "2"}, capture_output=True, text=True, timeout=20)
                self.assertEqual(result.returncode, code, result.stdout + result.stderr)

    def test_vc_generation_runs_on_every_master_push(self):
        for paths in ([], ["README.md"], [".github/workflows/linux_ci.yml"]):
            with self.subTest(paths=paths):
                self.assertTrue(gate.should_run(paths, self.entries["gen_vc_ci.yml"]))

    @staticmethod
    def caller_jobs(path=gate.CALLER):
        caller = path.read_text(encoding="utf-8").split("\njobs:\n", 1)[1]
        return dict(re.findall(r"^  ([\w-]+):\n(.*?)(?=^  \S|\Z)", caller, re.M | re.S))

    @staticmethod
    def dependencies(job):
        match = re.search(r"^    needs:\s*(\[[^\]]*\]|[^\n]+)$", job, re.M)
        if match is None:
            return None
        return {name.strip() for name in match[1].strip("[]").split(",") if name.strip()}

    def test_dependencies_accept_prettier_wrapping(self):
        expected = {"preflight", "gen_vc_ci"}
        for value in (
            " [preflight, gen_vc_ci]",
            "\n      [preflight, gen_vc_ci]",
            "\n      [\n        preflight,\n        gen_vc_ci,\n      ]",
        ):
            with self.subTest(value=value):
                self.assertEqual(self.dependencies(f"    needs:{value}\n"), expected)

    def test_vc_generation_gates_downstream_jobs_except_linux_sanitizers(self):
        jobs = self.caller_jobs()
        explicit_gates = {"gen_vc_ci", "sanitized_ci_windows"}
        for name, entry in self.entries.items():
            if entry["shard"] == "portability":
                key = Path(name).stem
                explicit_gates.add(f"inline_{key}" if entry.get("inline") else key)
        preflight = {
            "bootstrap-linux", "bootstrap-macos", "bootstrap-windows",
            "bootstrap-termux", "windows-bootstrap-contracts", "preflight", "vprod-linux",
        }
        self.assertIn("gen_vc_ci", jobs)
        for name, body in jobs.items():
            if name in preflight or name in {"sanitized_ci", "cleancode"}:
                continue
            with self.subTest(job=name):
                needs = self.dependencies(body)
                self.assertIsNotNone(needs)
                if name == "gen_vc_ci":
                    self.assertEqual(needs, {"preflight", "vprod-linux"})
                else:
                    self.assertIn("gen_vc_ci", needs)
                    if name != "cleanup-vprod":
                        self.assertIn("preflight", needs)
                condition = re.search(r"(?m)^    if: (>-\n(?:^      .+\n)+|.+)", body)
                if name in explicit_gates:
                    self.assertIsNotNone(condition)
                    self.assertIn("!cancelled()", condition[1])
                    # The Linux compiler is not a gate: without it, the Linux jobs fail in
                    # their setup, and those of the other platforms still run.
                    for dependency in needs - {"vprod-linux"}:
                        self.assertIn(f"needs.{dependency}.result == 'success'", condition[1])
                elif name not in {"cleanup-vprod", "record-tested-commit"}:
                    self.assertIsNotNone(condition)
                    self.assertNotRegex(condition[1], r"\b(always|failure|cancelled)\s*\(")

    def test_linux_preflight_does_not_wait_for_other_platforms(self):
        jobs = self.caller_jobs()
        for platform in ("linux", "macos", "windows", "termux"):
            with self.subTest(platform=platform):
                body = jobs[f"bootstrap-{platform}"]
                self.assertIn("uses: ./.github/workflows/bootstrapping_ci.yml", body)
                self.assertIn(f"platform: {platform}", body)
                self.assertIsNone(self.dependencies(body))
        self.assertEqual(self.dependencies(jobs["preflight"]), {"bootstrap-linux"})
        runner = "${{ inputs.portability && 'ubuntu-24.04-arm' || 'ubuntu-24.04' }}"
        self.assertIn(f"    runs-on: {runner}\n", jobs["preflight"])
        self.assertEqual(self.dependencies(jobs["gen_vc_ci"]), {"preflight", "vprod-linux"})
        for job in ("linux_ci", "compiler_ci", "docker_ci", "docs_ci", "bare_runtime_ci"):
            with self.subTest(job=job):
                self.assertEqual(
                    self.dependencies(jobs[job]), {"preflight", "gen_vc_ci"}
                )

    def test_preflight_checks_out_ci_files_with_full_history(self):
        preflight = self.caller_jobs()["preflight"]
        checkout = re.search(r"(?m)^      - uses: actions/checkout@\S+\n((?:^        .+\n)+)", preflight)
        self.assertIsNotNone(checkout)
        self.assertIn("fetch-depth: 0\n", checkout[1])
        self.assertIn("sparse-checkout: |\n            .github\n            cmd/tools\n", checkout[1])

    def test_preflight_publishes_selection_only_after_all_checks(self):
        preflight = self.caller_jobs()["preflight"]
        step = preflight.split("      - name: Check preflight and select suites\n", 1)[1]
        run = re.search(r"^        run: \|\n((?:^          [^\n]*\n)+)", step, re.M)
        self.assertIsNotNone(run)
        script = textwrap.dedent(run[1])
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            python = root / "python3"
            python.write_text(r'''#!/bin/bash
set -eu
name=${1##*/}
name=${name%.py}
if [ "$name" = ci_gate_paths ]; then
    test "$GH_TOKEN" = fixture-token
    test "$2" = master
    test "$GITHUB_OUTPUT" != "$PUBLISHED_OUTPUT"
    printf 'sanitized_ci=true\n' >> "$GITHUB_OUTPUT"
    touch selector-started
else
    test -z "${GH_TOKEN+x}${GITHUB_OUTPUT+x}"
    for _ in {1..100}; do
        [ -f selector-started ] && break
        sleep 0.05
    done
    test -f selector-started
    test ! -s "$PUBLISHED_OUTPUT"
fi
touch "$name.done"
test "$name" != "$FAILED_COMMAND"
''')
            python.chmod(0o755)
            output = root / "outputs"
            marker = root / "selector-started"
            names = ("ci_gate_paths_test", "prepare_v_test", "build_msan_freetype_test",
                     "cleanup_vprod_test", "ci_gate_paths")
            for failure in ("", "prepare_v_test", "ci_gate_paths"):
                with self.subTest(failed_command=failure):
                    marker.unlink(missing_ok=True)
                    for name in names:
                        (root / f"{name}.done").unlink(missing_ok=True)
                    output.write_text("")
                    env = dict(os.environ, PATH=f"{root}{os.pathsep}{os.environ['PATH']}",
                               GITHUB_OUTPUT=str(output), PUBLISHED_OUTPUT=str(output),
                               GH_TOKEN="fixture-token", FAILED_COMMAND=failure)
                    result = subprocess.run(["bash", "-e", "-o", "pipefail", "-c", script], cwd=root,
                                            env=env, capture_output=True, text=True, timeout=15)
                    self.assertEqual(result.returncode, int(bool(failure)), result.stderr + result.stdout)
                    self.assertTrue(all((root / f"{name}.done").is_file() for name in names))
                    self.assertEqual(output.read_text(), "" if failure else "sanitized_ci=true\n")

    def test_sanitizers_wait_for_their_own_platform_bootstrap(self):
        jobs = self.caller_jobs()
        linux, windows = jobs["sanitized_ci"], jobs["sanitized_ci_windows"]
        self.assertEqual(self.dependencies(linux), {"preflight", "vprod-linux"})
        self.assertEqual(self.dependencies(windows), {"preflight", "gen_vc_ci", "bootstrap-windows"})
        self.assertIn("needs.vprod-linux.result == 'success'", linux)
        self.assertIn("&& inputs.portability &&", linux)
        self.assertIn("needs.preflight.result == 'success'", linux)
        self.assertIn("!cancelled()", linux)
        self.assertIn("suite: other-sanitizers\n", linux)
        self.assertNotIn("suite: msan-compiler", "".join(jobs.values()))
        for platform, job in (("linux", linux), ("windows", windows)):
            with self.subTest(platform=platform):
                self.assertIn("uses: ./.github/workflows/sanitized_ci.yml", job)
                self.assertIn(f"platform: {platform}", job)
                self.assertIn("actions: read", job)
                self.assertIn("needs.preflight.outputs.sanitized_ci == 'true'", job)

    def test_memory_sanitizer_helpers_select_sanitizers(self):
        for path in (
            ".github/actions/cache-msan-apt/action.yml",
            ".github/actions/save-msan-library-cache/action.yml",
            ".github/workflows/ci_gate_filters/part3.json",
            ".github/workflows/ci_gate_paths.py",
            ".github/workflows/ci_master_portability.yml",
            ".github/workflows/disable_azure_mirror.sh",
            ".github/workflows/msan_build_examples.py",
            ".github/workflows/prepare_msan_compiler.sh",
            ".github/workflows/refresh_apt_package_lists.sh",
            ".github/workflows/run_with_native_object_cache.sh",
        ):
            with self.subTest(helper=path):
                self.assertTrue(gate.should_run([path], self.entries["sanitized_ci.yml"]))

    def test_master_lanes_keep_the_active_and_latest_pending_runs(self):
        linux = gate.CALLER.read_text(encoding="utf-8")
        wrapper = gate.LANE_WORKFLOWS["portability"]
        portability = wrapper.read_text(encoding="utf-8")
        for source in (linux, portability):
            self.assertIn("  push:\n    branches: [master]\n", source)
        linux_queue = linux.split("\nconcurrency:\n", 1)[1].split("\n\n", 1)[0]
        self.assertIn("|| 'ci-master-linux' }}", linux_queue)
        self.assertIn("  cancel-in-progress: false\n  queue: single", linux_queue)
        self.assertNotIn("\nconcurrency:\n", portability)
        jobs = self.caller_jobs(wrapper)
        self.assertEqual(set(jobs), {"portability", "memory-sanitizer"})
        for name, group in (("portability", "ci-master-portability"),
                            ("memory-sanitizer", "ci-master-memory-sanitizer")):
            with self.subTest(job=name):
                self.assertIsNone(self.dependencies(jobs[name]))
                self.assertIn(f"      group: {group}\n"
                              "      cancel-in-progress: false\n      queue: single\n", jobs[name])
        self.assertIn("uses: ./.github/workflows/ci_master.yml", jobs["portability"])
        self.assertIn("portability: true", jobs["portability"])
        self.assertIn("uses: ./.github/workflows/sanitized_ci.yml", jobs["memory-sanitizer"])
        self.assertIn("platform: linux\n      suite: msan-compiler\n", jobs["memory-sanitizer"])
        self.assertIn("actions: read", jobs["memory-sanitizer"])

    def test_memory_sanitizer_path_gate_matches_the_artifact_and_test_matrix(self):
        jobs = self.caller_jobs(gate.ROOT / "sanitized_ci.yml")
        selection = jobs["select-memory-compiler"]
        self.assertIn("ci_gate_paths.py msan-compiler", selection)
        self.assertIn("fetch-depth: 128\n", selection)
        self.assertIn("actions: read", selection)
        self.assertIn("runs-on: ubuntu-slim\n", selection)
        prefetch, remaining = selection.split("      - uses: actions/checkout@v7\n", 1)
        self.assertIn("id: msan_artifacts\n        background: true\n        continue-on-error: true\n", prefetch)
        self.assertIn(f'actions/artifacts?name={gate.MSAN_COMPILER_ARTIFACT}&per_page={gate.MAX_RUNS}"',
                      prefetch)
        self.assertLess(remaining.index("wait: msan_artifacts"), remaining.index("CI_MSAN_ARTIFACTS:"))
        self.assertIn("CI_MSAN_ARTIFACTS: ${{ steps.msan_artifacts.outputs.path }}", remaining)
        build = jobs["build-memory-compiler"]
        self.assertEqual(self.dependencies(build), {"select-memory-compiler"})
        self.assertIn("!cancelled()", build)
        self.assertIn("inputs.suite != 'msan-compiler' ||", build)
        self.assertIn("needs.select-memory-compiler.result == 'success'", build)
        self.assertIn("needs.select-memory-compiler.outputs.sanitized_ci == 'true'", build)
        self.assertIn(f"name: &msan_compiler_artifact {gate.MSAN_COMPILER_ARTIFACT}\n", build)
        self.assertEqual(build.count("test \"$(git rev-parse 'HEAD^{commit}')\" = \"$GITHUB_SHA\""), 1)
        tests = jobs["test-memory-compiler"]
        self.assertEqual(self.dependencies(tests), {"build-memory-compiler"})
        self.assertIn("name: *msan_compiler_artifact\n", tests)
        self.assertIn("test \"$(git rev-parse 'HEAD^{commit}')\" = \"$GITHUB_SHA\"", tests)
        self.assertIn(
            "name: sanitize-memory-clang-${{ matrix.shard == 'examples' && matrix.shard "
            "|| format('compiler (shard {0}/2)', matrix.shard) }}\n",
            tests,
        )
        shards = re.search(r"^        shard: \[([^\]]+)\]$", tests, re.M)[1].split(", ")
        self.assertEqual(shards, ["0", "1", "examples"])
        suffixes = ["examples", *(f"compiler (shard {shard}/2)" for shard in shards[:-1])]
        self.assertEqual(gate.MSAN_TEST_JOBS,
                         {f"memory-sanitizer / sanitize-memory-clang-{suffix}" for suffix in suffixes})
        self.assertNotIn("record-msan-tested", jobs)

    def test_memory_sanitizer_runs_on_a_selector_timeout(self):
        selection = self.caller_jobs(gate.ROOT / "sanitized_ci.yml")["select-memory-compiler"]
        step = selection.split("      - name: Select the MemorySanitizer compiler suite\n", 1)[1]
        script = textwrap.dedent(step.split("        run: |\n", 1)[1])
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            timeout = root / "timeout"
            timeout.write_text('''#!/bin/sh
set -eu
test "$*" = "--kill-after=5s 45s python3 .github/workflows/ci_gate_paths.py msan-compiler"
printf 'sanitized_ci=%s\\n' "$SELECTION" >> "$GITHUB_OUTPUT"
exit "$SELECTOR_STATUS"
''')
            timeout.chmod(0o755)
            output = root / "output"
            for status, result, expected in (
                    (0, "true", "sanitized_ci=true\n"),
                    (0, "false", "sanitized_ci=false\n"),
                    (124, "false", "sanitized_ci=true\n"),
                    (137, "false", "sanitized_ci=true\n"),
                    (1, "false", "")):
                with self.subTest(status=status, result=result):
                    output.write_text("")
                    env = dict(os.environ, PATH=f"{root}{os.pathsep}{os.environ['PATH']}",
                               RUNNER_TEMP=directory, GITHUB_OUTPUT=str(output),
                               SELECTOR_STATUS=str(status), SELECTION=result)
                    run = subprocess.run(["bash", "-e", "-o", "pipefail", "-c", script], env=env,
                                         text=True, capture_output=True, timeout=5)
                    self.assertEqual(run.returncode, status if status == 1 else 0, run.stderr)
                    self.assertEqual(output.read_text(), expected)
                    self.assertFalse(list(root.glob("msan-selection.*")))

    def test_status_reporting_runs_outside_the_master_lane_queues(self):
        source = gate.STATUS_WORKFLOW.read_text(encoding="utf-8")
        self.assertIn("  push:\n    branches: [master]\n", source)
        self.assertIn(
            "    workflows: [CI master, CI master portability]\n"
            "    branches: [master]\n"
            "    types: [in_progress, completed]\n",
            source,
        )
        self.assertNotIn("\nconcurrency:", source)
        self.assertIn("    runs-on: ubuntu-slim\n", source)

    def test_linux_lane_never_selects_a_suite_with_other_platform_runners(self):
        jobs = self.caller_jobs()
        for name, entry in self.entries.items():
            with self.subTest(suite=name):
                if entry.get("inline"):
                    source = jobs[f"inline_{Path(name).stem}"]
                else:
                    source = (gate.ROOT / name).read_text(encoding="utf-8")
                portable = name == "termux_ci.yml" or re.search(
                    r"\b(?:macos|windows)-(?:latest|\d+)|runs-on: \[.*macOS", source
                ) is not None
                self.assertEqual(gate.should_run_in_lane(None, entry, "master"), not portable)
                self.assertEqual(
                    gate.should_run_in_lane(None, entry, "portability"),
                    portable or name == "gen_vc_ci.yml",
                )

    def test_portability_vc_generation_validates_without_using_the_deploy_queue(self):
        self.assertIn("validate_only: ${{ inputs.portability || false }}", self.caller_jobs()["gen_vc_ci"])
        source = (gate.ROOT / "gen_vc_ci.yml").read_text(encoding="utf-8")
        self.assertIn("inputs.validate_only && format('gen-vc-validation-{0}', github.run_id)", source)
        self.assertIn("&& (inputs.validate_only ||", source)
        self.assertIn("&& !inputs.validate_only &&", source)
        validation, deployment = source.split("\n  deploy:\n", 1)
        self.assertIn("V_CI_PREBUILT_TCC_ONLY: '1'", validation)
        self.assertIn("./gen_vc snapshot . vc_snapshot", validation)
        self.assertNotIn("V_CI_PREBUILT_TCC_ONLY", deployment)
        # All suites wait for the deployment, which must not optimize a compiler that it uses once.
        self.assertIn("bootstrap-fallback: 'true'", deployment)

    def test_other_platforms_retain_bootstrap_gates(self):
        jobs = self.caller_jobs()
        for name in ("macos_ci", "macos_gitly_ci"):
            self.assertIn("bootstrap-macos", self.dependencies(jobs[name]))
        for name in ("windows_ci_gcc", "windows_ci_msvc", "windows_ci_tcc"):
            self.assertTrue(
                {"bootstrap-windows", "windows-bootstrap-contracts"}
                <= self.dependencies(jobs[name])
            )
        self.assertIn("bootstrap-termux", self.dependencies(jobs["termux_ci"]))
        self.assertEqual(
            self.dependencies(jobs["cleanup-vprod"]),
            {"gen_vc_ci", "vprod-linux", "bootstrap-macos", "bootstrap-windows",
             "bootstrap-termux", "windows-bootstrap-contracts"},
        )
        cleanup = jobs["cleanup-vprod"]
        self.assertIn("    runs-on: ubuntu-slim\n", cleanup)
        self.assertIn("sparse-checkout: /.github/workflows/cleanup_vprod.py\n", cleanup)
        self.assertIn("sparse-checkout-cone-mode: false\n", cleanup)

    def test_portability_linux_compiler_runs_in_both_lane_graphs(self):
        jobs = self.caller_jobs()
        job = jobs["vprod-linux"]
        # The Linux lane uses the bootstrap compiler. Keep the producer as a no-op there
        # so VC has the same prerequisites in both lanes.
        self.assertIsNone(re.search(r"(?m)^    if:", job))
        self.assertIsNone(self.dependencies(job))
        steps = re.split(r"(?m)^      - ", job)[1:]
        self.assertEqual(steps[0].count("if: ${{ !inputs.portability }}"), 1)
        upload_tcc = next(step for step in steps if step.startswith("name: Share the bundled Linux TCC\n"))
        self.assertIn("if: inputs.portability && steps.bundled_tcc.outputs.ready == 'true'", upload_tcc)
        self.assertIn("name: vprod-tcc-linux-x64-${{ github.sha }}", upload_tcc)
        self.assertIn("continue-on-error: true", upload_tcc)
        for step in steps[1:]:
            if step != upload_tcc:
                self.assertEqual(len(re.findall(r"(?m)^        if: inputs\.portability$", step)), 1)
        # VC waits for it and reports its own result if it fails.
        condition = re.search(r"(?m)^    if: (.+\n(?:      .+\n)*)", jobs["gen_vc_ci"])[1]
        self.assertIn("!cancelled() && needs.preflight.result == 'success'", condition)
        self.assertNotIn("vprod-linux", condition)
        # It builds on the platform, and under the name, of bootstrap-linux's compiler.
        bootstrap = (gate.ROOT / "bootstrapping_ci.yml").read_text(encoding="utf-8")
        self.assertIn('{"os":"ubuntu-22.04","platform":"linux-x64"', bootstrap)
        self.assertIn("    runs-on: ${{ inputs.portability && 'ubuntu-22.04' || 'ubuntu-slim' }}\n", job)
        self.assertIn("name: vprod-linux-x64-${{ github.sha }}\n", job)
        self.assertIn("use-prebuilt: 'false'\n", job)
        self.assertIn("make-args: '-j4 CC=clang BOOTSTRAP_STAGES=2 BOOTSTRAP_CACHE_WARMUP=0'\n", job)
        self.assertIn("V_CI_VPROD_PARALLEL_CC: '1'\n", job)
        self.assertIn("VJOBS: '3'\n", job)
        self.assertIn("./v -o vprod-selfcheck cmd/v\n", job)
        self.assertIn("./vprod-selfcheck run examples/hello_world.v\n", job)

    def test_bootstrap_failures_cannot_advance_the_lane_baseline(self):
        job = self.caller_jobs()["record-tested-commit"]
        self.assertIn("    runs-on: ubuntu-slim\n", job)
        gates = {"bootstrap-macos", "bootstrap-windows", "bootstrap-termux",
                 "windows-bootstrap-contracts"}
        self.assertEqual(self.dependencies(job), {"preflight", "gen_vc_ci"} | gates)
        self.assertIn("!inputs.portability ||", job)
        for gate_job in gates | {"preflight", "gen_vc_ci"}:
            self.assertIn(f"needs.{gate_job}.result == 'success'", job)

    def test_bootstrap_platform_matrix_matches_all_producers(self):
        source = (gate.ROOT / "bootstrapping_ci.yml").read_text(encoding="utf-8")
        platforms = {}
        for group in ("linux", "macos", "windows"):
            match = re.search(
                rf"inputs\.platform == '{group}' && '(\[[^'\n]+\])'", source
            )
            self.assertIsNotNone(match, group)
            platforms[group] = json.loads(match[1])
        all_match = re.search(r"(?m)^\s*'(\[\{\"os\":[^'\n]+\])'$", source)
        self.assertIsNotNone(all_match)
        combined = json.loads(all_match[1])
        self.assertCountEqual(
            combined, [runner for group in platforms.values() for runner in group]
        )
        self.assertEqual([r["platform"] for r in platforms["linux"]], ["linux-x64"])
        self.assertEqual(
            {r["platform"] for r in platforms["macos"]}, {"macos-arm64", "macos-x64"}
        )
        self.assertEqual([r["platform"] for r in platforms["windows"]], ["windows-x64"])
        self.assertIn("inputs.platform != 'termux'", source)
        self.assertIn("inputs.platform == 'all' || inputs.platform == 'termux'", source)
        self.assertIn("inputs.platform || 'all'", source)

    def test_windows_bootstrap_prepares_its_tools_before_building(self):
        source = (gate.ROOT / "bootstrapping_ci.yml").read_text(encoding="utf-8")
        bootstrap = source.split("\n  bootstrap-termux:", 1)[0]
        steps = re.split(r"^      - ", bootstrap, flags=re.M)[1:]
        positions = []
        for command in (r".\.github\workflows\setup_windows_tool_cache.ps1", "makev.bat",
                        "& ./.github/workflows/prepare_v.ps1"):
            with self.subTest(command=command):
                matches = [step for step in steps if re.search(
                    rf"^        (?:run: |  ){re.escape(command)}$", step, re.M
                )]
                self.assertEqual(len(matches), 1)
                self.assertIn("        if: runner.os == 'Windows'\n", matches[0])
                self.assertNotIn("continue-on-error:", matches[0])
                positions.append(bootstrap.index(command))
        self.assertEqual(positions, sorted(positions))
        self.assertLess(positions[-1], bootstrap.index("Copy-Item v.exe"))
        self.assertIn(
            "    timeout-minutes: ${{ matrix.platform == 'macos-x64' && 60 || 40 }}\n",
            bootstrap,
        )

    def test_unformatted_files_fail_the_run_without_skipping_suites(self):
        jobs = self.caller_jobs()
        body = jobs["cleancode"]
        self.assertEqual(self.dependencies(body), {"preflight", "bootstrap-linux", "bootstrap-macos"})
        self.assertIn("(!inputs.portability || needs.bootstrap-macos.result == 'success')", body)
        self.assertIn("runs-on: ${{ inputs.portability && 'macos-15' || 'ubuntu-24.04' }}", body)
        self.assertIn("        run: ./v -silent test-cleancode\n", body)
        self.assertIn("        run: ./v -silent test-fmt\n", body)
        self.assertNotIn("continue-on-error:", body)
        for name, job in jobs.items():
            with self.subTest(job=name):
                self.assertNotIn("cleancode", self.dependencies(job) or set())
        bootstrap = (gate.ROOT / "bootstrapping_ci.yml").read_text(encoding="utf-8")
        self.assertNotRegex(bootstrap, r"test-(cleancode|fmt)")
        # The jobs above have no Windows, where these two check all files.
        self.assertIn("test-cleancode", (gate.ROOT / "windows_ci_tcc.yml").read_text(encoding="utf-8"))
        sanitizers = (gate.ROOT / "sanitized_ci.yml").read_text(encoding="utf-8")
        self.assertIn(r".\v.exe -silent test-cleancode",
                      sanitizers.split("\n  sanitize-address-msvc:\n", 1)[1])

    def test_fastc_only_push_skips_platform_workflows(self):
        paths = ["vlib/v/gen/fastc/codegen.v"]
        self.assertTrue(gate.should_run(paths, self.entries["fastc_ci.yml"]))
        self.assertTrue(gate.should_run(paths, self.entries["compiler_ci.yml"]))
        self.assertFalse(gate.should_run(paths, self.entries["linux_ci.yml"]))
        self.assertFalse(gate.should_run(paths, self.entries["windows_ci_gcc.yml"]))

    def test_ignore_then_reinclude_builders(self):
        self.assertTrue(gate.should_run(
            ["cmd/tools/builders/build.v"], self.entries["linux_ci.yml"]
        ))
        self.assertFalse(gate.should_run(
            ["cmd/tools/mytool.v"], self.entries["linux_ci.yml"]
        ))

    def test_docker_musl_harness_change_selects_docker_ci(self):
        self.assertTrue(gate.should_run(
            ["cmd/tools/test_if_v_test_system_works.v"], self.entries["docker_ci.yml"]
        ))
        self.assertFalse(gate.should_run(
            ["cmd/tools/unrelated.v"], self.entries["docker_ci.yml"]
        ))

    def test_workflow_only_changes_retain_lint(self):
        files = [str(gate.LANE_WORKFLOWS["portability"])]
        self.assertTrue(gate.should_run(files, self.entries["workflow_lint.yml"]))
        self.assertFalse(gate.should_run(files, self.entries["other_ci.yml"]))

    def test_caller_changes_run_formerly_self_selecting_inlined_workflows(self):
        files = [str(gate.CALLER)]
        for workflow in (
            "benchmark_footprint_json_decode.yml",
            "benchmark_footprint_json_encode.yml",
            "h2spec.yml",
            "more_extensive_but_slower_tests_ci.yml",
            "toml_ci.yml",
            "vinix_ci.yml",
            "wasm_backend_ci.yml",
            "workflow_lint.yml",
        ):
            with self.subTest(workflow=workflow):
                self.assertTrue(gate.should_run(files, self.entries[workflow]))
        self.assertFalse(gate.should_run(files, self.entries["module_docs_lint.yml"]))

    def test_unfiltered_workflow_runs_on_empty_diff(self):
        self.assertTrue(gate.should_run([], self.entries["tccbin_automation_contract.yml"]))
        self.assertFalse(gate.should_run([], self.entries["wasm_backend_ci.yml"]))
        self.assertFalse(gate.should_run([], self.entries["linux_ci.yml"]))

    class FakeAPI:
        def __init__(self, runs, marked, filtered=None):
            self.runs = runs
            self.marked = marked
            self.filtered = filtered or {}
            self.paths = []

        def get(self, path):
            self.paths.append(path)
            if path.startswith("actions/workflows/"):
                status = re.search(r"[?&]status=([^&]+)", path)[1]
                return {"workflow_runs": self.runs if status == "completed" else self.filtered[status]}
            run_id = int(path.split("/")[2])
            names = [gate.TESTED_MARK] if run_id in self.marked else []
            return {"artifacts": [{"name": name, "expired": False} for name in names]}

    def test_base_is_the_newest_finished_run_with_started_suites(self):
        runs = [
            {"id": 9, "head_sha": "after", "conclusion": "success"},
            {"id": 8, "head_sha": "c8", "conclusion": "cancelled"},
            {"id": 7, "head_sha": "c7", "conclusion": "success"},
            {"id": 6, "head_sha": "c6", "conclusion": "failure"},
            {"id": 5, "head_sha": "c5", "conclusion": "success"},
        ]
        api = self.FakeAPI(runs, marked={8, 6, 5})
        # Run 8 was cancelled and run 7 never started its suites, so their commits
        # are tested again from run 6 on.
        for lane, workflow in gate.LANE_WORKFLOWS.items():
            with self.subTest(lane=lane):
                api.paths.clear()
                self.assertEqual(gate.tested_base(api, "after", 10, lane, lambda c, a: True), "c6")
                self.assertIn(f"actions/workflows/{workflow.name}/runs?", api.paths[0])
                self.assertIn("status=completed", api.paths[0])
                self.assertNotIn("actions/runs/8/artifacts?name=ci-tested-commit", api.paths)

    def test_base_skips_the_current_run_and_unrelated_history(self):
        runs = [
            {"id": 10, "head_sha": "c10", "conclusion": "success"},
            {"id": 4, "head_sha": "rewritten", "conclusion": "success"},
            {"id": 3, "head_sha": "c3", "conclusion": "timed_out"},
        ]
        api = self.FakeAPI(runs, marked={10, 4, 3})
        ancestor = lambda commit, after: commit != "rewritten"
        self.assertIsNone(gate.tested_base(api, "after", 10, "master", ancestor))
        self.assertEqual(len(api.paths), 1)

    def test_base_looks_past_a_full_page_of_cancellations(self):
        unmarked = {"id": 100, "head_sha": "c100", "conclusion": "success", "run_number": 100}
        completed = [unmarked] + [
            {"id": n, "head_sha": f"c{n}", "conclusion": "cancelled", "run_number": n}
            for n in range(99, 100 - gate.MAX_RUNS, -1)
        ]
        filtered = {
            "success": [unmarked, {"id": 8, "head_sha": "c8", "conclusion": "success", "run_number": 8}],
            "failure": [{"id": 9, "head_sha": "c9", "conclusion": "failure", "run_number": 9}],
        }
        api = self.FakeAPI(completed, marked={8, 9}, filtered=filtered)
        self.assertEqual(gate.tested_base(api, "after", 101, "portability", lambda c, a: True), "c9")
        self.assertEqual(api.paths.count("actions/runs/100/artifacts?name=ci-tested-commit"), 1)
        self.assertEqual(api.paths[-1], "actions/runs/9/artifacts?name=ci-tested-commit")
        self.assertEqual(len(api.paths), 5)

    def test_memory_sanitizer_base_accepts_an_ancestor_with_portability_still_queued(self):
        def artifact(number):
            return {"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
                    "workflow_run": {"id": number, "head_branch": "master",
                                     "head_sha": f"{number:040x}"}}

        def run(number, **fields):
            repository = {"full_name": "vlang/v"}
            return {"path": str(gate.LANE_WORKFLOWS["portability"]), "event": "push",
                    "head_branch": "master", "head_sha": f"{number:040x}",
                    "status": "queued", "conclusion": None, "repository": repository,
                    "head_repository": repository} | fields

        expired = artifact(11)
        expired["expired"] = True
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        responses = {
            f"actions/artifacts?name={gate.MSAN_COMPILER_ARTIFACT}&per_page={gate.MAX_RUNS}":
                {"artifacts": [expired, *(artifact(number) for number in range(10, 3, -1))]},
            "actions/runs/8": run(8, event="workflow_dispatch"),
            "actions/runs/7": run(7, head_repository={"full_name": "fork/v"}),
            "actions/runs/6": run(6, path=str(gate.CALLER)),
            "actions/runs/5": run(5),
            "actions/runs/4": run(4),
            "actions/runs/5/jobs?filter=latest&per_page=100&page=1":
                {"jobs": self.successful_msan_jobs(f"{5:040x}")[:-1]},
            "actions/runs/4/jobs?filter=latest&per_page=100&page=1":
                {"jobs": self.successful_msan_jobs(f"{4:040x}")},
        }
        ancestor = lambda commit, _after: commit != f"{9:040x}"
        with patch.object(api, "get", side_effect=lambda path, **_: responses[path]):
            self.assertEqual(gate.msan_tested_base(api, "after", 10, ancestor), f"{4:040x}")
            responses["actions/runs/4"]["head_sha"] = f"{3:040x}"
            self.assertIsNone(gate.msan_tested_base(api, "after", 10, ancestor))

    def test_memory_sanitizer_reads_run_and_job_results_concurrently(self):
        sha = "a" * 40
        repository = {"full_name": "vlang/v"}
        responses = {
            f"actions/artifacts?name={gate.MSAN_COMPILER_ARTIFACT}&per_page={gate.MAX_RUNS}": {
                "artifacts": [{"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
                               "workflow_run": {"id": 20, "head_branch": "master", "head_sha": sha}},
                              {"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
                               "workflow_run": {"id": 19, "head_branch": "master", "head_sha": "b" * 40}}],
            },
            "actions/runs/20": {"path": str(gate.LANE_WORKFLOWS["portability"]), "event": "push",
                                "head_branch": "master", "head_sha": sha,
                                "repository": repository, "head_repository": repository},
            "actions/runs/20/jobs?filter=latest&per_page=100&page=1": {"jobs": self.successful_msan_jobs(sha)},
        }
        listing = f"actions/artifacts?name={gate.MSAN_COMPILER_ARTIFACT}&per_page={gate.MAX_RUNS}"
        for artifacts in (None, responses[listing]["artifacts"]):
            with self.subTest(prefetched=artifacts is not None):
                requests = Barrier(2, timeout=5)

                def get(path, *, cancel=None, missing_ok=False):
                    if path.startswith("actions/runs/"):
                        requests.wait()
                    return responses[path]

                api = gate.GitHubAPI("fixture-token", "vlang/v")
                with patch.object(api, "get", side_effect=get) as request:
                    self.assertEqual(
                        gate.msan_tested_base(api, "after", 21, lambda commit, after: True, artifacts),
                        sha,
                    )
                    self.assertEqual(request.call_count, 3 if artifacts is None else 2)

    def test_memory_sanitizer_checks_older_runs_concurrently_in_artifact_order(self):
        artifacts = [
            {"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
             "workflow_run": {"id": number, "head_branch": "master", "head_sha": f"{number:040x}"}}
            for number in (10, 9, 8, 7, 6)
        ]
        repository = {"full_name": "vlang/v"}
        requests = Barrier(3, timeout=5)
        older_returned = Event()
        obsolete_cancelled = Event()

        def get(path, *, cancel=None, missing_ok=False):
            _, _, number, *suffix = path.split("/")
            number = int(number)
            sha = f"{number:040x}"
            if suffix:
                return {"jobs": self.successful_msan_jobs(sha) if number in (9, 8) else []}
            if number in (9, 8, 7):
                requests.wait()
            if number == 7 and cancel.wait(2):
                obsolete_cancelled.set()
                raise CancelledError()
            if number == 9:
                self.assertTrue(older_returned.wait(5))
            if number == 8:
                older_returned.set()
            return {"path": str(gate.LANE_WORKFLOWS["portability"]), "event": "push",
                    "head_branch": "master", "head_sha": sha,
                    "repository": repository, "head_repository": repository}

        api = gate.GitHubAPI("fixture-token", "vlang/v")
        with patch.object(api, "get", side_effect=get) as request:
            self.assertEqual(gate.msan_tested_base(api, "after", 11, lambda c, a: True, artifacts),
                             f"{9:040x}")
        self.assertEqual(request.call_count, 8)
        self.assertTrue(obsolete_cancelled.is_set())

    def test_memory_sanitizer_does_not_retry_cancelled_requests(self):
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        cancel = Event()

        def obsolete_request(*_args, **_kwargs):
            cancel.set()
            raise TimeoutError("fixture timeout")

        with patch.object(gate, "urlopen", side_effect=obsolete_request) as request:
            with self.assertRaises(CancelledError):
                api.get("actions/runs/7", cancel=cancel)
            request.assert_called_once()
        with patch.object(gate, "urlopen", side_effect=TimeoutError("fixture timeout")) as request:
            with self.assertRaises(RuntimeError):
                api.get("actions/runs/7", cancel=Event())
            self.assertEqual(request.call_count, 3)

    def test_memory_sanitizer_stops_checking_jobs_for_rejected_runs(self):
        artifacts = [
            {"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
             "workflow_run": {"id": number, "head_branch": "master", "head_sha": f"{number:040x}"}}
            for number in (10, 9)
        ]
        rejected_jobs_started = Event()
        rejected_jobs_cancelled = Event()
        repository = {"full_name": "vlang/v"}

        def get(path, *, cancel=None, missing_ok=False):
            _, _, number, *suffix = path.split("/")
            number = int(number)
            sha = f"{number:040x}"
            if suffix:
                if number == 10:
                    rejected_jobs_started.set()
                    if cancel.wait(2):
                        rejected_jobs_cancelled.set()
                        raise CancelledError()
                    return {"jobs": []}
                self.assertTrue(rejected_jobs_cancelled.wait(2))
                return {"jobs": self.successful_msan_jobs(sha)}
            if number == 10:
                self.assertTrue(rejected_jobs_started.wait(2))
            return {"path": str(gate.LANE_WORKFLOWS["portability"]),
                    "event": "workflow_dispatch" if number == 10 else "push",
                    "head_branch": "master", "head_sha": sha,
                    "repository": repository, "head_repository": repository}

        api = gate.GitHubAPI("fixture-token", "vlang/v")
        with patch.object(api, "get", side_effect=get):
            self.assertEqual(gate.msan_tested_base(api, "after", 11, lambda *_: True, artifacts),
                             f"{9:040x}")

    def test_memory_sanitizer_stops_reading_metadata_for_failed_jobs(self):
        artifacts = [
            {"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
             "workflow_run": {"id": number, "head_branch": "master", "head_sha": f"{number:040x}"}}
            for number in (10, 9)
        ]
        slow_metadata_started = Event()
        slow_metadata_cancelled = Event()
        repository = {"full_name": "vlang/v"}

        def get(path, *, cancel=None, missing_ok=False):
            _, _, number, *suffix = path.split("/")
            number = int(number)
            sha = f"{number:040x}"
            if suffix:
                jobs = self.successful_msan_jobs(sha)
                if number == 10:
                    self.assertTrue(slow_metadata_started.wait(2))
                    jobs[0]["conclusion"] = "failure"
                return {"jobs": jobs}
            if number == 10:
                slow_metadata_started.set()
                self.assertTrue(cancel.wait(2))
                slow_metadata_cancelled.set()
                raise CancelledError()
            self.assertTrue(slow_metadata_cancelled.wait(2))
            return {"path": str(gate.LANE_WORKFLOWS["portability"]), "event": "push",
                    "head_branch": "master", "head_sha": sha,
                    "repository": repository, "head_repository": repository}

        api = gate.GitHubAPI("fixture-token", "vlang/v")
        with patch.object(api, "get", side_effect=get):
            self.assertEqual(gate.msan_tested_base(api, "after", 11, lambda *_: True, artifacts),
                             f"{9:040x}")
        self.assertTrue(slow_metadata_cancelled.is_set())

    def test_memory_sanitizer_looks_past_missing_runs_or_jobs(self):
        repository = {"full_name": "vlang/v"}
        artifacts = [
            {"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
             "workflow_run": {"id": number, "head_branch": "master", "head_sha": f"{number:040x}"}}
            for number in (10, 9)
        ]
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        for endpoint in ("actions/runs/10", "actions/runs/10/jobs?filter=latest&per_page=100&page=1"):
            for has_baseline in (False, True):
                requests = []
                error_body = BytesIO(b"{}")

                def response(request, *, timeout):
                    path = request.full_url.split("/repos/vlang/v/", 1)[1]
                    requests.append(path)
                    if path == endpoint:
                        raise HTTPError(request.full_url, 404, "Not Found", None, error_body)
                    _, _, number, *suffix = path.split("/")
                    sha = f"{int(number):040x}"
                    if suffix:
                        payload = {"jobs": self.successful_msan_jobs(sha)}
                    else:
                        payload = {"path": str(gate.LANE_WORKFLOWS["portability"]), "event": "push",
                                   "head_branch": "master", "head_sha": sha,
                                   "repository": repository, "head_repository": repository}
                    return StringIO(json.dumps(payload))

                with self.subTest(endpoint=endpoint, has_baseline=has_baseline), \
                        patch.object(gate, "urlopen", side_effect=response):
                    candidates = artifacts if has_baseline else artifacts[:1]
                    base = gate.msan_tested_base(api, "after", 11, lambda *_: True, candidates)
                    self.assertEqual(base, f"{9:040x}" if has_baseline else None)
                    self.assertEqual(requests.count(endpoint), 1)
                    self.assertTrue(error_body.closed)

    def test_missing_ok_keeps_retrying_server_errors(self):
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        error = HTTPError("https://api.github.com", 503, "Service Unavailable", None, None)
        with patch.object(gate, "urlopen", side_effect=error) as request:
            with self.assertRaises(RuntimeError):
                api.get("actions/runs/10", missing_ok=True)
            self.assertEqual(request.call_count, 3)

    def test_memory_sanitizer_retries_an_unavailable_artifact_prefetch(self):
        listing = f"actions/artifacts?name={gate.MSAN_COMPILER_ARTIFACT}&per_page={gate.MAX_RUNS}"
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory) / "artifacts.json"
            for contents in (None, "{", "null", "[]"):
                with self.subTest(contents=contents):
                    if contents is not None:
                        output.write_text(contents, encoding="utf-8")
                    api = gate.GitHubAPI("fixture-token", "vlang/v")
                    with (patch.dict(os.environ, {"CI_MSAN_ARTIFACTS": str(output)}),
                          patch.object(gate, "GitHubAPI", return_value=api),
                          patch.object(api, "get", return_value={"artifacts": []}) as request):
                        self.assertIsNone(gate.main_base("after", "portability", msan_compiler=True))
                    if contents == "[]":
                        request.assert_not_called()
                    else:
                        request.assert_called_once_with(listing)

    @staticmethod
    def successful_msan_jobs(sha):
        return [{"name": name, "head_sha": sha, "status": "completed", "conclusion": "success"}
                for name in sorted(gate.MSAN_TEST_JOBS)]

    def test_memory_sanitizer_shards_can_span_workflow_job_pages(self):
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        sha = "a" * 40
        jobs = self.successful_msan_jobs(sha)
        first_page = [{"name": "portability / unrelated matrix job"}] * 99 + jobs[:1]
        with patch.object(api, "get", side_effect=[{"jobs": first_page}, {"jobs": jobs[1:]}]) as get:
            self.assertTrue(gate.msan_shards_passed(api, 100, sha))
            get.assert_called_with("actions/runs/100/jobs?filter=latest&per_page=100&page=2",
                                   cancel=None, missing_ok=True)

    def test_memory_sanitizer_accepts_complete_historical_job_matrices(self):
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        sha = "a" * 40
        examples = self.successful_msan_jobs(sha)[-1]
        self.assertEqual(examples["name"], gate.MSAN_EXAMPLES_JOB)
        old_compilers = [dict(examples, name=name) for name in sorted(gate.MSAN_LEGACY_COMPILER_JOBS)]
        paired_compilers = [dict(examples, name=name) for name in sorted(gate.MSAN_PAIRED_COMPILER_JOBS)]
        old_examples = [dict(examples, name=name) for name in sorted(gate.MSAN_LEGACY_EXAMPLE_JOBS)]
        cases = (
            (old_compilers + [examples], True),
            (paired_compilers + [examples], True),
            (paired_compilers[:-1] + [examples], False),
            (paired_compilers[:-1] + self.successful_msan_jobs(sha)[:1] + [examples], False),
            (old_compilers + old_examples, True),
            (old_compilers[:-1] + [examples], False),
            (old_compilers + old_examples[:1], False),
            (old_compilers + [old_examples[0], dict(old_examples[1], conclusion="failure")], False),
        )
        for jobs, passed in cases:
            with self.subTest(jobs=jobs), patch.object(api, "get", return_value={"jobs": jobs}):
                self.assertEqual(gate.msan_shards_passed(api, 100, sha), passed)

    def test_memory_sanitizer_requires_both_compiler_shards(self):
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        sha = "a" * 40
        jobs = self.successful_msan_jobs(sha)
        self.assertIn(jobs[0]["name"], gate.MSAN_COMPILER_JOBS)
        with patch.object(api, "get", return_value={"jobs": jobs[1:]}):
            self.assertFalse(gate.msan_shards_passed(api, 100, sha))

    def test_memory_sanitizer_expands_history_for_a_passing_candidate(self):
        sha = "a" * 40
        artifacts = [{"name": gate.MSAN_COMPILER_ARTIFACT, "expired": False,
                      "workflow_run": {"id": 20, "head_branch": "master", "head_sha": sha}}]
        repository = {"full_name": "vlang/v"}
        run = {"path": str(gate.LANE_WORKFLOWS["portability"]), "event": "push",
               "head_branch": "master", "head_sha": sha, "repository": repository,
               "head_repository": repository}
        for recent, passing, fetched in ((True, True, False), (False, False, False),
                                         (False, True, False), (False, True, True)):
            with self.subTest(recent=recent, passing=passing, fetched=fetched):
                ancestor = Mock(side_effect=[recent, fetched])
                expand = Mock(return_value=fetched)
                jobs = self.successful_msan_jobs(sha)
                if not passing:
                    jobs.pop()
                responses = {
                    "actions/runs/20": run,
                    "actions/runs/20/jobs?filter=latest&per_page=100&page=1": {"jobs": jobs},
                }
                api = gate.GitHubAPI("fixture-token", "vlang/v")
                with patch.object(api, "get", side_effect=lambda path, **_: responses[path]):
                    base = gate.msan_tested_base(api, "after", 21, ancestor, artifacts,
                                                 expand_history=expand)
                self.assertEqual(base, sha if passing and (recent or fetched) else None)
                self.assertEqual(expand.call_count, int(passing and not recent))

    def test_memory_sanitizer_requires_every_shard_to_pass_at_the_candidate_sha(self):
        api = gate.GitHubAPI("fixture-token", "vlang/v")
        sha = "a" * 40
        for changes in ({"status": "in_progress", "conclusion": None},
                        {"conclusion": "failure"}, {"conclusion": "skipped"},
                        {"head_sha": "b" * 40}):
            with self.subTest(changes=changes):
                jobs = self.successful_msan_jobs(sha)
                jobs[-1].update(changes)
                with patch.object(api, "get", return_value={"jobs": jobs}):
                    self.assertFalse(gate.msan_shards_passed(api, 100, sha))

    def test_memory_sanitizer_selects_only_its_suite_and_runs_without_a_diff(self):
        for paths, selected in ((None, "true"), (["README.md"], "false"),
                                (["vlib/v/ast/ast.v"], "true")):
            with self.subTest(paths=paths), tempfile.TemporaryDirectory() as directory:
                output = Path(directory) / "output"
                expand_history = Mock()
                with (patch.dict(os.environ, {"CI_AFTER": "after", "GITHUB_OUTPUT": str(output)}),
                      patch("sys.argv", ["ci_gate_paths.py", "msan-compiler"]),
                      patch.object(gate, "msan_history_expander", return_value=expand_history),
                      patch.object(gate, "main_base", return_value=None) as base,
                      patch.object(gate, "changed_paths", return_value=paths)):
                    gate.main()
                base.assert_called_once_with("after", "portability", True, expand_history=expand_history)
                self.assertEqual(output.read_text(), f"sanitized_ci={selected}\n")

    def test_failure_to_compute_diff_runs_all(self):
        self.assertTrue(all(gate.should_run(None, e) for e in self.entries.values()))

    def test_path_selection_includes_both_names_of_a_moved_file(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)

            def git(*args):
                return subprocess.check_output(
                    ["git", "-c", "user.name=CI", "-c", "user.email=ci@example.com",
                     "-C", directory, *args], text=True,
                ).strip()

            git("init", "--quiet")
            git("config", "diff.renames", "true")
            old_path, new_path = "vlib/v/parser/parser.v", "archived notes.md"
            source = root / old_path
            source.parent.mkdir(parents=True)
            source.write_text("module parser\n")
            git("add", old_path)
            git("commit", "--quiet", "-m", "add source")
            before = git("rev-parse", "HEAD")
            git("mv", old_path, new_path)
            git("commit", "--quiet", "-m", "move source")
            after = git("rev-parse", "HEAD")

            cwd = Path.cwd()
            try:
                os.chdir(root)
                changed = gate.changed_paths(before, after)
            finally:
                os.chdir(cwd)
            self.assertCountEqual(changed, [old_path, new_path])
            sanitizer = self.entries["sanitized_ci.yml"]
            self.assertFalse(gate.should_run_in_lane([new_path], sanitizer, "portability"))
            self.assertTrue(gate.should_run_in_lane(changed, sanitizer, "portability"))

    def test_shallow_diff_requires_complete_history_after_the_tested_base(self):
        with tempfile.TemporaryDirectory() as directory:
            source = Path(directory) / "source"
            subprocess.run(["git", "init", "--quiet", "--initial-branch=master", str(source)], check=True)

            def git(*args, data=None):
                return subprocess.run(
                    ["git", "-c", "user.name=CI", "-c", "user.email=ci@example.com", "-C", str(source), *args],
                    input=data, capture_output=True, check=True, text=True,
                ).stdout.strip()

            empty = git("mktree", data="")
            blob = git("hash-object", "-w", "--stdin", data="Docs\n")
            docs = git("mktree", data=f"100644 blob {blob}\tREADME.md\n")
            earlier = git("commit-tree", empty, "-m", "earlier")
            base = git("commit-tree", empty, "-p", earlier, "-m", "base")
            main = git("commit-tree", docs, "-p", base, "-m", "docs")
            side = base
            for index in range(3):
                side = git("commit-tree", empty, "-p", side, "-m", f"side {index}")
            merge = git("commit-tree", docs, "-p", main, "-p", side, "-m", "merge")
            git("update-ref", "HEAD", merge)
            git("branch", "docs", main)
            git("config", "uploadpack.allowFilter", "true")

            cases = ((None, 3, merge, None), (None, 6, merge, ["README.md"]), ("docs", 2, main, ["README.md"]))
            for branch, depth, head, expected in cases:
                with self.subTest(branch=branch, depth=depth):
                    checkout = Path(directory) / f"depth-{depth}"
                    branch_args = ["--branch", branch] if branch else []
                    subprocess.run(
                        ["git", "clone", "--quiet", "--no-checkout", "--depth", str(depth),
                         *branch_args, source.as_uri(), checkout],
                        check=True,
                    )
                    cwd = Path.cwd()
                    try:
                        os.chdir(checkout)
                        self.assertTrue(gate.is_ancestor(base, head))
                        self.assertEqual(gate.changed_paths(base, head), expected)
                        expand = gate.msan_history_expander(head)
                        with patch.object(subprocess, "run", wraps=subprocess.run) as command:
                            self.assertEqual(gate.changed_paths(base, head, expand), ["README.md"])
                            if expected is None:
                                self.assertTrue(expand())
                            fetches = [call.args[0] for call in command.call_args_list
                                       if call.args[0][:2] == ["git", "fetch"]]
                        self.assertEqual(len(fetches), int(expected is None))
                        if fetches:
                            self.assertEqual(fetches[0][-1], head)
                            self.assertIn(f"--depth={gate.MAX_DIFF_COMMITS + 1}", fetches[0])
                        if head == merge and expected is not None:
                            with patch.object(gate, "MAX_DIFF_COMMITS", 4):
                                self.assertIsNone(gate.changed_paths(base, head))
                    finally:
                        os.chdir(cwd)

    def test_shared_compiler_changes_run_all_consumers(self):
        for path in sorted(gate.SHARED_COMPILER_FILES | {".github/actions/setup-v/action.yml"}):
            with self.subTest(path=path):
                self.assertTrue(all(gate.should_run([path], e) for e in self.entries.values()))

    def test_ordered_negative_patterns(self):
        self.assertFalse(gate.path_is_selected(
            "vlib/json2/strict/tokenizer.v", "paths",
            ["vlib/json2/**", "!vlib/json2/strict/**"],
        ))
        self.assertTrue(gate.path_is_selected(
            "vlib/json2/strict/tokenizer.v", "paths",
            ["vlib/json2/**", "!vlib/json2/strict/**", "vlib/json2/strict/**"],
        ))


if __name__ == "__main__":
    unittest.main()
