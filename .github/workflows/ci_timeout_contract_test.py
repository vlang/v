#!/usr/bin/env python3
"""Check that CI scheduling changes retain every suite and all shard indices."""

from concurrent.futures import ThreadPoolExecutor
import hashlib
import itertools
import os
from pathlib import Path
import re
import runpy
import shutil
import subprocess
import sys
import tempfile
import textwrap
from threading import Barrier, local
from types import SimpleNamespace
from unittest.mock import patch

from msan_build_examples import example_filters


ROOT = Path(__file__).resolve().parents[2]
NATIVE_OBJECT_WRAPPER = ".github/workflows/run_with_native_object_cache.sh"
MSAN_LIBRARY_TEST_ARGS = "-cflags -fsanitize=memory -ldflags -fuse-ld=lld-18 -silent test-self -msan-compiler vlib"


def require(condition, message):
    if not condition:
        raise SystemExit(message)


def job(workflow, name):
    match = re.search(
        rf"^  {re.escape(name)}:\n(.*?)(?=^  [\w-]+:\n|\Z)",
        workflow,
        re.MULTILINE | re.DOTALL,
    )
    require(match is not None, f"missing job: {name}")
    return match.group(1)


def field(text, name, indent):
    values = re.findall(rf"^{' ' * indent}{re.escape(name)}: (.+)$", text, re.MULTILINE)
    require(len(values) == 1, f"expected exactly one {name} field")
    return values[0]


def axis(text, name):
    # Prettier puts a list that does not fit on the line of its key on the next one.
    text = re.sub(rf"^(        {name}:)\n {{10}}(?=\[)", r"\1 ", text, flags=re.MULTILINE)
    value = field(text, name, 8)
    require(value.startswith("[") and value.endswith("]"), f"invalid {name} axis")
    return [part.strip() for part in value[1:-1].split(",")]


def command_step(text, command):
    steps = re.split(r"^      - ", text, flags=re.MULTILINE)[1:]
    matches = [step for step in steps if f"        run: {command}\n" in step]
    require(len(matches) == 1, f"expected exactly one step for: {command}")
    return matches[0]


def routed_command(text, command, condition):
    step = command_step(text, command)
    require(field(step, "if", 8) == condition, f"wrong suite routing: {command}")


def script_step(text, command):
    steps = re.split(r"^      - ", text, flags=re.MULTILINE)[1:]
    matches = [
        step for step in steps
        if re.search(rf"^          {re.escape(command)}$", step, re.MULTILINE)
    ]
    require(len(matches) == 1, f"expected exactly one script step for: {command}")
    return matches[0]


def check_linux(workflow):
    tcc = job(workflow, "tcc-linux")
    require(axis(tcc, "shard") == ["0", "1", "2"], "Linux TCC must schedule all three shards")
    require(field(tcc, "fail-fast", 6) == "false", "Linux TCC must run every shard")
    require("include:" not in tcc and "exclude:" not in tcc, "unexpected Linux TCC matrix overrides")
    tests = command_step(tcc, "v run ci/linux_ci.vsh self_tests_vprod_tcc")
    require(field(tests, "VTEST_SELF_SHARD_INDEX", 10) == "${{ matrix.shard }}", "Linux TCC shard index")
    require(field(tests, "VTEST_SELF_SHARD_COUNT", 10) == "'3'", "Linux TCC shard count")
    require("VTEST_ONLY" not in tcc, "Linux TCC must retain the full self-test selection")
    condition = field(tests, "if", 8)
    require("steps.install_dependencies.outcome == 'success'" in condition, "all Linux TCC shards need dependencies")
    require("matrix.shard != 0 || steps.test_inline_assembly.outcome == 'success'" in condition,
            "nonzero Linux TCC shards must run without the serial checks")
    for task in ("test_v_to_c_tcc", "build_examples_tcc"):
        step = command_step(tcc, f"v run ci/linux_ci.vsh {task}")
        require("matrix.shard == 0" in field(step, "if", 8), f"{task} must run once")
    binaries = command_step(tcc, "v run ci/linux_ci.vsh build_vbinaries_tcc")
    require(field(binaries, "VFLAGS", 10) == "${{ env.VFLAGS }} -parallel-cc",
            "Linux TCC production build checks need parallel C compilation")

    for compiler in ["gcc", "clang"]:
        name = f"{compiler}-linux-self-tests"
        lane = job(workflow, name)
        require(field(lane, "if", 4) == "github.ref == 'refs/heads/master'", name)
        require(field(lane, "fail-fast", 6) == "false", f"{name} must run every shard")
        require(field(lane, "timeout-minutes", 4) == "121", f"{name} timeout changed")
        require("include:" not in lane, f"{name} has unexpected matrix additions")
        cases = list(itertools.product(axis(lane, "suite"), axis(lane, "shard")))
        excluded = re.findall(
            r"^          - suite: (\w+)\n            shard: (\d+)$",
            lane,
            re.MULTILINE,
        )
        require(len(excluded) == 3 and len(set(excluded)) == 3, f"{name} exclusions")
        require(set(excluded) <= set(cases), f"{name} excludes nonexistent cases")
        cases = [case for case in cases if case not in excluded]
        expected = [("default", str(shard)) for shard in range(4)]
        expected.append(("strict", "0"))
        require(sorted(cases) == sorted(expected), f"{name} loses or duplicates suite coverage")
        require(field(lane, "VFLAGS", 6) == f"-cc {compiler}", f"{name} compiler")
        require(field(lane, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard }}", name)
        require(
            field(lane, "VTEST_SELF_SHARD_COUNT", 6)
            == "${{ matrix.suite == 'strict' && '1' || '4' }}",
            f"{name} shard count must match the scheduled indices",
        )
        require("VTEST_ONLY" not in lane, f"{name} must retain the full suite selection")
        setup = "uses: ./.github/actions/setup-v"
        dependencies = f"v run ci/linux_ci.vsh install_dependencies_for_examples_and_tools_{compiler}"
        command_step(lane, dependencies)
        require(setup in lane and lane.index(setup) < lane.index(dependencies), f"{name} setup order")
        for suite, task in [("default", compiler), ("strict", f"cstrict_{compiler}")]:
            command = f"v run ci/linux_ci.vsh self_tests_{task}"
            routed_command(lane, command, f"matrix.suite == '{suite}'")
            require(lane.index(dependencies) < lane.index(command), f"{name} dependency order")
        # The suites run the compiler of the run's first job, and do not build their own.
        require(" cmd/v" not in lane and "-prod" not in lane, f"{name} must not build V")
        serial = job(workflow, f"{compiler}-linux")
        require("steps.self_tests" not in serial, f"{compiler} checks depend on a moved step")
        examples = command_step(serial, f"v run ci/linux_ci.vsh build_examples_{compiler}")
        require(
            "steps.test_pure_v_math_module.outcome == 'success'" in field(examples, "if", 8),
            f"{compiler} examples must still run after the serial checks",
        )
        check_background_valgrind(serial, compiler)


def check_background_valgrind(lane, compiler):
    script = "sh .github/workflows/background_task.sh"
    task = {"gcc": "valgrind_v_c_gcc", "clang": "valgrind_clang"}[compiler]
    start = f"{script} start valgrind v run ci/linux_ci.vsh {task}"
    wait = f"{script} wait valgrind"
    for command in (start, wait):
        step = command_step(lane, command)
        require("continue-on-error:" not in step, f"{compiler} Valgrind must be able to fail the job")
        require("success()" in field(step, "if", 8), f"{compiler} Valgrind must always run")
    dependencies = f"v run ci/linux_ci.vsh install_dependencies_for_examples_and_tools_{compiler}"
    require(lane.index(dependencies) < lane.index(start), f"{compiler} Valgrind needs its package")
    require(lane.index(start) < lane.index(f"v run ci/linux_ci.vsh run_sanitizers_{compiler}"),
            f"{compiler} Valgrind must run next to the other checks")
    require(not re.search(r"^      - ", lane[lane.index(wait):], re.MULTILINE),
            f"{compiler} must wait for Valgrind in its last step")


def check_macos_self_tests(workflow):
    checks = job(workflow, "clang-macos")
    shards = job(workflow, "clang-macos-self-tests")
    images = ["macos-15", "macos-26"]
    require(axis(checks, "os") == images, "macOS checks must cover both runner images")
    require(axis(shards, "os") == images, "macOS shards must cover both runner images")
    require(axis(shards, "shard") == ["1", "2", "3", "4"], "macOS needs four independent shard jobs")
    require(field(checks, "VTEST_SELF_SHARD_INDEX", 6) == "'0'", "macOS checks must retain shard 0")
    require(field(shards, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard }}", "macOS shard index")
    require(field(shards, "timeout-minutes", 4) == "90", "macOS shard deadline changed")
    for lane in [checks, shards]:
        require("include:" not in lane and "exclude:" not in lane, "macOS must schedule every shard")
        require(field(lane, "fail-fast", 6) == "false", "macOS must run every shard after a failure")
        require(field(lane, "VTEST_SELF_SHARD_COUNT", 6) == "'5'", "macOS shard counts must match")
        require(field(lane, "VJOBS", 6) == "'3'", "macOS workers must fit the hosted runner")
        require(field(lane, "VFLAGS", 6) == "-cc clang", "macOS test compiler flags changed")
        require(
            re.search(r"^      VTEST_ONLY(?:_FN)?:", lane, re.MULTILINE) is None,
            "macOS must retain the full self-test selection",
        )
        setup = "uses: ./.github/actions/setup-v"
        require(lane.count(setup) == 1, "macOS needs the shared optimized compiler setup")
        require(field(lane, "use-prebuilt", 10) == "'true'", "macOS must reuse exact-commit vprod")
        dependencies = "v run ci/macos_ci.vsh install_iconv"
        command_step(lane, dependencies)
        tests = "v run ci/macos_ci.vsh self_tests"
        step = command_step(lane, tests)
        require("        if:" not in step, "macOS shard must run after successful setup")
        require("VTEST_SELF_SHARD_INDEX" not in step, "macOS must run only its assigned shard")
        require(lane.index(setup) < lane.index(dependencies) < lane.index(tests), "macOS setup order")


def check_macos(workflow):
    lane = job(workflow, "tools-macos")
    cases = list(itertools.product(axis(lane, "cc"), axis(lane, "suite"), axis(lane, "shard")))
    expected = list(itertools.product(["clang"], ["default", "strict"], ["0", "1"]))
    require(sorted(cases) == sorted(expected), "macOS tools loses or duplicates suite coverage")
    require("exclude:" not in lane and "include:" not in lane, "unexpected macOS matrix overrides")
    require(field(lane, "fail-fast", 6) == "false", "macOS must run every shard")
    require(field(lane, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard }}", "macOS shard index")
    require(field(lane, "VTEST_SELF_SHARD_COUNT", 6) == "'2'", "macOS shard count")
    require("VTEST_ONLY" not in lane, "macOS must retain the full tool suite selection")
    routed_command(lane, "./v -silent -N -W -check build-tools", "matrix.suite == 'default' && matrix.shard == 0")
    routed_command(lane, "./v -silent test-self cmd", "matrix.suite == 'default'")
    routed_command(lane, "./v -silent -W -cstrict test-self cmd", "matrix.suite == 'strict'")


def check_emulated(workflow, name, arch, timeout, tests):
    """All V source processing and executable checks run on the target. Only the
    snapshot and generated C projects are compiled on the x86 host."""
    lane = job(workflow, name)
    require(field(lane, "timeout-minutes", 4) == timeout, f"{arch} needs time for tests after bootstrap")
    commands = [
        f"          sudo apt-get install -q -y gcc-{arch}-linux-gnu\n",
        f"          sh .github/workflows/bootstrap_emulated.sh snapshot {arch}\n",
        f"            sh .github/workflows/bootstrap_emulated.sh generate {arch}\n",
        '          PATH="$RUNNER_TEMP/cross-gcc:$PATH" make --no-print-directory -C vbootstrap.project\n',
        f"            sh .github/workflows/bootstrap_emulated.sh install {arch}\n",
        "            V_CI_SOURCE_BUILD=1 V_CI_VPROD_STAGE=generate sh .github/workflows/prepare_v.sh\n",
        '          PATH="$RUNNER_TEMP/cross-gcc:$PATH" make --no-print-directory -C vprod.project\n',
        "            V_CI_SOURCE_BUILD=1 V_CI_VPROD_STAGE=install sh .github/workflows/prepare_v.sh\n",
        *[f"            {test}\n" for test in tests],
    ]
    require(all(lane.count(command) == 1 for command in commands), f"{arch} coverage changed")
    positions = [lane.index(command) for command in commands]
    require(positions == sorted(positions), f"{arch} native bootstrap, cross compile and test order changed")
    require(lane.count("uses: uraimo/run-on-arch-action@") == 3, f"{arch} must execute every compiler on the target")
    require(lane.count(f"          arch: {arch}\n") == 3, f"{arch} container architecture changed")
    require(field(lane, "if", 4) == "github.ref == 'refs/heads/master' || github.event_name == 'workflow_dispatch'",
            f"{arch} must allow feature-branch validation")
    steps = re.split(r"^      - ", lane, flags=re.MULTILINE)[1:]
    for command in (commands[2], commands[4], commands[5], commands[7], *commands[8:]):
        step = next(step for step in steps if command in step)
        require(f"          arch: {arch}\n" in step, f"{arch} V execution moved to the host")
    for command in (commands[1], commands[3], commands[6]):
        step = next(step for step in steps if command in step)
        require("uses: uraimo/run-on-arch-action@" not in step,
                f"{arch} C compilation must run on the host")


def check_riscv(workflow):
    check_emulated(workflow, "riscv64_linux", "riscv64", "180", [
        "VTEST_RUN_TIMEOUT=3600 ./v test vlib/builtin",
        "export VTEST_RUN_TIMEOUT=1800",
        "./v test vlib/os vlib/encoding/binary",
        "./v test vlib/v/slow_tests/assembly",
        "VTEST_ONLY=closure ./v test vlib/v/tests",
    ])
    require("exec riscv64-linux-gnu-gcc -mno-relax" in workflow, "relaxed links of V take minutes")


def check_s390x(workflow):
    check_emulated(workflow, "s390x_linux", "s390x", "120", [
        "export VTEST_RUN_TIMEOUT=1800",
        "./v test vlib/builtin",
        "./v test vlib/os vlib/encoding/binary",
        "./v test vlib/v/tests/fns/closure_test.v",
    ])


def check_openbsd(workflow):
    lane = job(workflow, "tools-openbsd")
    require(field(lane, "timeout-minutes", 4) == "35", "OpenBSD needs time after VM bootstrap")
    cases = list(itertools.product(axis(lane, "cc"), axis(lane, "suite"), axis(lane, "shard")))
    excluded = re.findall(
        r"^          - cc: (\w+)\n            suite: (\w+)$", lane, re.MULTILINE
    )
    require(len(re.findall(r"^          - ", lane, re.MULTILINE)) == 1, "unexpected OpenBSD exclusions")
    require(excluded == [("tcc", "strict")], "only unsupported TCC strict cases may be excluded")
    require("include:" not in lane, "unexpected OpenBSD matrix additions")
    cases = [case for case in cases if case[:2] not in excluded]
    expected = [
        (compiler, suite, str(shard))
        for compiler, suite in [("tcc", "default"), ("clang", "default"), ("clang", "strict")]
        for shard in range(3)
    ]
    require(sorted(cases) == sorted(expected), "OpenBSD loses or duplicates suite coverage")
    require(field(lane, "fail-fast", 6) == "false", "OpenBSD must run every shard")
    require(field(lane, "V_CI_SUITE", 6) == "${{ matrix.suite }}", "OpenBSD suite selection")
    require(field(lane, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard }}", "OpenBSD shard index")
    require(field(lane, "VTEST_SELF_SHARD_COUNT", 6) == "'3'", "OpenBSD shard count")
    forwarded = field(lane, "environment_variables", 10).split()
    require(
        {"V_CI_SUITE", "VTEST_SELF_SHARD_INDEX", "VTEST_SELF_SHARD_COUNT"} <= set(forwarded),
        "OpenBSD VM must receive its complete suite/shard selection",
    )


def check_bsd_compilers(workflow):
    for system in ("freebsd", "openbsd"):
        producer = job(workflow, f"tools-{system}-compiler")
        consumers = job(workflow, f"tools-{system}")
        require("\n    needs:" not in producer and "\n    if:" not in producer, f"{system} compiler must always build")
        require(field(consumers, "needs", 4) == f"tools-{system}-compiler", f"{system} tests need the compiler")
        require("\n    if:" not in consumers, f"{system} tests need the compiler of their producer")
        for name in ("operating_system", "version"):
            require(field(producer, name, 10) == field(consumers, name, 10), f"{system} VMs must be the same")
        artifact = f"v-tools-{system}-${{{{ github.sha }}}}"
        for lane in (producer, consumers):
            require(lane.count(f"          name: {artifact}\n") == 1, f"{system} compiler of this commit")
        build = ["          gmake BOOTSTRAP_STAGES=2\n", "          ./v self -prod -cc clang -parallel-cc -showcc\n",
                 "sha256sum v > v.sha256", "uses: actions/upload-artifact@"]
        require(all(producer.count(step) == 1 for step in build), f"{system} compiler build changed")
        positions = [producer.index(step) for step in build]
        require(positions == sorted(positions), f"publish the {system} compiler with its checksum")
        require("shell: cpa.sh {0} --sync-files both\n" in producer, f"{system} VM must return the compiler")
        require("VFLAGS" not in producer, f"the {system} compiler must not depend on the flags of a suite")
        use = ["uses: actions/download-artifact@", "sha256sum --check v.sha256", "uses: cross-platform-actions/action@",
               "gmake latest_vc latest_tcc", "install -m 755 tools-compiler/v v", "sudo ./v symlink"]
        require(all(consumers.count(step) == 1 for step in use), f"{system} compiler use changed")
        positions = [consumers.index(step) for step in use]
        require(positions == sorted(positions), f"verify and install the {system} compiler before use")
        download = next(step for step in consumers.split("\n      - ") if "actions/download-artifact@" in step)
        require("continue-on-error:" not in download, f"{system} jobs do not build their own compiler")
        require("BOOTSTRAP_STAGES" not in consumers and "v self" not in consumers, f"{system} jobs must not build V")
    producer = job(workflow, "tools-docker-ubuntu-musl-compiler")
    consumers = job(workflow, "tools-docker-ubuntu-musl")
    require("\n    needs:" not in producer, "the musl compiler must not wait for tests")
    require(field(consumers, "needs", 4) == "tools-docker-ubuntu-musl-compiler", "musl tests need their compiler")
    require(field(producer, "image", 6) == field(consumers, "image", 6), "musl compiler and tests need one container")
    artifact = "          name: v-tools-ubuntu-musl-${{ github.sha }}\n"
    require(producer.count(artifact) == 1 and consumers.count(artifact) == 1, "musl compiler of this commit")
    require("BOOTSTRAP_STAGES" not in consumers and "v self" not in consumers, "musl jobs must not build V")
    require("install_shared_v.sh tools-compiler v" in consumers, "musl jobs verify their compiler")


def check_docker_ubuntu_musl(workflow):
    producer = job(workflow, "docker-ubuntu-musl-compiler")
    consumers = job(workflow, "docker-ubuntu-musl")
    require("\n    needs:" not in producer, "the musl compiler must not wait for tests")
    require(field(consumers, "needs", 4) == "docker-ubuntu-musl-compiler", "musl tests need their compiler")
    require("    container: &ubuntu_musl_container\n" in producer and "    container: *ubuntu_musl_container\n" in consumers,
            "musl compiler and tests need one container")
    artifact = "          name: v-ubuntu-musl-${{ github.sha }}\n"
    require(producer.count(artifact) == 1 and consumers.count(artifact) == 1, "musl compiler of this commit")
    require("-o v cmd/v" not in consumers and "v self" not in consumers, "musl shards must not build V")
    shards = axis(consumers, "shard")
    require(shards == list(map(str, range(len(shards)))), "musl tests must schedule every shard")
    require(field(consumers, "VTEST_SELF_SHARD_COUNT", 6) == f"'{len(shards)}'", "musl shard count")
    require(field(consumers, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard }}", "musl shard index")
    require(consumers.index("install_shared_v.sh shared-compiler v") < consumers.index("./v -silent test-self vlib"),
            "verify and install the musl compiler before its use")
    step = script_step(consumers, "./v -silent test-self vlib")
    require("\n        if:" not in step, "every musl shard runs its part of the library tests")


def check_windows_multiwindow(workflow, serial, name):
    """The D3D11 tests take four minutes, so only the job of their own runs them."""
    lane = job(workflow, name)
    for test in ("vlib/gg/legacy_import_multiwindow_isolation_test.v",
                 "vlib/gg/multiwindow_render_runtime_contract_test.v", "vlib/x/multiwindow/multiwindow_test.v"):
        require(test in lane and test not in serial, f"only {name} must run {test}")


def check_windows_gcc(workflow):
    lane = job(workflow, "gcc-windows-self-tests")
    require(axis(lane, "shard") == ["0", "1", "2", "3"], "Windows GCC must schedule all four shards")
    require("exclude:" not in lane and "include:" not in lane, "unexpected Windows GCC matrix overrides")
    require(field(lane, "fail-fast", 6) == "false", "Windows GCC must run every shard")
    require(field(lane, "timeout-minutes", 4) == "150", "Windows GCC deadline changed")
    require(field(lane, "VFLAGS", 6) == "-cc gcc", "Windows GCC compiler changed")
    require(field(lane, "VJOBS", 6) == "'4'", "Windows GCC worker count changed")
    require(field(lane, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard }}", "Windows GCC shard index")
    require(field(lane, "VTEST_SELF_SHARD_COUNT", 6) == "'4'", "Windows GCC shard count")
    require("VTEST_ONLY" not in lane, "Windows GCC must retain the full self-test selection")
    cache = r".\.github\workflows\setup_windows_tool_cache.ps1"
    optimized = "uses: ./.github/actions/setup-v"
    freetype = "v retry -- v setup-freetype"
    sqlite = r".\.github\workflows\windows-install-sqlite.bat"
    tests = "v -silent test-self vlib"
    command_step(lane, cache)
    command_step(lane, tests)
    for command in [freetype, sqlite]:
        script_step(lane, command)
    require(optimized in lane, "Windows GCC needs the optimized compiler")
    require("symlink:" not in lane, "Windows GCC must put the optimized compiler in PATH")
    require("makev.bat" not in lane, "Windows GCC shards should reuse the prepared compiler")
    order = [lane.index(command) for command in [cache, optimized, freetype, sqlite, tests]]
    require(order == sorted(order), "Windows GCC setup must complete before self tests")
    serial = job(workflow, "gcc-windows")
    script_step(serial, r".\makev.bat -gcc")
    require("steps.self_tests" not in serial, "Windows GCC still depends on the moved self-test step")
    check_windows_multiwindow(workflow, serial, "gcc-multiwindow")
    javascript = command_step(serial, "v -b js -o hi.js examples/hello_world.v && node hi.js")
    require(
        "steps.test_pure_v_math_module.outcome == 'success'" in field(javascript, "if", 8),
        "Windows GCC remaining checks must still run after pure math",
    )


def check_windows_msvc(workflow):
    lane = job(workflow, "msvc-windows-self-tests")
    require(axis(lane, "shard") == ["0", "1", "2", "3"], "Windows MSVC must schedule all four shards")
    require("exclude:" not in lane and "include:" not in lane, "unexpected Windows MSVC matrix overrides")
    require(field(lane, "fail-fast", 6) == "false", "Windows MSVC must run every shard")
    require(field(lane, "VFLAGS", 6) == "-cc msvc", "Windows MSVC compiler changed")
    require(field(lane, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard }}", "Windows MSVC shard index")
    require(field(lane, "VTEST_SELF_SHARD_COUNT", 6) == "'4'", "Windows MSVC shard count")
    require("VTEST_ONLY" not in lane, "Windows MSVC must retain the full self-test selection")
    serial = job(workflow, "msvc-windows")
    setup = ["checkout", "prepare_tool_cache", "install_openssl", "msvc_dev_cmd",
             "verify_msvc_tools"]
    require(re.findall(r"^      - \*(\w+)$", lane, re.M) == setup, "Windows MSVC shard setup order")
    require(re.findall(r"^      - &(\w+)$", serial, re.M) == setup, "Windows MSVC shared setup")
    tests = "v -silent test-self vlib"
    command_step(lane, tests)
    positions = [lane.index(part) for part in ("uses: ./.github/actions/setup-v",
                                               "run: *install_test_dependencies", tests)]
    require(positions == sorted(positions), "Windows MSVC test prerequisites")
    require("makev.bat" not in lane, "Windows MSVC shards should reuse the prepared compiler")
    require(tests not in serial and "steps.self_tests" not in serial, "Windows MSVC serial checks depend on moved tests")
    check_windows_multiwindow(workflow, serial, "msvc-multiwindow")


def check_sanitizer_matrix(lane, sharded, shard_count=4):
    matrix = lane.split("\n    name:", 1)[0]
    require(axis(matrix, "name") == sharded, "wrong sharded sanitizer suites")
    require(axis(matrix, "shard") == list(map(str, range(shard_count))), "sanitizers must schedule every shard")
    require("exclude:" not in matrix, "sanitizer matrix must retain all shards")
    entries = [entry.split("\n", 1) for entry in re.split(r"^          - name: ", matrix, flags=re.M)[1:]]
    require(sorted(name for name, _ in entries) == sorted(sharded), "sanitizer coverage changed")
    for name, row in entries:
        require("            shard:" not in row, f"{name} must not override individual shards")
        require(field(row, "shard_count", 12) == str(shard_count), f"{name} shard count")
        if name == "memory-clang":
            require(field(row, "cc", 12) == "clang", f"{name} compiler changed")
            require(field(row, "sanitizer", 12) == "memory", f"{name} sanitizer changed")
            require(field(row, "gc", 12) == "none", f"{name} GC mode changed")
            require(
                "-cc clang -gc none -d use_bundled_libgc -cflags -fno-omit-frame-pointer\n"
                "              -cflags -maes -cflags -mpclmul" in row,
                "MemorySanitizer library tests need instrumented Boehm and AES intrinsics",
            )
        elif name == "address-clang-without-gc":
            require(field(row, "cc", 12) == "clang", "ASan without GC compiler changed")
            require(field(row, "sanitizer", 12) == "address", "ASan without GC sanitizer changed")
            require(field(row, "gc", 12) == "none", "ASan without GC must disable GC")
            require(field(row, "vflags", 12) == "-cc clang -gc none -cflags -fno-omit-frame-pointer",
                    "ASan without GC flags changed")
            require(field(row, "lsan_options", 12) == "detect_leaks=0",
                    "ASan without GC must keep leak detection disabled")
        else:
            sanitizer, cc = name.split("-")
            require(field(row, "cc", 12) == cc, f"{name} compiler changed")
            require(field(row, "sanitizer", 12) == sanitizer, f"{name} sanitizer changed")
            require(field(row, "gc", 12) == "default", f"{name} GC mode changed")
            require(field(row, "vflags", 12) == f"-cc {cc} -cflags -fno-omit-frame-pointer", f"{name} flags changed")


def check_sanitizer_shards(workflow):
    lane = job(workflow, "sanitize-linux")
    check_sanitizer_matrix(lane, ["address-gcc", "address-clang"])
    undefined = job(workflow, "sanitize-undefined-linux")
    check_sanitizer_matrix(undefined, ["undefined-clang", "undefined-gcc"])
    memory = job(workflow, "sanitize-memory-linux")
    check_sanitizer_matrix(memory, ["memory-clang"], shard_count=5)
    require(field(memory, "runs-on", 4) == "ubuntu-24.04", "MSan needs its Clang 18 runner")
    require("\n    needs:" not in memory, "MSan library shards can start alongside the compiler builds")
    for suite in (undefined, memory):
        require(field(suite, "fail-fast", 6) == "false", "sanitizers must run every shard")
        require(field(suite, "timeout-minutes", 4) == field(lane, "timeout-minutes", 4), "sanitizer deadlines")
        for part, anchor in [("name", "sanitizer_job_name"), ("env", "sanitizer_env"), ("steps", "sanitizer_steps")]:
            require(f"\n    {part}: &{anchor}" in lane, f"missing sanitizer {part}")
            require(field(suite, part, 4) == f"*{anchor}", f"sanitizer suites must share the {part}")
    require(field(lane, "fail-fast", 6) == "false", "sanitizers must run every shard")
    require(field(lane, "VJOBS", 6) == "'3'", "sanitizer suites use three workers per runner")
    require(field(lane, "SANITIZER_GITHUB_JOB", 6) == "sanitize-${{ matrix.name }}", "sanitizer identity changed")
    require(field(lane, "VTEST_SELF_SHARD_INDEX", 6) == "${{ matrix.shard || 0 }}", "sanitizer shard index")
    require(field(lane, "VTEST_SELF_SHARD_COUNT", 6) == "${{ matrix.shard_count || 1 }}", "sanitizer shard count")
    msan_condition = "${{ matrix.name == 'memory-clang' }}"
    cache_miss = "${{ matrix.name == 'memory-clang' && steps.msan_libraries.outputs.cache-hit != 'true' }}"
    msan_tests = (f'GITHUB_JOB="$SANITIZER_GITHUB_JOB" bash {NATIVE_OBJECT_WRAPPER}'
                  f' ./v {MSAN_LIBRARY_TEST_ARGS}')
    test_step = command_step(lane, msan_tests)
    require(field(test_step, "if", 8) == msan_condition, "MSan library test routing")
    routed_command(lane, 'GITHUB_JOB="$SANITIZER_GITHUB_JOB" ./v doctor', "${{ matrix.sanitizer != 'memory' }}")
    require(field(lane, "V_CI_PREBUILT_BOOTSTRAP_SOURCES", 10)
            == "${{ matrix.sanitizer == 'memory' && '0' || '1' }}",
            "MSan library shards can use the prebuilt compiler with bundled TCC alone")
    require(field(lane, "reuse-bundled-tcc", 10) == "${{ matrix.sanitizer == 'memory' }}",
            "only the MemorySanitizer library shards request the shared TCC")
    require(field(lane, "V_CI_PREBUILT_CACHE_WARMUP", 10) == "${{ matrix.sanitizer == 'memory' && '0' || '1' }}",
            "skip the plain module warmup before compiling the MSan library tests")
    require(field(lane, "V_CI_REPORT_TCC", 10) == "${{ matrix.sanitizer == 'memory' && '0' || '1' }}",
            "the MSan library tests explicitly select Clang")
    require(field(lane, "symlink", 10) == "${{ matrix.sanitizer != 'memory' }}",
            "the MSan library shards use the checkout on PATH")
    versions = script_step(lane, "./v version")
    require(field(versions, "if", 8) == "${{ matrix.sanitizer == 'memory' }}"
            and 'echo "$GITHUB_WORKSPACE" >> "$GITHUB_PATH"' in versions
            and "clang --version" in versions and lane.index(versions) < lane.index(msan_tests),
            "add V to PATH and report the MemorySanitizer toolchain before testing")
    apt = script_step(lane, 'if [ "${SANITIZER_APT_LISTS_READY:-}" != true ]; then')
    require(field(apt, "SANITIZER_APT_LISTS_READY", 10) == "${{ steps.sanitizer_apt_cache.outcome == 'success' }}",
            "reuse package lists refreshed by the apt cache action")
    require(field(workflow, "SANITIZER_RUNTIME_PACKAGES", 2) == "postgresql valgrind"
            and "$SANITIZER_RUNTIME_PACKAGES" in apt,
            "keep the runtime tools for the broader sanitizer suites")
    refresh = "bash .github/workflows/refresh_apt_package_lists.sh"
    require(refresh in apt and field(apt, "if", 8) == "${{ matrix.sanitizer != 'memory' }}",
            "keep the existing mirror fallback for ASan and UBSan")
    steps = re.split(r"^      - ", lane, flags=re.M)[1:]
    msan_apt = next(step for step in steps if step.startswith("name: Plan MemorySanitizer dependencies\n"))
    require(field(msan_apt, "if", 8) == "${{ matrix.sanitizer == 'memory' }}"
            and field(msan_apt, "uses", 8) == "./.github/actions/cache-msan-apt",
            "only MemorySanitizer uses the Ubuntu 24.04 package cache")
    require(field(msan_apt, "plan-valgrind", 10) == "'true'"
            and lane.index(versions) < lane.index(msan_apt),
            "use the shared compiler to select Valgrind while refreshing the APT indexes")
    require("VTEST_ONLY" not in lane, "sanitizers must retain the full suite selection")
    require("${{ env.MSAN_CLANG_PACKAGES }} postgresql bison flex" in msan_apt,
            "keep the MSan runtime, PostgreSQL and native library build tools")
    require(lane.index("name: Install MemorySanitizer dependencies")
            < lane.index("name: Identify the MemorySanitizer library toolchain"),
            "fingerprint the installed packages after the package install")
    restore = next(step for step in steps if step.startswith("name: Restore instrumented MemorySanitizer libraries\n"))
    save = next(step for step in steps if step.startswith("name: Save instrumented MemorySanitizer libraries\n"))
    build_libraries = next(step for step in steps if step.startswith("name: Prepare instrumented MemorySanitizer libraries\n"))
    select = script_step(lane, 'libpq="$RUNNER_TEMP/v-msan-libpq/lib"')
    warm = script_step(lane, 'VFLAGS= ./v -b fastc -nocache -o "$probe/main.c" "$probe/main.v"')
    library_paths = ":".join("${{ runner.temp }}/v-msan-" + name + "/lib/pkgconfig"
                             for name in ("freetype", "sqlite", "libpq"))
    pkg_config_path = '$MSAN_LIBRARY_PKG_CONFIG_PATH${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}'
    require(field(warm, "if", 8) == msan_condition and field(warm, "background", 8) == "true"
            and field(warm, "continue-on-error", 8) == "true" and field(warm, "timeout-minutes", 8) == "2"
            and lane.index(versions) < lane.index(warm) < lane.index(msan_apt),
            "warm the optional compiler while MemorySanitizer prepares dependencies")
    require(field(warm, "MSAN_LIBRARY_PKG_CONFIG_PATH", 10) == "&msan_library_pkgconfig " + library_paths
            and field(select, "MSAN_LIBRARY_PKG_CONFIG_PATH", 10) == "*msan_library_pkgconfig"
            and f'export PKG_CONFIG_PATH="{pkg_config_path}"' in warm
            and f'echo "PKG_CONFIG_PATH={pkg_config_path}"' in select,
            "the warmup and tests use the same pkg-config path in the compiler cache key")
    require(field(restore, "if", 8) == field(select, "if", 8) == msan_condition, "MSan library selection")
    require(field(restore, "env", 8) == "*msan_cache_download_env"
            and field(restore, "timeout-minutes", 8) == "1"
            and field(restore, "continue-on-error", 8) == "true",
            "fall back to building instrumented libraries when the restore step times out")
    prefix = "msan-libs-v2-${{ runner.arch }}-${{ steps.msan_toolchain.outputs.library-fingerprint }}-"
    require(field(restore, "restore-keys", 10) == prefix,
            "only restore partial library caches for the same architecture and toolchain")
    cache_key = field(restore, "key", 10)
    require(cache_key == f"&msan_library_key {prefix}" + "${{ hashFiles('.github/workflows/build_msan_*.sh') }}",
            "include library build recipes in the full cache key")
    identify = next(step for step in steps if step.startswith("name: Identify the MemorySanitizer library toolchain\n"))
    require("sha256sum .github/workflows/build_msan_libraries.mk .github/workflows/prepare_msan_libraries.sh" in identify
            and lane.index(identify) < lane.index(restore), "fingerprint the common build and cache helpers")
    check_msan_library_fingerprints(identify)
    plan = script_step(lane, "bash .github/workflows/prepare_msan_libraries.sh --plan")
    require(field(plan, "if", 8) == msan_condition and field(plan, "id", 8) == "msan_library_plan"
            and field(plan, "LIBRARY_CACHE_MATCHED_KEY", 10) == "${{ steps.msan_libraries.outputs.cache-matched-key }}",
            "validate library artifacts from a completed cache restore before picking source archives")
    check_msan_library_reuse(plan)
    libpq_sources = next(step for step in steps
                        if step.startswith("name: Restore MemorySanitizer libpq source archive\n"))
    sources = next(step for step in steps if step.startswith("name: Restore MemorySanitizer library source archives\n"))
    require("          steps.msan_library_plan.outputs.libpq == 'true' &&\n"
            "          steps.msan_library_plan.outputs.sqlite != 'true' &&\n"
            "          steps.msan_library_plan.outputs.freetype != 'true'\n" in libpq_sources
            and field(libpq_sources, "id", 8) == "msan_libpq_sources"
            and field(libpq_sources, "uses", 8) == "actions/cache/restore@v6"
            and field(libpq_sources, "env", 8) == "*msan_cache_download_env"
            and field(libpq_sources, "timeout-minutes", 8) == "1"
            and field(libpq_sources, "continue-on-error", 8) == "true"
            and field(libpq_sources, "path", 10)
            == "&msan_libpq_source_archive_path ${{ runner.temp }}/msan-source-archives/libpq"
            and field(libpq_sources, "key", 10) == "msan-libpq-source-archive-v1-${{ steps.msan_toolchain.outputs.libpq-source-pin }}"
            and "restore-keys:" not in libpq_sources
            and lane.index(plan) < lane.index(libpq_sources) < lane.index(sources),
            "prefer the exact libpq archive for a libpq-only rebuild")
    require("        if: >-\n"
            "          steps.msan_library_plan.outputs.libpq == 'true' &&\n"
            "          steps.msan_libpq_sources.outputs.cache-hit != 'true' &&\n"
            "          (steps.msan_libpq_sources.outcome == 'skipped' || steps.msan_libpq_sources.outcome == 'success')\n"
            in sources
            and field(sources, "uses", 8) == "actions/cache/restore@v6" and field(sources, "id", 8) == "msan_sources",
            "use the grouped source cache for multiple libraries or a successful libpq cache lookup that missed")
    require("s/^checksum=//p" in identify
            and field(sources, "key", 10) == "msan-source-archives-v1-${{ steps.msan_toolchain.outputs.source-pins }}"
            and field(sources, "restore-keys", 10) == "msan-source-archives-v1-",
            "source archives can be shared across instrumented library toolchains")
    require(field(sources, "path", 10) == "&msan_source_archive_path ${{ runner.temp }}/msan-source-archives",
            "preserve the grouped source cache path")
    require(field(sources, "env", 8) == "*msan_cache_download_env"
            and field(sources, "timeout-minutes", 8) == "1"
            and field(sources, "continue-on-error", 8) == "true",
            "fall back to downloading source archives if the grouped cache restore times out")
    grouped_sources = next(step for step in steps
                           if step.startswith("name: Check SQLite and FreeType archives restored with libpq\n"))
    require(field(grouped_sources, "id", 8) == "msan_grouped_sources"
            and "          steps.msan_library_plan.outputs.libpq == 'true' &&\n"
            "          (steps.msan_library_plan.outputs.sqlite == 'true' || steps.msan_library_plan.outputs.freetype == 'true')\n"
            in grouped_sources
            and lane.index(sources) < lane.index(grouped_sources),
            "check grouped archives when libpq and another library need rebuilding")
    check_msan_grouped_source_archives(grouped_sources)
    wait_sources = next(step for step in steps
                        if step.startswith("name: Wait for the SQLite and FreeType source archive restores\n"))
    require(field(wait_sources, "wait", 8) == "[msan_sqlite_sources, msan_freetype_sources]"
            and lane.index(wait_sources) < lane.index(build_libraries),
            "wait for the individual source restores before preparing the libraries")
    for name, label in (("sqlite", "SQLite"), ("freetype", "FreeType")):
        step = next(step for step in steps
                    if step.startswith(f"name: Restore MemorySanitizer {label} source archive\n"))
        needs_cache = (f"${{{{ steps.msan_library_plan.outputs.{name} == 'true' && "
                       f"steps.msan_grouped_sources.outputs.{name} != 'true' }}}}")
        pin = "${{ steps.msan_toolchain.outputs." + f"{name}-source-pin" + " }}"
        require(field(step, "if", 8) == needs_cache
                and field(step, "id", 8) == f"msan_{name}_sources"
                and field(step, "background", 8) == "true"
                and field(step, "uses", 8) == "actions/cache/restore@v6"
                and field(step, "env", 8) == "*msan_cache_download_env"
                and field(step, "timeout-minutes", 8) == "1"
                and field(step, "continue-on-error", 8) == "true"
                and field(step, "path", 10)
                == f"&msan_{name}_source_archive_path " + "${{ runner.temp }}/msan-source-archives/" + name
                and field(step, "key", 10) == f"msan-{name}-source-archive-v1-{pin}"
                and "restore-keys:" not in step
                and lane.index(grouped_sources) < lane.index(step) < lane.index(wait_sources),
                f"restore the pinned {label} archive when it is missing from the grouped cache")
    sources_available = " || ".join(
        f"steps.{step_id}.conclusion == 'success'"
        for step_id in ("msan_sources", "msan_libpq_sources", "msan_sqlite_sources", "msan_freetype_sources")
    )
    require(field(build_libraries, "MSAN_SOURCE_CACHE", 10)
            == "${{ (" + sources_available + ") && format('{0}/msan-source-archives', runner.temp) || '' }}",
            "enable the source cache when any applicable source cache step succeeds")
    for label, restore_id, path in (
        ("library source archives", "msan_sources", "*msan_source_archive_path"),
        ("libpq source archive", "msan_libpq_sources", "*msan_libpq_source_archive_path"),
        ("SQLite source archive", "msan_sqlite_sources", "*msan_sqlite_source_archive_path"),
        ("FreeType source archive", "msan_freetype_sources", "*msan_freetype_source_archive_path"),
    ):
        source_save = next(step for step in steps
                           if step.startswith(f"name: Save MemorySanitizer {label}\n"))
        primary_key = f"steps.{restore_id}.outputs.cache-primary-key"
        if restore_id == "msan_sources":
            require("          matrix.shard == 0 &&\n"
                    f"          {primary_key} != '' &&\n"
                    f"          steps.{restore_id}.outputs.cache-hit != 'true' &&\n"
                    "          steps.msan_libpq_sources.outputs.cache-primary-key == ''\n" in source_save,
                    "only shard zero can save the grouped archives, except after a libpq-only cache miss")
        else:
            require(field(source_save, "if", 8)
                    == f"matrix.shard == 0 && {primary_key} != '' && steps.{restore_id}.outputs.cache-hit != 'true'",
                    f"only shard zero can save {label} when its exact cache is missing")
        require(field(source_save, "path", 10) == path
                and field(source_save, "key", 10) == "${{ " + primary_key + " }}"
                and field(source_save, "uses", 8) == "actions/cache/save@v6"
                and field(source_save, "background", 8) == "true"
                and field(source_save, "timeout-minutes", 8) == "2"
                and field(source_save, "continue-on-error", 8) == "true"
                and lane.index(build_libraries) < lane.index(source_save) < lane.index(select),
                f"save {label} after building and during testing when the exact cache is missing")
    require(field(save, "if", 8) == cache_miss and field(save, "key", 10) == "*msan_library_key"
            and field(save, "path", 10) == "*msan_library_paths"
            and field(save, "uses", 8) == "./.github/actions/save-msan-library-cache"
            and field(save, "background", 8) == "true" and field(save, "timeout-minutes", 8) == "2"
            and field(save, "continue-on-error", 8) == "true"
            and lane.index(build_libraries) < lane.index(save) < lane.index(msan_tests),
            "save the newly built MSan libraries without holding up tests")
    publisher = (ROOT / ".github/actions/save-msan-library-cache/action.yml").read_text()
    lookup, publish = re.split(r"^    - ", publisher, flags=re.M)[1:]
    require(field(lookup, "uses", 6) == "actions/cache/restore@v6"
            and field(lookup, "id", 6) == "published"
            and field(lookup, "continue-on-error", 6) == "true"
            and field(lookup, "lookup-only", 8) == "true"
            and "restore-keys:" not in lookup
            and field(publish, "uses", 6) == "actions/cache/save@v6"
            and field(publish, "if", 6) == "steps.published.outputs.cache-hit != 'true'",
            "skip saving only when the same library cache has already been published")
    for step in (lookup, publish):
        require(field(step, "path", 8) == "${{ inputs.path }}"
                and field(step, "key", 8) == "${{ inputs.key }}",
                "look up and publish the same key and paths, which identify the cache version")
    need_build = " || ".join(
        f"steps.msan_library_plan.outputs.{name} == 'true'" for name in ("libpq", "sqlite", "freetype")
    )
    require(field(build_libraries, "if", 8) == "${{ " + need_build + " }}"
            and field(build_libraries, "CC", 10) == "clang", "build only when the library plan needs a rebuild")
    makefile = ".github/workflows/build_msan_libraries.mk"
    require(field(build_libraries, "run", 8) == "bash .github/workflows/prepare_msan_libraries.sh",
            "prepare only the instrumented libraries that need rebuilding")
    require(lane.index(restore) < lane.index(plan) < lane.index(sources) < lane.index(build_libraries) < lane.index(select)
            < lane.index(save) < lane.index(msan_tests), "restore or build the verified libraries before testing")
    native_restore = next(step for step in steps if step.startswith("name: Restore native C objects for MemorySanitizer tests\n"))
    native_wait = next(step for step in steps if step.startswith("name: Wait for the MemorySanitizer native object restore\n"))
    native_save = next(step for step in steps if step.startswith("name: Save new native C objects from MemorySanitizer tests\n"))
    native_prefix = "msan-native-objects-v1-${{ runner.arch }}-${{ steps.msan_toolchain.outputs.fingerprint }}-shard-"
    native_key = native_prefix + "${{ matrix.shard }}-"
    native_cache = "${{ runner.temp }}/msan-test-cache"
    require(field(test_step, "V3CACHE", 10) == native_cache and field(test_step, "id", 8) == "msan_library_tests"
            and field(test_step, "NATIVE_OBJECT_CACHE_MATCHED_KEY", 10)
            == "${{ steps.msan_native_objects.outputs.cache-matched-key }}",
            "pass the completed MSan test restore key to the private native cache launcher")
    require(field(native_restore, "path", 10) == f"&msan_native_object_path {native_cache}/v3_thirdparty_objs/*_o_*.o"
            and field(native_save, "path", 10) == "*msan_native_object_path",
            "cache content-addressed C objects only")
    require(field(native_restore, "id", 8) == "msan_native_objects"
            and field(native_restore, "env", 8) == "&msan_cache_download_env"
            and field(native_restore, "SEGMENT_DOWNLOAD_TIMEOUT_MINS", 10) == "'1'"
            and field(native_restore, "timeout-minutes", 8) == "1"
            and field(native_restore, "continue-on-error", 8) == "true"
            and field(native_restore, "key", 10) == f"&msan_native_object_key {native_key}" + "${{ github.sha }}"
            and field(native_restore, "restore-keys", 10) == "|"
            and re.findall(r"^ {12}(msan-native-objects-v1-.+)$", native_restore, re.M)
            == [native_key, native_prefix]
            and field(native_save, "key", 10) == "*msan_native_object_key",
            "prefer the same MSan shard and fall back to another shard with the same toolchain")
    require(field(native_restore, "if", 8) == msan_condition
            and field(native_restore, "background", 8) == "true"
            and field(native_wait, "wait", 8) == field(native_restore, "id", 8)
            and lane.index(identify) < lane.index(native_restore) < lane.index(restore)
            and lane.index(save) < lane.index(native_wait) < lane.index(test_step),
            "restore native objects alongside library preparation and wait before testing")
    require(field(native_save, "if", 8)
            == "${{ matrix.name == 'memory-clang' && steps.msan_native_objects.outputs.cache-hit != 'true' && steps.msan_library_tests.outputs.native-objects-changed == 'true' }}"
            and field(native_save, "timeout-minutes", 8) == "2"
            and field(native_save, "continue-on-error", 8) == "true"
            and field(native_save, "uses", 8) == "actions/cache/save@v6"
            and lane.index(test_step) < lane.index(native_save),
            "give the optional native object upload two minutes after the MSan library tests")
    schedule = (ROOT / makefile).read_text()
    require("all: sqlite libpq freetype\n" in schedule, "start the independent libraries together")
    for library in ("sqlite", "libpq", "freetype"):
        script = f".github/workflows/build_msan_{library}.sh"
        require(f'\n{library}:\n\t+bash {script} "$$RUNNER_TEMP/v-msan-{library}"\n' in schedule,
                f"build {library} at its cached prefix with jobserver access")
        require('MAKEFLAGS="${MAKEFLAGS:--j2}" make ' in (ROOT / script).read_text(),
                f"{library} must inherit the shared worker limit")
    libpq = (ROOT / ".github/workflows/build_msan_libpq.sh").read_text()
    require(0 <= libpq.find("export NO_GENERATED_HEADERS=1")
            < libpq.index("make -C src/include/catalog generated-headers")
            < libpq.index("make -C src/backend/utils errcodes.h")
            < libpq.index("make -C src/port pg_config_paths.h")
            < libpq.index("src/port/Makefile src/common/Makefile src/interfaces/libpq/Makefile")
            < libpq.index("make -C src/interfaces/libpq -f Makefile -f -"),
            "generate the headers before removing the incremental prerequisites and compiling libpq")
    require("SHLIB_PREREQS='client-port client-common'" in libpq
            and "client-port:\n\t$(MAKE) -C $(top_builddir)/src/port libpgport_shlib.a\n" in libpq
            and "client-common:\n\t$(MAKE) -C $(top_builddir)/src/common libpgcommon_shlib.a\n" in libpq
            and "-o all-static-lib -o install-lib-static install" in libpq,
            "build only the archives needed by the shared client library under the shared worker limit")
    require('COPT="$msan_copt"' in libpq and "msan_copt='-fno-inline-functions -fsanitize=memory'" in libpq,
            "limit inlining in instrumented libpq and keep per-target compiler flags")
    tests = "./v2 -cflags -fsanitize=undefined -silent test-self vlib"
    step = script_step(lane, tests)
    install = 'bash .github/workflows/install_shared_v.sh "$RUNNER_TEMP/instrumented-compiler" v2\n'
    require(0 <= step.find(install) < step.index(tests), "UBSan tests need their instrumented compiler")
    require(field(step, "if", 8) == "${{ matrix.sanitizer == 'undefined' }}", "UBSan self-test routing")
    routed_command(lane, 'GITHUB_JOB="$SANITIZER_GITHUB_JOB" ./v2 -silent build-examples',
                   "${{ matrix.sanitizer == 'undefined' && matrix.shard == 0 }}")
    routed_command(
        lane, 'GITHUB_JOB="$SANITIZER_GITHUB_JOB" ./v -silent build-examples',
        "${{ matrix.sanitizer == 'address' && matrix.shard == 0 }}",
    )
    setup_action = "uses: ./.github/actions/setup-v"
    setup = next(step for step in lane.split("\n      - ") if step.startswith(setup_action + "\n"))
    require("\n        if:" not in setup, "all Linux sanitizer jobs need shared compiler setup")
    require("use-prebuilt:" not in setup, "sanitizer jobs should use the default artifact reuse")
    require("bootstrap-fallback:" not in setup, "sanitizer jobs use the compiler of the first job")
    # The tests run the compiler of the first job and the shared instrumented compilers.
    require(" cmd/v" not in lane and "-cstrict" not in lane, "sanitizer test jobs must not build V")
    require(field(lane, "needs", 4) == "build-sanitizer-compilers", "sanitizer tests need their compilers")
    require("!cancelled()" in field(lane, "if", 4),
            "a failed instrumented compiler must not skip the other sanitizer suites")


def check_sanitizer_compilers(workflow):
    producer = job(workflow, "build-sanitizer-compilers")
    consumers = job(workflow, "sanitize-undefined-linux")
    lane = job(workflow, "sanitize-linux")
    require("\n    needs:" not in producer, "the instrumented compilers must not wait for tests")
    require(field(consumers, "needs", 4) == "build-sanitizer-compilers", "UBSan tests need their compilers")
    require("!cancelled()" in field(consumers, "if", 4),
            "a failed instrumented compiler must not skip the other UBSan shards")
    for part in (producer, consumers):
        require(field(part, "runs-on", 4) == "ubuntu-22.04", "instrumented compilers and tests need the same runner")
    rows = dict(entry.split("\n", 1) for entry in re.split(r"^          - name: ", producer, flags=re.M)[1:])
    require(list(rows) == ["undefined-clang", "undefined-gcc", "address-gcc", "address-clang"],
            "wrong instrumented compilers")
    sanitizers = {"undefined-clang": "undefined", "undefined-gcc": "undefined",
                  "address-gcc": "address,pointer-compare,pointer-subtract", "address-clang": "address"}
    for name, row in rows.items():
        require(field(row, "cc", 12) == name.split("-")[1], f"{name} compiler changed")
        require(field(row, "sanitizer", 12) == sanitizers[name], f"{name} sanitizer changed")
        require("-O2" in field(row, "optimize", 12), f"{name} compiler must stay optimized")
    require(field(producer, "VFLAGS", 6) == "-cc ${{ matrix.cc }} -cflags -fno-omit-frame-pointer", "compiler flags changed")
    # Without -flto: it optimized the single C file twice, and a build took 8 to 18 minutes.
    build = ("GITHUB_JOB=sanitize-${{ matrix.name }} ./v -prod -no-prod-options -compile-backend fastc"
             " ${{ matrix.optimize }} -cflags -fsanitize=${{ matrix.sanitizer }} -o v2 cmd/v")
    command_step(producer, build)
    require(producer.index(build) < producer.index("sha256sum v > v.sha256") < producer.index("upload-artifact"),
            "publish the instrumented compilers with their checksums")
    artifact = "          name: v-${{ matrix.name }}-linux-x64-${{ github.sha }}\n"
    require(producer.count(artifact) == 1 and lane.count(artifact) == 1, "instrumented compiler of this commit")
    steps = re.split(r"^      - ", lane, flags=re.MULTILINE)[1:]
    for sanitizer, condition, output in [
        ("undefined", "${{ matrix.sanitizer == 'undefined' }}", "v2"),
        ("address", "${{ matrix.name == 'address-clang' || matrix.name == 'address-gcc' }}", "v"),
    ]:
        index = next(i for i, step in enumerate(steps)
                     if step.startswith(f"name: Download V compiled with -fsanitize={sanitizer}\n"))
        require(field(steps[index], "if", 8) == condition, f"{sanitizer} compiler routing")
        require("continue-on-error:" not in steps[index], f"{sanitizer} shards do not build their own compiler")
        install = f'install_shared_v.sh "$RUNNER_TEMP/instrumented-compiler" {output}\n'
        require(install in steps[index + 1], f"{sanitizer} shards must install the shared compiler right before its use")
    require(lane.index("./v -cflags -fsanitize=address -silent test-self vlib")
            < lane.index("name: Download V compiled with -fsanitize=address"),
            "the self tests of address-gcc leave its compiler time to be built")


def check_asan_without_gc(workflow):
    lane = job(workflow, "sanitize-address-clang-without-gc")
    check_sanitizer_matrix(lane, ["address-clang-without-gc"])
    require("\n    needs:" not in lane, "ASan without GC does not use an instrumented compiler")
    require(field(lane, "runs-on", 4) == "ubuntu-22.04", "ASan without GC runner changed")
    require(field(lane, "fail-fast", 6) == "false", "ASan without GC must run all shards")
    require(field(lane, "env", 4) == "*sanitizer_env" and field(lane, "name", 4) == "*sanitizer_job_name",
            "ASan without GC must keep its sanitizer identity and per-runner limits")
    require("VTEST_ONLY" not in lane, "ASan without GC must retain the complete test corpus")
    refresh = script_step(lane, "bash .github/workflows/refresh_apt_package_lists.sh")
    require(field(refresh, "background", 8) == "true", "refresh APT lists during compiler setup")
    require("bash .github/workflows/disable_azure_mirror.sh" in refresh, "configure the APT mirrors")
    setup = next(step for step in lane.split("\n      - ") if step.startswith("uses: ./.github/actions/setup-v\n"))
    require("use-prebuilt:" not in setup and "bootstrap-fallback:" not in setup,
            "ASan without GC uses the shared compiler")
    for option in ("V_CI_PREBUILT_BOOTSTRAP_SOURCES", "V_CI_PREBUILT_CACHE_WARMUP", "V_CI_REPORT_TCC"):
        require(field(setup, option, 10) == "'0'", f"skip unused compiler setup for {option}")
    require(field(setup, "reuse-bundled-tcc", 10) == "'true'", "reuse the shared TCC with its probe")
    require(field(setup, "symlink", 10) == "'false'", "ASan without GC uses a job-local PATH")
    tests = 'GITHUB_JOB="$SANITIZER_GITHUB_JOB" ./v -cflags -fsanitize=address -silent test-self vlib'
    command_step(lane, tests)
    wait = f'wait: {field(refresh, "id", 8)}'
    install = "bash .github/workflows/retry.sh sudo apt-get install"
    require(lane.count(install) == 1 and "cache-apt-packages-action" not in lane,
            "install the ASan dependencies once")
    require('echo "$GITHUB_WORKSPACE" >> "$GITHUB_PATH"' in lane and "clang --version" in lane
            and "./v doctor" not in lane, "use the checkout on PATH and report the selected toolchain")
    require(lane.index(refresh) < lane.index(setup) < lane.index(wait) < lane.index(install) < lane.index(tests),
            "wait for the APT refresh and install dependencies before running ASan")


def check_instrumented_compiler_install():
    script = ROOT / ".github/workflows/install_shared_v.sh"
    with tempfile.TemporaryDirectory(prefix="v instrumented ") as temp:
        folder, output = Path(temp) / "shared", Path(temp) / "v2"
        folder.mkdir()
        output.write_text("own compiler")

        def install():
            run = subprocess.run(["bash", str(script), str(folder), str(output)], capture_output=True)
            return run.returncode == 0

        require(not install() and output.read_text() == "own compiler", "installed a missing compiler")
        (folder / "v").write_text("shared compiler")
        require(not install() and output.read_text() == "own compiler", "installed a compiler without a checksum")
        (folder / "v.sha256").write_text(f"{hashlib.sha256(b'another').hexdigest()}  v\n")
        require(not install() and output.read_text() == "own compiler", "installed an unverified compiler")
        (folder / "v.sha256").write_text(f"{hashlib.sha256(b'shared compiler').hexdigest()}  v\n")
        require(install() and output.read_text() == "shared compiler", "the shared compiler was not installed")
        require(os.access(output, os.X_OK), "the shared compiler must be executable")


def check_msan_bundle_download():
    action = (ROOT / ".github/actions/setup-v/action.yml").read_text()
    steps = re.split(r"^    - ", action, flags=re.M)[1:]
    download = next(step for step in steps if step.startswith("name: Download the compiler and bundled TCC\n"))
    select = next(step for step in steps if step.startswith("name: Select the combined download\n"))
    fallback = next(step for step in steps if step.startswith("name: Download the bootstrapped compiler\n"))
    require("inputs.reuse-bundled-tcc == 'true'" in download
            and "steps.compiler.outputs.platform == 'linux-x64'" in download
            and "github.workflow == 'CI master portability'" in download
            and "steps.compiler.outputs.sha == github.sha" in download,
            "only opt-in jobs can download the same-run Linux pair")
    require(field(download, "pattern", 8) == "vprod-{linux-x64,tcc-linux-x64}-${{ steps.compiler.outputs.sha }}"
            and field(download, "merge-multiple", 8) == "true"
            and field(download, "continue-on-error", 6) == "true"
            and field(download, "path", 8) == "${{ steps.compiler.outputs.directory }}-bundle"
            and field(fallback, "path", 8) == "${{ steps.compiler.outputs.directory }}"
            and "steps.bundle.outputs.directory == ''" in fallback
            and field(select, "if", 6) == "steps.bundle_download.outcome == 'success'",
            "fall back to the named download without using partially downloaded bundle files")
    require(field(action, "ARTIFACT_DIRECTORY", 8)
            == "${{ steps.bundle.outputs.directory || steps.compiler.outputs.directory }}"
            and 'export V_CI_PREBUILT_TCC="$BUNDLED_TCC"' in action,
            "use the selected bundle through the existing compiler and TCC verification")

    script = textwrap.dedent(select.split("      run: |\n", 1)[1])
    with tempfile.TemporaryDirectory(prefix="msan bundle ") as directory:
        root = Path(directory)
        output = root / "outputs"
        compiler = root / "fixture-linux-x64"
        checksum = root / "fixture-linux-x64.sha256"
        tcc = root / "tcc.tar"
        env = dict(os.environ, BUNDLE_DIRECTORY=directory, COMPILER_SHA="fixture", GITHUB_OUTPUT=str(output))
        for files, expected in (([tcc], ""), ([compiler, tcc], ""),
                                ([compiler, checksum], f"directory={directory}\n"),
                                ([compiler, checksum, tcc], f"directory={directory}\n")):
            for path in (output, compiler, checksum, tcc):
                path.unlink(missing_ok=True)
            for path in files:
                path.touch()
            subprocess.run(["bash", "-e", "-c", script], env=env, check=True, capture_output=True)
            selection = output.read_text() if output.is_file() else ""
            require(selection == expected, "the shared compiler needs both files and the TCC bundle is optional")


def check_msan_apt_refresh(workflow):
    helper = ".github/actions/cache-msan-apt/refresh_lists.sh"
    start = f"bash {helper} --start"
    for name, setup in (("sanitize-linux", "uses: ./.github/actions/setup-v"),
                        ("test-memory-compiler", "wait: msan_compiler_download")):
        lane = job(workflow, name)
        step = command_step(lane, start)
        require(field(step, "id", 8) == "msan_apt_refresh"
                and field(step, "continue-on-error", 8) == "true"
                and lane.index("uses: actions/checkout@v7") < lane.index(start) < lane.index(setup)
                and "refresh-directory: ${{ steps.msan_apt_refresh.outputs.directory }}" in lane,
                f"{name} must refresh APT alongside compiler setup")
    routed_command(job(workflow, "sanitize-linux"), start, "${{ matrix.sanitizer == 'memory' }}")
    if shutil.which("flock") is None:
        return

    with tempfile.TemporaryDirectory(prefix="msan apt refresh ") as directory:
        root = Path(directory)
        workflows = root / ".github/workflows"
        workflows.mkdir(parents=True)
        (workflows / "disable_azure_mirror.sh").write_text('test "$*" = --skip-microsoft-prod\n')
        (workflows / "refresh_apt_package_lists.sh").write_text('''set -eu
test "$*" = "--try-regional -o Acquire::Languages=none"
echo requested >> "$RUNNER_TEMP/count"
status=${SETUP_REFRESH_STATUS:-0}
if [ "${WAIT_FOR_RELEASE:-0}" = 1 ]; then
  read -r status < "$RUNNER_TEMP/release"
fi
echo "APT refresh fixture"
exit "$status"
''')
        output = root / "outputs"
        release = root / "release"
        os.mkfifo(release)
        env = dict(os.environ, RUNNER_TEMP=directory, GITHUB_OUTPUT=str(output))
        command = ["bash", str(ROOT / helper)]
        for early_status, setup_status in ((0, 31), (27, 0), (27, 31)):
            output.write_text("")
            subprocess.run([*command, "--start"], cwd=root, env=dict(env, WAIT_FOR_RELEASE="1"),
                           check=True, capture_output=True, timeout=5)
            state = Path(output.read_text().strip().split("=", 1)[1])
            setup_env = dict(env, SETUP_REFRESH_STATUS=str(setup_status))
            with subprocess.Popen([*command, str(state)], cwd=root, env=setup_env, text=True,
                                  stdout=subprocess.PIPE, stderr=subprocess.PIPE) as collector:
                blocked = False
                try:
                    collector.communicate(timeout=0.1)
                except subprocess.TimeoutExpired:
                    blocked = True
                finally:
                    subprocess.run(["bash", "-c", 'printf "%s\\n" "$1" > "$2"', "_", str(early_status),
                                    str(release)], check=True, timeout=5)
                stdout, stderr = collector.communicate(timeout=5)
                expected = setup_status if early_status else 0
                require(blocked and collector.returncode == expected,
                        f"expected package setup status {expected}, got {collector.returncode}: {stdout}{stderr}")
                require(stdout.count("APT refresh fixture") == (2 if early_status else 1),
                        "wait for the early refresh and retry only a failed result")
        require((root / "count").read_text().splitlines() == ["requested"] * 5,
                "retry each failed early refresh once and reuse the successful one")
        (state / "status").unlink()
        fallback = subprocess.check_output([*command, str(state)], cwd=root, env=env, text=True, timeout=5)
        require("Refreshing during package setup" in fallback
                and (root / "count").read_text().splitlines() == ["requested"] * 6,
                "rerun an interrupted early refresh before resolving packages")


def check_msan_apt_cache(workflow):
    action_dir = ROOT / ".github/actions/cache-msan-apt"
    action = (action_dir / "action.yml").read_text()
    require("uses: actions/cache/" not in action, "keep APT cache operations at workflow level")
    library = job(workflow, "sanitize-linux")
    compiler = job(workflow, "test-memory-compiler")
    planner = "uses: ./.github/actions/cache-msan-apt"
    steps = re.split(r"^      - ", library, flags=re.M)[1:]
    restore, install, save = (next(step for step in steps if step.startswith(f"&{phase}_msan_apt\n"))
                              for phase in ("restore", "install", "save"))
    cache_path = "${{ runner.temp }}/msan-apt/archives/*.deb"
    cache_key = "${{ steps.msan_apt.outputs.key }}"
    require(field(restore, "id", 8) == "msan_apt_restore"
            and field(restore, "if", 8) == "steps.msan_apt.outputs.key != ''"
            and field(restore, "timeout-minutes", 8) == "1"
            and field(restore, "continue-on-error", 8) == "true"
            and field(restore, "uses", 8) == "actions/cache/restore@v6"
            and field(restore, "SEGMENT_DOWNLOAD_TIMEOUT_MINS", 10) == "'1'"
            and field(restore, "path", 10) == cache_path
            and field(restore, "key", 10) == cache_key,
            "limit the optional APT cache restore to one minute")
    require(field(install, "if", 8) == "steps.msan_apt.outcome == 'success'"
            and field(install, "run", 8) == "bash .github/actions/cache-msan-apt/install.sh"
            and field(install, "PACKAGES", 10) == "${{ steps.msan_apt.outputs.packages }}"
            and field(install, "CACHE_KEY", 10) == cache_key
            and field(install, "NEEDRESTART_SUSPEND", 10) == "${{ steps.msan_apt.outputs.needrestart-suspend }}",
            "verify and install the planned packages even if the cache restore fails")
    require(field(library, "SAVE_MSAN_APT_CACHE", 6) == "'true'"
            and field(compiler, "SAVE_MSAN_APT_CACHE", 6)
            == "${{ (matrix.shard == 0 || matrix.shard == 'examples') && 'true' || 'false' }}"
            and field(save, "if", 8) == ("steps.msan_apt.outputs.key != '' && "
                                        "steps.msan_apt_restore.outputs.cache-hit != 'true' && "
                                        "env.SAVE_MSAN_APT_CACHE == 'true'")
            and field(save, "background", 8) == "true" and field(save, "timeout-minutes", 8) == "2"
            and field(save, "continue-on-error", 8) == "true"
            and field(save, "uses", 8) == "actions/cache/save@v6"
            and field(save, "path", 10) == cache_path and field(save, "key", 10) == cache_key,
            "allow each library shard and one job per compiler or example profile to save its cache")
    compiler_steps = re.split(r"^      - ", compiler, flags=re.M)[1:]
    compiler_plan = next(step for step in compiler_steps
                         if step.startswith("name: Plan MemorySanitizer dependencies\n"))
    warm_start = 'export PATH="$GITHUB_WORKSPACE:$PATH"'
    setup = script_step(compiler, warm_start)
    require(f"        id: msan_apt\n        {planner}\n" in library
            and field(compiler_plan, "id", 8) == "msan_apt" and planner in compiler_plan
            and field(compiler_plan, "background", 8) == "true"
            and library.index(planner) < library.index(restore) < library.index(install) < library.index(save)
            < library.index("name: Identify the MemorySanitizer library toolchain")
            and compiler.index(compiler_plan) < compiler.index("wait: msan_compiler_download\n")
            < compiler.index(setup)
            < compiler.index("wait: msan_apt\n") < compiler.index("      - *restore_msan_apt\n")
            < compiler.index("wait: msan_compiler_setup\n")
            < compiler.index("      - *install_msan_apt\n") < compiler.index("      - *save_msan_apt\n")
            < compiler.index("name: Test vlib/v/tests/ (V compiled with -fsanitize=memory)"),
            "plan packages during the download and restore them while installing the compiler")
    require(field(setup, "id", 8) == "msan_compiler_setup" and field(setup, "background", 8) == "true"
            and field(setup, "shell", 8) == "bash" and "continue-on-error:" not in setup
            and field(setup, "WARM_TEST_TOOL", 10)
            == "${{ matrix.shard == 'examples' && 'build-examples' || 'test-self' }}",
            "require compiler installation and start each shard's tool as soon as V is available")
    restore_order = ("restore-keys: |\n"
                     "            ${{ steps.msan_apt.outputs.legacy-key }}\n"
                     "            ${{ steps.msan_apt.outputs.profile-prefix }}\n"
                     "            ${{ steps.msan_apt.outputs.prefix }}\n")
    require('prefix="msan-apt-v1-ubuntu-24.04-$RUNNER_ARCH-"' in action
            and restore_order in restore,
            "restore an exact legacy cache or prefer the requested packages before other profiles")
    require("    default: 'false'" in action
            and "PLAN_VALGRIND: ${{ inputs.plan-valgrind }}" in action
            and "value: ${{ format('{0} {1}', inputs.packages, steps.plan.outputs.valgrind-package) }}" in action,
            "only opted-in jobs plan for Valgrind and install it when selected")
    require("skip-service-scan: 'true'" in compiler and "skip-service-scan:" not in library
            and field(action.split("  skip-service-scan:\n", 1)[1], "default", 4) == "'false'"
            and "value: ${{ inputs.skip-service-scan == 'true' && '1' || '' }}" in action,
            "skip the post-install service scan only in compiler and example jobs")

    plan_command = ["bash", "-c", textwrap.dedent(action.split("      run: |\n", 1)[1])]
    setup_script = textwrap.dedent(setup.split("        run: |\n", 1)[1])
    warm_command = ["bash", "-e", "-o", "pipefail", "-c", setup_script[setup_script.index(warm_start):]]
    install_command = ["bash", str(action_dir / "install.sh")]

    with tempfile.TemporaryDirectory(prefix="msan apt ") as temp:
        root = Path(temp)
        cache = root / "msan-apt"
        archives = cache / "archives"
        archives.mkdir(parents=True)
        good, bad, link = "good_1_amd64.deb", "bad_1_amd64.deb", "link_1_amd64.deb"
        digest = hashlib.sha256(b"expected package").hexdigest()
        other_digest = hashlib.sha256(b"alternate package").hexdigest()
        (cache / "manifest").write_text(
            "".join(f"{digest}  {name}\n" for name in (good, bad, link))
            + f"{other_digest}  {good}\n"
        )
        (archives / good).write_bytes(b"expected package")
        (archives / bad).write_bytes(b"different package")
        (archives / "unlisted.deb").write_bytes(b"expected package")
        (archives / link).symlink_to(archives / good)
        workflows = root / ".github/workflows"
        workflows.mkdir(parents=True)
        (workflows / "retry.sh").write_bytes((ROOT / ".github/workflows/retry.sh").read_bytes())
        mirror_helper = workflows / "disable_azure_mirror.sh"
        mirror_helper.write_text('''#!/bin/sh
if [ "$1" = --defer-regional ]; then
    touch deferred
    exit "${DEFER_STATUS:-0}"
fi
printf '%s\\n' "$@" > prefetch
''')
        commands_dir = root / "bin"
        commands_dir.mkdir()
        sudo = commands_dir / "sudo"
        sudo.write_text('#!/bin/sh\nif [ ! -f retry ]; then touch retry; exit 1; fi\nprintf "%s\\n" "$@"\n')
        sudo.chmod(0o755)
        sleep = commands_dir / "sleep"
        sleep.write_text("#!/bin/sh\nexit 0\n")
        sleep.chmod(0o755)
        env = dict(os.environ, RUNNER_TEMP=temp, GITHUB_ACTION_PATH=str(action_dir),
                   PATH=f"{commands_dir}{os.pathsep}{os.environ['PATH']}", NEEDRESTART_SUSPEND="")
        env.pop("WARM_DIRECTORY", None)
        run = subprocess.run(install_command, cwd=root,
                             env=dict(env, CACHE_KEY="fixture", PACKAGES="sqlite3"),
                             capture_output=True, text=True)
        require(run.returncode == 0, f"APT cache install failed: {run.stderr}")
        require(list(archives.iterdir()) == [archives / good], "only verified packages can reach APT")
        invocation = run.stdout.splitlines()
        idle_timeouts = {"Acquire::http::Timeout=15", "Acquire::https::Timeout=15"}
        require("iteration: 2/" in run.stdout and f"Dir::Cache::archives={archives}" in invocation
                and {arg for arg in invocation if arg.startswith("Acquire::")} == idle_timeouts
                and "NEEDRESTART_SUSPEND=" in invocation
                and "--no-install-recommends" in invocation and "sqlite3" in invocation,
                "retry APT with verified archives, short idle timeouts and normal service checks")
        prefetch = root / "prefetch"
        prefetch_args = prefetch.read_text().splitlines()
        require(prefetch_args[:2] == ["--try-regional-download", "--elapsed"] and prefetch_args[2].isdigit()
                and prefetch_args[3:] == ["sudo", "apt-get", "--quiet", "-y", "--download-only",
                    "-o", "Acquire::Retries=0",
                    "--no-install-recommends", "-o", "Acquire::http::Timeout=15",
                    "-o", "Acquire::https::Timeout=15", "-o", f"Dir::Cache::archives={archives}", "-o",
                    "APT::Keep-Downloaded-Packages=true",
                    "install", "sqlite3"],
                "bound idle serial downloads and leave package retries to the normal APT install")
        prefetch.unlink()
        (cache / "manifest").write_text(f"{digest}  {good}\n")
        subprocess.run(install_command, cwd=root,
                       env=dict(env, CACHE_KEY="fixture", PACKAGES="sqlite3"),
                       capture_output=True, check=True)
        require(not prefetch.exists(), "a complete archive cache needs no prefetch")
        uncached = subprocess.check_output(install_command, cwd=root,
                                           env=dict(env, CACHE_KEY="", PACKAGES="sqlite3", NEEDRESTART_SUSPEND="1"),
                                           text=True)
        require({"--no-install-recommends", "NEEDRESTART_SUSPEND=1", *idle_timeouts}.issubset(uncached.splitlines())
                and not prefetch.exists(),
                "pass the service-scan opt-in through sudo even without an archive cache")

        # Try the signed URIs with the parallel APT downloader before the mirror fallback.
        downloader = commands_dir / "apt-helper"
        downloader.write_text('''#!/bin/bash
set -eu
test "$LC_ALL" = "C"
test "$1 $2 $3 $4" = "-o Acquire::Retries=0 -o Acquire::http::Timeout=12"
shift 4
test "$1 $2 $3" = "-o Acquire::https::Timeout=12 download-file"
if [ "$4" = https://archive.example/large.deb ]; then
    test "$6" = "SHA256:$LARGE_PACKAGE_SHA"
    printf 'expected packageexpected package' > "$5"
    touch released
    exit 0
fi
test "$6" = "SHA256:$PACKAGE_SHA"
case "$4" in
  https://archive.example/bad.deb) /bin/sleep 1.1; touch failed-download; exit 100 ;;
  https://archive.example/after-failure.deb)
    for _ in {1..250}; do
      [ -f failed-download ] && break
      /bin/sleep 0.01
    done
    test -f failed-download
    /bin/sleep 0.1
    ;;
  https://archive.example/unavailable.deb)
    printf '%s\\n' attempt >> prefetch-attempts
    exit 100
    ;;
  https://archive.example/interrupted.deb)
    printf 'expected' > "$5"
    exit "$PREFETCH_EXIT_STATUS"
    ;;
  https://archive.example/idle.deb)
    printf 'expected' > "$5"
    echo "E: Failed to fetch $4  Connection timed out [IP: 127.0.0.1 80]" >&2
    exit 100
    ;;
  https://archive.example/connection-failed.deb)
    printf 'expected' > "$5"
    echo "E: Failed to fetch $4  Connection failed [IP: 127.0.0.1 80]" >&2
    exit 100
    ;;
  https://archive.example/http-*.deb)
    status=${4##*/http-}
    printf 'E: Failed to fetch %s  %s  HTTP error [IP: 127.0.0.1 80]\\n' "$4" "${status%.deb}" >&2
    exit 100
    ;;
  https://archive.example/rejected.deb)
    printf 'rejected' > "$5.FAILED"
    echo "E: Failed to fetch $4  Hash Sum mismatch" >&2
    exit 100
    ;;
  https://archive.example/wait.deb)
    for _ in {1..250}; do
      [ -f released ] && break
      /bin/sleep 0.01
    done
    test -f released
    ;;
  https://archive.example/release.deb) touch released ;;
esac
printf 'expected package' > "$5"
''')
        downloader.chmod(0o755)
        downloads = (good, bad, link, "extra_1_amd64.deb")
        (archives / good).unlink()
        (cache / "manifest").write_text("".join(f"{digest}  {name}\n" for name in downloads))
        (cache / "plan").write_text("".join(
            f"'https://archive.example/{source}.deb' {name} 16 SHA256:{digest}\n"
            for source, name in zip(("after-failure", "bad", "after-failure", "good"), downloads)
        ))
        parallel_env = dict(env, CACHE_KEY="fixture", PACKAGES="sqlite3", PACKAGE_SHA=digest)
        subprocess.run(install_command, cwd=root, env=parallel_env,
                       capture_output=True, check=True)
        require(prefetch.exists() and not (archives / bad).exists()
                and all((archives / name).read_bytes() == b"expected package" for name in downloads if name != bad),
                "other workers keep taking archives after one download fails")
        require(int(prefetch.read_text().splitlines()[2]) >= 1,
                "charge time spent in parallel prefetch against the regional mirror timeout")
        prefetch.unlink()
        for name in downloads:
            (archives / name).unlink(missing_ok=True)
        (cache / "plan").write_text("".join(
            f"'https://archive.example/unavailable.deb' {name} 16 SHA256:{digest}\n" for name in downloads
        ))
        subprocess.run(install_command, cwd=root, env=parallel_env,
                       capture_output=True, check=True)
        require(prefetch.exists() and (root / "prefetch-attempts").read_text().splitlines() == ["attempt"] * 3
                and not any((archives / name).exists() for name in downloads),
                "leave the rest for APT if all three workers encounter errors")
        prefetch.unlink()
        (cache / "plan").write_text((cache / "plan").read_text().replace("/unavailable.deb", "/good.deb"))
        subprocess.run(install_command, cwd=root, env=parallel_env,
                       capture_output=True, check=True)
        require(not prefetch.exists() and all((archives / name).is_file() for name in downloads),
                "a successful parallel prefetch needs no fallback")

        for name in downloads:
            (archives / name).unlink()
        (cache / "plan").write_text("".join(
            f"'https://archive.example/{source}.deb' {name} 16 SHA256:{digest}\n"
            for source, name in zip(("wait", "good", "link", "release"), downloads)
        ))
        subprocess.run(install_command, cwd=root, env=parallel_env,
                       capture_output=True, check=True)
        require(not prefetch.exists() and all((archives / name).is_file() for name in downloads),
                "a free worker starts the next archive even while the first download is waiting")

        (root / "released").unlink()
        for name in downloads:
            (archives / name).unlink()
        large_payload = b"expected package" * 2
        large_digest = hashlib.sha256(large_payload).hexdigest()
        (cache / "manifest").write_text("".join(f"{digest}  {name}\n" for name in downloads[:-1])
                                         + f"{large_digest}  {downloads[-1]}\n")
        (cache / "plan").write_text("".join(
            f"'https://archive.example/wait.deb' {name} 16 SHA256:{digest}\n" for name in downloads[:-1]
        ) + f"'https://archive.example/large.deb' {downloads[-1]} {len(large_payload)} SHA256:{large_digest}\n")
        subprocess.run(install_command, cwd=root,
                       env=dict(parallel_env, LARGE_PACKAGE_SHA=large_digest), capture_output=True, check=True)
        require(not prefetch.exists() and all((archives / name).is_file() for name in downloads),
                "start the largest archive even when it comes last in the APT plan")

        partial = archives / "partial" / good
        for source, status, expected, defer in (
                ("interrupted", "124", b"expected", False),
                ("interrupted", "100", b"expected", False),
                ("idle", "100", b"expected", True),
                ("connection-failed", "100", b"expected", True),
                ("http-404", "100", None, True),
                ("http-429", "100", None, True),
                ("http-503", "100", None, True),
                ("http-403", "100", None, False),
                ("rejected", "100", None, False)):
            (archives / good).unlink(missing_ok=True)
            (archives / bad).unlink(missing_ok=True)
            partial.unlink(missing_ok=True)
            prefetch.unlink(missing_ok=True)
            (root / "deferred").unlink(missing_ok=True)
            (cache / "plan").write_text(
                f"'https://archive.example/{source}.deb' {good} 16 SHA256:{digest}\n"
                f"'https://archive.example/good.deb' {bad} 16 SHA256:{digest}\n"
            )
            subprocess.run(install_command, cwd=root,
                           env=dict(parallel_env, PREFETCH_EXIT_STATUS=status),
                           capture_output=True, check=True)
            contents = partial.read_bytes() if partial.exists() else None
            require(contents == expected and not (archives / good).exists(),
                    f"leave only resumable bytes in APT's partial directory after {source} ({status})")
            require((root / "deferred").is_file() == defer and prefetch.exists() != defer,
                    f"switch mirrors for a confirmed mirror error on the last missing archive ({source})")

        for source, status, defer_status in (("interrupted", "124", "0"), ("interrupted", "124", "1"),
                                              ("idle", "100", "0"), ("idle", "100", "1"),
                                              ("connection-failed", "100", "0"), ("http-404", "100", "1"),
                                              ("rejected", "100", "0")):
            (cache / "plan").write_text("".join(
                f"'https://archive.example/{source}.deb' {name} 16 SHA256:{digest}\n" for name in (good, bad)
            ))
            for name in (good, bad):
                (archives / name).unlink(missing_ok=True)
                (archives / "partial" / name).unlink(missing_ok=True)
            prefetch.unlink(missing_ok=True)
            (root / "deferred").unlink(missing_ok=True)
            result = subprocess.run(install_command, cwd=root,
                                    env=dict(parallel_env, PREFETCH_EXIT_STATUS=status, DEFER_STATUS=defer_status),
                                    capture_output=True, text=True, check=True)
            require((root / "deferred").is_file() == (source != "rejected")
                    and prefetch.exists() == (source == "rejected" or defer_status != "0"),
                    "skip a stalled regional mirror only if the helper can put an alternate first")
            has_partial = source not in ("http-404", "rejected")
            require(all((archives / "partial" / name).is_file() == has_partial for name in (good, bad)),
                    "keep interrupted downloads for the alternate mirror to resume")
            if source in ("idle", "connection-failed"):
                require("Connection " in result.stderr, "keep the APT transport error in the logs")

        mixed = (good, bad, link)
        (cache / "manifest").write_text("".join(f"{digest}  {name}\n" for name in mixed))
        for second, defer in (("unavailable", False), ("idle", True)):
            for name in mixed:
                (archives / name).unlink(missing_ok=True)
                (archives / "partial" / name).unlink(missing_ok=True)
            prefetch.unlink(missing_ok=True)
            (root / "deferred").unlink(missing_ok=True)
            (cache / "plan").write_text("".join(
                f"'https://archive.example/{source}.deb' {name} 16 SHA256:{digest}\n"
                for source, name in zip(("idle", second, "good"), mixed)
            ))
            subprocess.run(install_command, cwd=root, env=parallel_env,
                           capture_output=True, check=True)
            require((root / "deferred").is_file() == defer and prefetch.exists() != defer,
                    "switch mirrors after two observed stalls even if another archive completed")
            require((archives / link).read_bytes() == b"expected package"
                    and (archives / "partial" / good).read_bytes() == b"expected",
                    "keep the verified archive and the resumable partial when switching mirrors")

        (cache / "manifest").write_text(f"{digest}  {good}\n{digest}  {bad}\n")
        (archives / bad).write_bytes(b"expected package")
        for source in ("good", "idle"):
            (cache / "plan").write_text(
                f"'https://archive.example/{source}.deb' {good} 16 SHA256:{digest}\n"
            )
            for stale in (archives / good, partial, prefetch, root / "deferred"):
                stale.unlink(missing_ok=True)
            subprocess.run(install_command, cwd=root, env=parallel_env,
                           capture_output=True, check=True)
            require(not prefetch.exists() and (archives / bad).read_bytes() == b"expected package",
                    "prefetch the single missing archive and keep verified packages")
            if source == "idle":
                require((root / "deferred").is_file() and partial.read_bytes() == b"expected"
                        and not (archives / good).exists(), "switch mirrors after the only missing archive stalls")
            else:
                require((archives / good).read_bytes() == b"expected package" and not (root / "deferred").exists(),
                        "install the verified single-archive download without switching mirrors")

        mirror_helper.write_text('test "$*" = "--skip-microsoft-prod"\n')
        (workflows / "refresh_apt_package_lists.sh").write_text("exit 0\n")
        apt_get = commands_dir / "apt-get"
        apt_get.write_text(
            "#!/bin/sh\nprintf '%s\\n' \"$@\" > requested\n"
            "printf \"'%s' good_1_amd64.deb 100 SHA256:%s\\n\" "
            "https://archive.example/good.deb \"$PACKAGE_SHA\"\n"
        )
        apt_get.chmod(0o755)
        output = root / "outputs"

        def resolve(packages, package_sha, expected_status=0, **overrides):
            output.write_text("")
            plan_env = dict(env, GITHUB_OUTPUT=str(output), PACKAGES=packages, PACKAGE_SHA=package_sha,
                            RUNNER_ARCH="X64", PLAN_VALGRIND="false", APT_REFRESH_DIRECTORY="")
            plan_env.update(overrides)
            run = subprocess.run(
                plan_command, cwd=root,
                env=plan_env, capture_output=True, text=True, timeout=10,
            )
            require(run.returncode == expected_status, f"unexpected APT plan status {run.returncode}: {run.stderr}")
            return dict(line.split("=", 1) for line in output.read_text().splitlines())

        plan = resolve("bison postgresql", digest)
        require((cache / "plan").read_text().startswith("'https://archive.example/good.deb'"),
                "keep the signed plan's URIs for prefetching")
        require("--no-install-recommends" in (root / "requested").read_text().splitlines(),
                "plan the same packages that prefetch and install use")
        require(plan["valgrind-package"] == "", "leave Valgrind selection disabled by default")
        require(resolve("postgresql bison bison", digest) == plan, "package order must not change the key")
        updated = resolve("bison postgresql", other_digest)
        require(updated["profile-prefix"] == plan["profile-prefix"] and updated["key"] != plan["key"],
                "package updates need a new exact key under the same profile")
        other = resolve("sqlite3", digest)
        require(other["profile-prefix"] != plan["profile-prefix"] and other["prefix"] == plan["prefix"],
                "profiles separate plans and share an Ubuntu and architecture fallback")
        manifest_key = hashlib.sha256(f"{digest}  {good}\n".encode()).hexdigest()
        require(plan["key"] == plan["profile-prefix"] + manifest_key
                and other["legacy-key"] == plan["legacy-key"] == plan["prefix"] + manifest_key,
                "both exact keys cover each archive filename and its signed hash")

        compiler = root / "v"
        compiler.write_text('''#!/usr/bin/env bash
set -eu
test "$GITHUB_JOB" = sanitize-memory-clang
if [ "$PLAN_VALGRIND" = true ]; then
  test "$*" = "$EXPECTED_ARGS"
  test "$VTEST_ONLY" = vlib/v/slow_tests/valgrind/valgrind_test.v
else
  test "$VTEST_ONLY" = "$(dirname "$VTEST_LIST_UNITS")/no-tests"
  case "$WARM_TEST_TOOL" in
    test-self) test "$*" = "-cc tcc -silent test-self -msan-compiler .github" ;;
    build-examples) test "$*" = "-silent build-examples" && test "$VJOBS" = 4 ;;
    *) exit 1 ;;
  esac
fi
for _ in {1..300}; do
  [ -f refresh-started ] && break
  /bin/sleep 0.01
done
test -f refresh-started
touch planner-overlapped
if [ "$PLAN_VALGRIND" != true ]; then
  for _ in {1..300}; do
    [ -f warm-prefetch-overlapped ] && break
    /bin/sleep 0.01
  done
  test -f warm-prefetch-overlapped
  touch warm-finished
fi
case "$PLAN" in
  selected) echo "$VTEST_ONLY" > "$VTEST_LIST_UNITS" ;;
  empty) touch "$VTEST_LIST_UNITS" ;;
  missing) ;;
  failed) touch "$VTEST_LIST_UNITS"; exit 1 ;;
esac
''')
        compiler.chmod(0o755)
        refresh = workflows / "refresh_apt_package_lists.sh"
        refresh.write_text('''set -eu
test "$*" = "--try-regional -o Acquire::Languages=none"
touch refresh-started
for _ in {1..300}; do
  [ -f planner-overlapped ] && exit "${REFRESH_STATUS:-0}"
  /bin/sleep 0.01
done
exit 1
''')
        planner_env = dict(PLAN_VALGRIND="true", SANITIZER_GITHUB_JOB="sanitize-memory-clang",
                           EXPECTED_ARGS=MSAN_LIBRARY_TEST_ARGS)
        overlap_markers = ("planner-overlapped", "refresh-started")
        for selection in ("selected", "empty", "missing", "failed"):
            for marker in overlap_markers:
                (root / marker).unlink(missing_ok=True)
            result = resolve("bison postgresql", digest, PLAN=selection, **planner_env)
            require((root / "planner-overlapped").exists(), "refresh APT indexes during Valgrind test selection")
            expected = "" if selection == "empty" else "valgrind"
            require(result["valgrind-package"] == expected and result["legacy-key"] == plan["legacy-key"],
                    f"incorrect Valgrind dependency for {selection} plan")
            requested = (root / "requested").read_text().splitlines()
            require(requested[requested.index("install") + 1:] == ["bison", "postgresql", *expected.split()],
                    f"resolve packages with the Valgrind dependency for {selection}")
            require((result["profile-prefix"] == plan["profile-prefix"]) == (selection == "empty"),
                    "keep the existing cache profiles for the final package sets")
        for marker in (*overlap_markers, "requested"):
            (root / marker).unlink(missing_ok=True)
        result = resolve("bison postgresql", digest, expected_status=9, PLAN="selected", REFRESH_STATUS="9",
                         **planner_env)
        require((root / "planner-overlapped").exists() and not result and not (root / "requested").exists(),
                "wait for the planner and propagate an index refresh failure before resolving packages")

        if shutil.which("flock") is None:
            return
        mirror_helper.write_text('''set -eu
case "$*" in
    --skip-microsoft-prod) ;;
    --defer-regional) touch deferred ;;
    *) exit 1 ;;
esac
''')
        downloader.write_text('''#!/bin/bash
set -eu
test "$7" = download-file
test "$8" = https://archive.example/good.deb
test "${10}" = "SHA256:$PACKAGE_SHA"
test -f planner-overlapped
if [ "$WARM_PREFETCH_MODE" = alternate-done ]; then
    test -f warm-finished
else
    test ! -f warm-finished
fi
if [ "$WARM_PREFETCH_MODE" != direct ]; then
    printf 'expected' > "$9"
    echo "E: Failed to fetch $8  Connection timed out [IP: 127.0.0.1 80]" >&2
    exit 100
fi
printf 'expected package' > "$9"
touch warm-prefetch-overlapped
''')
        sudo.write_text('''#!/bin/bash
set -eu
case " $* " in
    *' --download-only '*)
        test -f deferred && test ! -f warm-finished
        test "$(cat "$APT_TEST_PARTIAL")" = expected
        case " $* " in
            *' Acquire::Retries=0 '*) ;;
            *) exit 1 ;;
        esac
        touch warm-prefetch-overlapped
        if [ "$WARM_PREFETCH_MODE" = alternate-retry ]; then
            exit 100
        fi
        printf 'expected package' > "$APT_TEST_ARCHIVE"
        ;;
    *)
        test -f warm-finished
        if [[ "$WARM_PREFETCH_MODE" == alternate-retry || "$WARM_PREFETCH_MODE" == alternate-done ]]; then
            test ! -e "$APT_TEST_ARCHIVE"
            printf 'expected package' > "$APT_TEST_ARCHIVE"
        fi
        ;;
esac
''')
        actions = root / ".github/actions"
        actions.mkdir()
        (actions / "cache-msan-apt").symlink_to(action_dir, target_is_directory=True)
        warm_output = root / "environment"
        for tool, selection, transport in (("test-self", "empty", "direct"),
                                          ("build-examples", "empty", "direct"),
                                          ("test-self", "failed", "direct"),
                                          ("test-self", "empty", "alternate"),
                                          ("build-examples", "empty", "alternate-retry")):
            for marker in (*overlap_markers, "warm-finished", "warm-prefetch-overlapped", "deferred"):
                (root / marker).unlink(missing_ok=True)
            (archives / good).unlink(missing_ok=True)
            partial.unlink(missing_ok=True)
            warm_output.write_text("")
            with ThreadPoolExecutor(max_workers=1) as pool:
                pending = pool.submit(resolve, "bison postgresql", digest)
                subprocess.run(
                    warm_command, cwd=root, capture_output=True, check=True, timeout=5,
                    env=dict(env, GITHUB_WORKSPACE=str(root), GITHUB_ENV=str(warm_output),
                             WARM_TEST_TOOL=tool, PLAN=selection,
                             PLAN_VALGRIND="false", SANITIZER_GITHUB_JOB="sanitize-memory-clang"),
                )
                result = pending.result(timeout=10)
            warm_env = dict(line.split("=", 1) for line in warm_output.read_text().splitlines())
            require(result == plan and not (root / "warm-finished").exists(),
                    f"resolve the normal packages before {tool} is ready")
            install_env = dict(parallel_env, WARM_DIRECTORY=warm_env["WARM_DIRECTORY"],
                               WARM_PREFETCH_MODE=transport, APT_TEST_ARCHIVE=str(archives / good),
                               APT_TEST_PARTIAL=str(partial))
            install = subprocess.run(
                install_command, cwd=root, env=install_env,
                capture_output=True, text=True, timeout=10,
            )
            require(install.returncode == 0 and (root / "warm-prefetch-overlapped").is_file()
                    and (root / "warm-finished").is_file()
                    and (archives / good).read_bytes() == b"expected package",
                    f"download packages during {tool} preparation and install them afterwards: {install.stderr}")
            require(("The test step will prepare its tool again" in install.stdout) == (selection == "failed"),
                    f"{tool} preparation is optional even when it fails")
            require(("APT install will retry the alternate mirror." in install.stdout)
                    == (transport == "alternate-retry"),
                    "retry through the normal APT install after an incomplete alternate prefetch")

        for stale in (archives / good, partial, root / "warm-prefetch-overlapped", root / "deferred"):
            stale.unlink(missing_ok=True)
        completed = subprocess.run(install_command, cwd=root, capture_output=True, text=True, timeout=10,
                                   env=dict(install_env, WARM_PREFETCH_MODE="alternate-done"))
        require(completed.returncode == 0 and (root / "deferred").is_file()
                and not (root / "warm-prefetch-overlapped").exists()
                and (archives / good).read_bytes() == b"expected package",
                "download directly in the install when the test tool is already ready")


def check_msan_apt_slow_archive():
    action = ROOT / ".github/actions/cache-msan-apt/prune_archives.py"
    prefetch = runpy.run_path(str(action))["prefetch_missing"]
    completed, remaining = "complete.deb", "remaining.deb"
    digest = hashlib.sha256(b"package").hexdigest()
    expected = {name: {digest} for name in (completed, remaining)}
    mib = 1024 * 1024
    for elapsed, size, received, should_switch in (
        (25, 8 * mib, 1536 * 1024, True),
        (25, 8 * mib, 4 * mib, False),
        (25, mib, mib - 1024, False),
        (2, 8 * mib, 128 * 1024, False),
        (25, 8 * mib, 0, False),
    ):
        with tempfile.TemporaryDirectory(prefix="msan slow archive ") as temp:
            cache = Path(temp)
            (cache / "archives").mkdir()
            (cache / "plan").write_text(
                f"'https://archive.example/complete' {completed} 7 SHA256:{digest}\n"
                f"'https://archive.example/remaining' {remaining} {size} SHA256:{digest}\n"
            )
            clock = local()
            workers = Barrier(2, timeout=5)

            def download(command, **_options):
                target = Path(command[-2])
                workers.wait()
                if target.name == completed:
                    target.write_bytes(b"package")
                    return subprocess.CompletedProcess(command, 0, stderr="")
                clock.elapsed = elapsed
                if received:
                    with target.open("wb") as archive:
                        archive.truncate(received)
                return subprocess.CompletedProcess(command, 124, stderr="")

            missing = set(expected)
            command_runner = SimpleNamespace(run=download, DEVNULL=subprocess.DEVNULL, PIPE=subprocess.PIPE)
            with patch.dict(prefetch.__globals__,
                            shutil=SimpleNamespace(which=lambda _: "apt-helper"),
                            subprocess=command_runner,
                            time=SimpleNamespace(monotonic=lambda: getattr(clock, "elapsed", 0))):
                require(prefetch(cache, expected, missing) == should_switch,
                        f"APT mirror choice after {received}/{size} bytes in {elapsed} seconds")
            partial = cache / "archives/partial" / remaining
            require(missing == {remaining} and (cache / "archives" / completed).read_bytes() == b"package"
                    and (partial.stat().st_size if partial.exists() else 0) == received,
                    "retain verified and resumable archives across the prefetch deadline")


def check_msan_apt_early_mirror_switch():
    action = ROOT / ".github/actions/cache-msan-apt/prune_archives.py"
    prefetch = runpy.run_path(str(action))["prefetch_missing"]
    name = "package.deb"
    uri = "mirror+file:/etc/apt/apt-mirrors.txt/pool"
    with tempfile.TemporaryDirectory(prefix="msan single archive ") as temp:
        root = Path(temp)
        tools = root / "tools"
        tools.mkdir()
        downloader = tools / "apt-helper"
        downloader.write_text("""#!/bin/bash
set -eu
if [[ "${@: -3:1}" == */complete.deb ]]; then
    sleep "$OTHER_DELAY"
    printf complete > "${@: -2:1}"
    exit 0
fi
head -c "$PREFIX_BYTES" /dev/zero > "${@: -2:1}"
sleep 2
head -c "$PACKAGE_BYTES" /dev/zero > "${@: -2:1}"
""")
        downloader.chmod(0o755)
        apt = root / "apt"
        apt.mkdir()
        (apt / "sources.list").write_text("deb mirror+file:/etc/apt/apt-mirrors.txt noble main\n")
        regional = "http://us-east-1.ec2.archive.ubuntu.com/ubuntu/\tpriority:1\n"
        for case, size, received, alternate, other_archive, other_delay, should_switch in (
            ("slow", 1024 * 1024, 4096, True, "", "0", True),
            ("last-parallel-archive", 1024 * 1024, 4096, True, "complete.deb", "0", True),
            ("late-last-parallel-archive", 1024 * 1024, 4096, True, "complete.deb", "1", True),
            ("both-parallel-archives", 1024 * 1024, 4096, True, "other.deb", "0", False),
            ("no-alternate", 1024 * 1024, 4096, False, "", "0", False),
            ("nearly-complete", 4096, 4095, True, "", "0", False),
        ):
            cache = root / case
            archives = cache / "archives"
            archives.mkdir(parents=True)
            packages = {name: bytes(size)}
            if other_archive:
                packages[other_archive] = b"complete" if other_archive == "complete.deb" else bytes(size)
            checksums = {file: hashlib.sha256(data).hexdigest() for file, data in packages.items()}
            (cache / "plan").write_text("".join(
                f"'{uri}/{file}' {file} {len(data)} SHA256:{checksums[file]}\n"
                for file, data in packages.items()
            ))
            expected = {file: {checksum} for file, checksum in checksums.items()}
            mirrors = regional + ("http://archive.ubuntu.com/ubuntu/\tpriority:2\n" if alternate else "")
            (apt / "apt-mirrors.txt").write_text(mirrors)
            missing = set(packages)
            with patch.dict(os.environ, PATH=f"{tools}{os.pathsep}{os.environ['PATH']}",
                            V_CI_APT_ROOT=str(apt), PREFIX_BYTES=str(received), PACKAGE_BYTES=str(size),
                            OTHER_DELAY=other_delay), \
                    patch.dict(prefetch.__globals__, MIN_SLOW_SAMPLE_SECONDS=0.5, SLOW_SAMPLE_INTERVAL_SECONDS=0.25):
                require(prefetch(cache, expected, missing) == should_switch,
                        f"choose early APT mirror failover only for a slow transfer with an alternate ({case})")
            require((apt / "apt-mirrors.txt").read_text() == mirrors, "probing cannot change the mirror order")
            if should_switch:
                require(missing == {name} and not (archives / name).exists()
                        and (archives / "partial" / name).read_bytes() == bytes(received),
                        "cancel the slow download and retain its partial data")
            else:
                require(not missing and (archives / name).read_bytes() == bytes(size),
                        f"let the existing download finish ({case})")
            if other_archive:
                require((archives / other_archive).read_bytes() == packages[other_archive],
                        f"keep the other archive ({case})")


def check_msan_library_fingerprints(step):
    script = textwrap.dedent(step.split("        run: |\n", 1)[1])
    with tempfile.TemporaryDirectory(prefix="msan toolchain ") as directory:
        root = Path(directory)
        (root / "clang").write_text('#!/bin/sh\nprintf "clang version 18\\nTarget: x86_64-unknown-linux-gnu\\n"\n')
        (root / "dpkg-query").write_text('#!/bin/sh\nprintf "%s\\n" "$PACKAGES"\n')
        for tool in ("clang", "dpkg-query"):
            (root / tool).chmod(0o755)
        output = root / "output"
        env = dict(os.environ, PATH=f"{root}{os.pathsep}{os.environ['PATH']}",
                   RUNNER_TEMP=directory, GITHUB_OUTPUT=str(output),
                   ImageOS="ubuntu24", ImageVersion="current")

        def fingerprints(packages, **overrides):
            output.write_text("")
            subprocess.run(["bash", "-e", "-o", "pipefail", "-c", script], cwd=ROOT,
                           env=dict(env, PACKAGES="\n".join(packages), **overrides), check=True)
            return dict(line.split("=", 1) for line in output.read_text().splitlines())

        packages = ["libc6:amd64=1", "libc6-dev:amd64=1", "libssl-dev:amd64=3"]
        baseline = fingerprints(packages)
        for library in ("libpq", "sqlite", "freetype"):
            recipe = (ROOT / f".github/workflows/build_msan_{library}.sh").read_text()
            pin = re.search(r"^checksum=([a-f0-9]{64})$", recipe, re.M)
            require(pin is not None and baseline.get(f"{library}-source-pin") == pin[1],
                    f"key the {library} source archive by its pinned checksum")
        recipes = subprocess.check_output(["sha256sum", ".github/workflows/build_msan_libraries.mk",
                                           ".github/workflows/prepare_msan_libraries.sh"], cwd=ROOT, text=True)
        original_input = "\n".join([directory, "ubuntu24", "current", "clang version 18",
                                    "Target: x86_64-unknown-linux-gnu", *sorted(packages), recipes])
        original_key = hashlib.sha256(original_input.encode()).hexdigest()
        require(baseline["fingerprint"] == baseline["library-fingerprint"] == original_key,
                "preserve existing cache keys for the base packages")
        with_valgrind = fingerprints(packages + ["valgrind=2", "libc6-dbg:amd64=1"])
        require(with_valgrind["library-fingerprint"] == baseline["library-fingerprint"]
                and with_valgrind["fingerprint"] != baseline["fingerprint"],
                "only the library cache can ignore Valgrind and detached glibc debug symbols")
        for changed in (fingerprints(["libc6:amd64=2", *packages[1:]]),
                        fingerprints(["libc6-dev:amd64=2", packages[0], packages[2]]),
                        fingerprints(packages, ImageVersion="updated"),
                        fingerprints(packages, RUNNER_TEMP=f"{directory}/other")):
            require(all(changed[key] != baseline[key] for key in ("fingerprint", "library-fingerprint")),
                    "both caches cover the runner, install path and glibc build inputs")


def check_msan_grouped_source_archives(step):
    script = textwrap.dedent(step.split("        run: |\n", 1)[1])
    with tempfile.TemporaryDirectory(prefix="msan source caches ") as directory:
        root = Path(directory)
        cache = root / "msan-source-archives"
        cache.mkdir()
        (cache / "libpq").write_bytes(b"libpq archive")
        sqlite_archive = b"pinned SQLite archive"
        freetype_archive = b"pinned FreeType archive"
        sqlite = cache / "sqlite"
        freetype = cache / "freetype"
        output = root / "outputs"
        env = dict(os.environ, RUNNER_TEMP=directory, GITHUB_OUTPUT=str(output),
                   SQLITE_SOURCE_PIN=hashlib.sha256(sqlite_archive).hexdigest(),
                   FREETYPE_SOURCE_PIN=hashlib.sha256(freetype_archive).hexdigest())

        def check(expected):
            output.write_text("")
            subprocess.run(["bash", "-e", "-o", "pipefail", "-c", script], cwd=ROOT, env=env, check=True,
                           capture_output=True)
            require(output.read_text().splitlines() == expected,
                    f"expected verified grouped archives: {expected}")

        check([])
        sqlite.write_bytes(sqlite_archive)
        freetype.write_bytes(b"stale FreeType archive")
        check(["sqlite=true"])
        freetype.write_bytes(freetype_archive)
        check(["sqlite=true", "freetype=true"])
        sqlite.rename(root / "valid-sqlite")
        sqlite.symlink_to(root / "valid-sqlite")
        check(["freetype=true"])


def check_msan_library_reuse(plan):
    script = ROOT / ".github/workflows/prepare_msan_libraries.sh"
    plan_script = textwrap.dedent(plan.split("        run: |\n", 1)[1])
    with tempfile.TemporaryDirectory(prefix="msan libraries ") as temp:
        root = Path(temp)
        workflows = root / ".github/workflows"
        workflows.mkdir(parents=True)
        (workflows / script.name).write_bytes(script.read_bytes())
        for name in ("sqlite", "libpq", "freetype"):
            (workflows / f"build_msan_{name}.sh").write_text("original recipe\n")
        (root / "make").write_text(r'''#!/bin/bash
set -euo pipefail
[ "$1 $2 $3" = "-j4 -f .github/workflows/build_msan_libraries.mk" ]
shift 3
printf '%s\n' "$*" >> built
for name; do
    case "$name" in
        sqlite) pc=sqlite3; library=libsqlite3 ;;
        libpq) pc=libpq; library=libpq ;;
        freetype) pc=freetype2; library=libfreetype ;;
    esac
    lib="$RUNNER_TEMP/v-msan-$name/lib"
    mkdir -p "$lib/pkgconfig"
    echo "pkg-config file" > "$lib/pkgconfig/$pc.pc"
    echo "__msan_fixture" > "$lib/$library.so"
done
''')
        (root / "nm").write_text('#!/bin/sh\n[ "$1" = -D ] && cat "$2"\n')
        for tool in ("make", "nm"):
            (root / tool).chmod(0o755)
        env = dict(os.environ, RUNNER_TEMP=temp, PATH=f"{root}{os.pathsep}{os.environ['PATH']}")

        def prepare(expected):
            (root / "built").write_text("")
            run = subprocess.run(["bash", str(script)], cwd=root, env=env, capture_output=True, text=True)
            require(run.returncode == 0, f"MSan library preparation failed: {run.stderr}")
            require((root / "built").read_text().splitlines() == expected,
                    f"expected instrumented library builds: {expected}")

        def check_plan(*libraries, cache_key="restored-cache"):
            output = root / "output"
            output.write_text("")
            (root / "built").write_text("")
            run = subprocess.run(["bash", "-e", "-o", "pipefail", "-c", plan_script], cwd=root,
                                 env=dict(env, GITHUB_OUTPUT=str(output), LIBRARY_CACHE_MATCHED_KEY=cache_key),
                                 capture_output=True, text=True)
            require(run.returncode == 0, f"MSan library planning failed: {run.stderr}")
            require(output.read_text().splitlines() == [f"{library}=true" for library in libraries]
                    and not (root / "built").read_text(), "plan only the libraries that need a rebuild")

        check_plan("sqlite", "libpq", "freetype")
        prepare(["sqlite libpq freetype"])
        check_plan()
        prepare([])
        source_cache = root / "msan-source-archives"
        source_cache.mkdir()
        check_plan("sqlite", "libpq", "freetype", cache_key="")
        require(not list(root.glob("v-msan-*")) and source_cache.is_dir(),
                "discard all partial library installs when extraction did not complete")
        prepare(["sqlite libpq freetype"])
        check_plan()
        prepare([])
        (workflows / "build_msan_sqlite.sh").write_text("changed recipe\n")
        marker = root / "v-msan-sqlite/old-file"
        marker.touch()
        check_plan("sqlite")
        require(marker.exists(), "planning leaves cached libraries in place")
        prepare(["sqlite"])
        require(not marker.exists(), "discard stale files before rebuilding")
        (root / "v-msan-freetype/lib/libfreetype.so").write_text("uninstrumented fixture\n")
        check_plan("freetype")
        prepare(["freetype"])
        for library in ("sqlite", "freetype"):
            (workflows / f"build_msan_{library}.sh").write_text("updated recipe\n")
        check_plan("sqlite", "freetype")
        prepare(["sqlite freetype"])
        (workflows / "build_msan_libpq.sh").write_text("changed recipe\n")
        check_plan("libpq")
        prepare(["libpq"])
        (root / "v-msan-libpq/lib/libpq.so").unlink()
        check_plan("libpq")
        prepare(["libpq"])
        check_plan()
        prepare([])


def check_msan_example_filters():
    hot_reload = "/repo/examples/hot_reload/"
    ordinary = [f"/repo/examples/{name}" for name in ("app", "client.v", "viewer")]
    targets = [*ordinary, hot_reload + "reload.v"]
    filters = example_filters(targets, hot_reload)
    require(filters == [",".join([hot_reload, ordinary[2]]), ",".join(ordinary[:2])],
            "charge both passes through the hot-reload examples before assigning ordinary builds")
    require(example_filters(list(reversed(targets)), hot_reload) == filters,
            "the example split must be independent of discovery order")
    require(example_filters(ordinary, hot_reload) == [",".join([hot_reload, *ordinary[::2]]), ordinary[1]],
            "keep the alternating assignment when there are no live builds")
    require(example_filters([ordinary[0], hot_reload + "reload.v", hot_reload + "extra.v"], hot_reload)
            == [hot_reload, ordinary[0]], "keep every live build when ordinary targets run out")
    heavy = [f"/repo/examples/{path}" for path in (
        "js_dom_cube/main.v", "js_dom_draw/main.v",
        "wasm/change_color_by_id/serve_folder.v", "wasm/mandelbrot/serve_folder.v",
    )]
    weighted = example_filters(targets + heavy, hot_reload)
    require(weighted is not None, "the weighted example split must retain every target")
    selections = [set(shard.split(",")) for shard in weighted]
    require([len(shard.intersection(heavy)) for shard in selections] == [2, 2]
            and (selections[0] | selections[1]).issuperset(heavy)
            and not selections[0].intersection(selections[1]),
            "distribute the four expensive Veb builds across both shards")
    require(example_filters([ordinary[0], ordinary[0] + "_demo.v"], hot_reload) is None,
            "a project path must not also select an example from the other shard")
    require(example_filters([ordinary[0] + ",demo.v"], hot_reload) is None,
            "a path with a comma must use the complete build")

    with tempfile.TemporaryDirectory(prefix="msan example runner ") as temp:
        root = Path(temp).resolve()
        compiler = root / "v"
        compiler.write_text(r'''#!/bin/bash
set -eu
[ "$*" = "-silent build-examples" ]
if [ -n "${VTEST_LIST_UNITS:-}" ]; then
    printf 'list\n' >> "$LIST_CALLS"
    cp "$TARGETS" "$VTEST_LIST_UNITS"
else
    printf '%s|%s\n' "${VTEST_ONLY:-}" "${VTEST_FAIL_FAST:-}" >> "$CALLS"
    if [ "${VTEST_ONLY:-}" = "$FAIL_FILTER" ]; then
        exit "$FAIL_STATUS"
    fi
    if [ "${VTEST_ONLY:-}" = '/examples/hot_reload/' ]; then
        exit 23
    fi
fi
''')
        compiler.chmod(0o755)
        target_file, calls, list_calls = (root / name for name in ("targets", "calls", "list"))
        translated = [str(root) + path.removeprefix("/repo") for path in targets]
        target_file.write_text("\n".join(translated) + "\n")
        shared_filters = example_filters(translated, str(root / "examples/hot_reload") + "/")
        require(shared_filters is not None, "build a fixture with two independent example batches")
        command = [sys.executable, str(ROOT / ".github/workflows/msan_build_examples.py")]
        env = dict(os.environ, TARGETS=str(target_file), CALLS=str(calls),
                   LIST_CALLS=str(list_calls), VTEST_FAIL_FAST="1")
        env.pop("VTEST_ONLY", None)
        env.pop("VTEST_LIST_UNITS", None)
        for status, expected in ((0, ["|0"]), (19, ["|0", "/examples/hot_reload/|0"])):
            calls.write_text("")
            run = subprocess.run(command, cwd=root,
                                 env=dict(env, FAIL_FILTER="", FAIL_STATUS=str(status)), check=False)
            require(run.returncode == status and calls.read_text().splitlines() == expected
                    and not list_calls.exists(),
                    "use one ordinary queue, check live builds on failure and keep the original status")
        for index, selection in enumerate(shared_filters):
            calls.write_text("")
            list_calls.write_text("")
            run = subprocess.run([*command, f"examples-{index}"], cwd=root,
                                 env=dict(env, FAIL_FILTER=selection, FAIL_STATUS="19"), check=False)
            require(run.returncode == 19 and calls.read_text() == f"{selection}|1\n"
                    and list_calls.read_text() == "list\n", "retain explicitly selected batches")
        target_file.write_text(f"{translated[0]},extra.v\n")
        calls.write_text("")
        run = subprocess.run([*command, "examples-0"], cwd=root,
                             env=dict(env, FAIL_FILTER="", FAIL_STATUS="0"), check=False)
        require(run.returncode == 0 and calls.read_text() == "|1\n",
                "fall back to one unfiltered build when targets cannot be split")


def check_msan_native_objects():
    with tempfile.TemporaryDirectory(prefix="msan native objects ") as temp:
        root = Path(temp)
        compiler = root / "v"
        compiler.write_text('''#!/bin/bash
set -euo pipefail
[ "$GITHUB_JOB" = sanitize-memory-clang ]
[ "$*" = '-cflags -fsanitize=memory -ldflags -fuse-ld=lld-18 -silent test-self -msan-compiler vlib' ]
objects="$V3CACHE/v3_thirdparty_objs"
touch "$objects/request_example.manifest" "$objects/atomic_abc_def.o"
if [ -n "$NEW_OBJECT" ]; then
    touch "$objects/$NEW_OBJECT"
fi
exit "$TEST_EXIT"
''')
        compiler.chmod(0o755)
        output = root / "output"
        env = dict(os.environ, GITHUB_OUTPUT=str(output), V3CACHE=str(root / "cache"),
                   GITHUB_JOB="sanitize-memory-clang")
        env.pop("NATIVE_OBJECT_CACHE_MATCHED_KEY", None)
        command = ["bash", str(ROOT / NATIVE_OBJECT_WRAPPER), "./v", "-cflags", "-fsanitize=memory",
                   "-ldflags", "-fuse-ld=lld-18", "-silent", "test-self", "-msan-compiler", "vlib"]
        for name, status, changed in (("example_o_abc.o", 0, True), ("", 0, False),
                                      ("example_o_def.o", 1, False)):
            output.write_text("")
            run = subprocess.run(command, cwd=root, env=dict(env, NEW_OBJECT=name, TEST_EXIT=str(status)),
                                 capture_output=True, text=True)
            require(run.returncode == status, f"MSan test exit status changed: {run.stderr}")
            require(output.read_text() == ("native-objects-changed=true\n" if changed else ""),
                    "only a successful test run with changed C objects needs a cache update")

        cache = Path(env["V3CACHE"])
        cached_object = cache / "v3_thirdparty_objs/restored_o_fixture.o"
        other_cache = cache / "other-cache"
        other_cache.touch()
        for key, keep in ((None, True), ("fallback-key", True), ("", False)):
            cached_object.write_bytes(b"restored object")
            output.write_text("")
            restore_env = env if key is None else dict(env, NATIVE_OBJECT_CACHE_MATCHED_KEY=key)
            check = ["test", "-f"] if keep else ["test", "!", "-e"]
            subprocess.run([*command[:2], *check, str(cached_object)], cwd=root, env=restore_env, check=True)
            require(other_cache.is_file() and not output.read_text(),
                    "clear only the native object directory after an incomplete restore")

        cached_object.write_bytes(b"incomplete object")
        subprocess.run(command, cwd=root, env=dict(env, NATIVE_OBJECT_CACHE_MATCHED_KEY="",
                                                   NEW_OBJECT=cached_object.name, TEST_EXIT="0"), check=True)
        require(cached_object.read_bytes() == b"" and output.read_text() == "native-objects-changed=true\n",
                "rebuild and save an object with the same name after an incomplete restore")


def check_msan_compiler_preparation(command, vflags):
    script = Path(".github/workflows/prepare_msan_compiler.sh")
    with tempfile.TemporaryDirectory(prefix="msan-compiler-") as directory:
        root = Path(directory)
        tools = root / "tools"
        tools.mkdir()
        make = tools / "make"
        make.write_text('#!/bin/sh\ntouch "$RUNNER_TEMP/tcc-started"\nexit 99\n')
        make.chmod(0o755)
        for compiler_status, installed in ((0, False), (0, True), (32, False)):
            workspace = root / f"repo-{compiler_status}-{installed}"
            runner = workspace / "runner temp"
            runner.mkdir(parents=True)
            (workspace / script).parent.mkdir(parents=True)
            (workspace / script).write_bytes((ROOT / script).read_bytes())
            bundled_tcc = workspace / "thirdparty/tcc"
            if installed:
                bundled_tcc.mkdir(parents=True)
            (workspace / "cmd").mkdir()
            compiler = workspace / "v"
            compiler.write_text(r'''#!/usr/bin/env bash
set -eu
test "$GITHUB_JOB" = sanitize-memory-clang
test "$1 $2 $3 $4 $5 $6 $7" = "-prod -parallel-cc -no-prod-options -compile-backend amd64 -cflags -O2"
shift 7
test "$1 $2 $3 $5" = "-cflags -fsanitize=memory -o cmd/v"
test "$VFLAGS" = "-cc clang -gc none -cflags -fno-omit-frame-pointer -ldflags -fuse-ld=lld-18"
printf 'instrumented V\n' > "$4"
exit "$COMPILER_STATUS"
''')
            compiler.chmod(0o755)
            original = compiler.read_text()
            env = dict(os.environ, PATH=f"{tools}{os.pathsep}{os.environ['PATH']}",
                       RUNNER_TEMP=str(runner), VFLAGS=vflags, COMPILER_STATUS=str(compiler_status))
            run = subprocess.run(["bash", "-c", command], cwd=workspace, env=env, timeout=10,
                                 capture_output=True, text=True)
            require(run.returncode == compiler_status, f"MSan compiler exit changed: {run.stderr}")
            require(not (runner / "tcc-started").exists() and bundled_tcc.exists() == installed,
                    "the Clang build leaves the independently prepared TCC bundle alone")
            require(compiler.read_text() == (original if compiler_status else "instrumented V\n")
                    and not list(runner.glob("v-msan-build.*")),
                    "replace the compiler only after its build succeeds")


def check_compiler_unit_shards():
    """Execute the shard launcher and check complete coverage even when a worker fails."""
    workflow = (ROOT / ".github/workflows/compiler_ci.yml").read_text()
    lane = job(workflow, "unit-tests")
    groups = list(map(int, axis(lane, "group")))
    require(groups == [0, 1, 2, 3], "compiler unit tests need four runner groups")
    require(field(lane, "fail-fast", 6) == "false", "a failed compiler shard must not cancel another")
    require("include:" not in lane and "exclude:" not in lane, "all compiler runner groups must run")
    require(field(lane, "V3_UNIT_GROUP", 6) == "${{ matrix.group }}", "compiler group routing")
    require(field(lane, "V3_UNIT_GROUPS", 6) == "'4'", "compiler group count must match its matrix")
    require(field(lane, "V3_UNIT_WORKERS", 6) == "'4'", "compiler shards need a fixed worker count")
    require("VTEST_ONLY" not in lane, "compiler shards must retain the full test selection")
    step = script_step(lane, 'shards=$((V3_UNIT_GROUPS * workers))')
    script = textwrap.dedent(step.split("        run: |\n", 1)[1])
    require("--claims" not in script, "separate runners cannot share a filesystem claim queue")
    with tempfile.TemporaryDirectory(prefix="compiler unit shards ") as directory:
        workspace = Path(directory)
        compiler = workspace / "v"
        compiler.write_text(f"#!{sys.executable}\n" + r'''
import os
from pathlib import Path
import shutil
import sys

args = sys.argv[1:]
if Path(sys.argv[0]).name == 'v':
    assert args[:2] == ['-skip-running', '-o'] and args[3:] == ['vlib/v/test_all.vsh'], args
    record = Path(os.environ['SHARD_RECORD']) / ('compile-' + os.environ['V3_UNIT_GROUP'])
    record.touch(exist_ok=False)
    shutil.copy2(sys.argv[0], args[2])
    sys.exit(0)
if '--prepare-unit-cache' in args:
    Path(args[-1]).mkdir(parents=True)
    sys.exit(0)
assert args[:2] == ['--units-only', '--shard'] and len(args) == 3, args
index, total = map(int, args[2].split('/'))
assert total == 16 and 1 <= index <= total, args
record = Path(os.environ['SHARD_RECORD']) / str(index)
with record.open('x') as output:
    output.write(args[2])
print('finished shard ' + args[2])
if str(index) == os.environ['FAIL_SHARD']:
    print('1 of 1 unit test files failed:')
    print('  fixture_test.v')
    sys.exit(23)
''')
        compiler.chmod(0o755)
        for fail_shard in ("", "6"):
            records = workspace / ("failure" if fail_shard else "success")
            records.mkdir()
            for group in groups:
                runner = records / f"runner-{group}"
                runner.mkdir()
                env = dict(os.environ, RUNNER_TEMP=str(runner), V3_UNIT_GROUP=str(group),
                           V3_UNIT_GROUPS="4", V3_UNIT_WORKERS="4", SHARD_RECORD=str(records),
                           FAIL_SHARD=fail_shard, V3_TEST_UNIT_SHARED_V3=str(compiler),
                           V3_TEST_UNIT_V3_SRC=str(workspace / "vlib/v/v.v"))
                run = subprocess.run(["bash", "-c", script], cwd=workspace, env=env,
                                     capture_output=True, text=True, timeout=30)
                failed = fail_shard and (int(fail_shard) - 1) // 4 == group
                require(run.returncode == (1 if failed else 0),
                        f"compiler group {group} lost its worker status: {run.stdout}\n{run.stderr}")
                if failed:
                    require("shard 6/16 failed" in run.stdout and "fixture_test.v" in run.stdout,
                            "the failed shard and its test must remain visible")
            require(sorted(path.name for path in records.glob('compile-*'))
                    == [f'compile-{group}' for group in groups], "compile the unit harness once per runner")
            actual = sorted(int(path.name) for path in records.iterdir() if path.name.isdecimal())
            require(actual == list(range(1, 17)), "compiler shards must run exactly once, including after failure")


def check_test_compilers():
    """The first jobs build the compilers that tests build from vlib/v/v.v; test jobs install them."""
    build = 'sh .github/workflows/build_test_compilers.sh vprod-artifacts "$asset"'
    for name in ("bootstrapping_ci.yml", "ci_master.yml"):
        text = (ROOT / ".github/workflows" / name).read_text()
        flags = " -cflags -O2" if name == "ci_master.yml" else ' "${flags[@]}"'
        require(text.count(f"{build}{flags}\n") == 1, f"{name} must build the test compilers with its compiler")
        require(text.index('cp v "vprod-artifacts/$asset"') < text.index(build)
                < text.index("name: vprod-"), f"{name} must stage the test compilers before the upload")
    bootstrap = (ROOT / ".github/workflows/bootstrapping_ci.yml").read_text()
    stage = script_step(bootstrap, build + ' "${flags[@]}"')
    require('if [ "$VPROD_PLATFORM" = linux-x64 ]; then\n            flags=(-cflags -O2)' in stage,
            "only Linux changes the test driver optimization level")
    wait = "        run: sh .github/workflows/background_task.sh wait test-compilers\n"
    require("background_task.sh start test-compilers nice -n 19 \\\n          " + build in stage
            and 'export VTMP="$RUNNER_TEMP/' in stage and ' VCACHE="$RUNNER_TEMP/' in stage,
            "build the test compilers next to v up, at a lower priority and with caches that it does not wipe")
    require(bootstrap.count(wait) == 1 and bootstrap.index(stage) < bootstrap.index("./v -v up")
            < bootstrap.index(wait) < bootstrap.index("name: vprod-"),
            "the upload must wait for the test compilers")
    production = script_step(bootstrap, "V_CI_SOURCE_BUILD=1 sh .github/workflows/prepare_v.sh")
    require('if [ "$RUNNER_OS" = Linux ]; then\n            export V_CI_VPROD_PARALLEL_CC=1 VJOBS=3' in production,
            "Linux production builds need a bounded number of parallel C workers")
    action = (ROOT / ".github/actions/setup-v/action.yml").read_text()
    require("install_test_compilers.sh" in action, "the setup action must install the test compilers")
    install_step = action.split("    - name: Install the compilers of the tests\n", 1)[1]
    require('COMPILER_PATH: ${{ steps.binary.outputs.path }}' in install_step
            and '"$(dirname "$COMPILER_PATH")" "$COMPILER_ASSET"' in install_step,
            "install test compilers from the same download as the selected compiler")
    unit = (ROOT / ".github/workflows/compiler_ci.yml").read_text()
    require("vlib/v/v.v" not in unit.replace("$PWD/vlib/v/v.v", ""), "compiler_ci must not build the test driver")
    script = ROOT / ".github/workflows/install_test_compilers.sh"
    with tempfile.TemporaryDirectory(prefix="v test compilers ") as temp:
        folder, runner, env = Path(temp) / "artifact", Path(temp) / "runner", Path(temp) / "env"
        folder.mkdir()
        runner.mkdir()

        def install():
            environment = dict(os.environ, RUNNER_TEMP=str(runner), GITHUB_ENV=str(env))
            return subprocess.run(["bash", str(script), str(folder), "abc-linux-x64"], capture_output=True,
                                  env=environment, cwd=ROOT).returncode == 0

        require(not install(), "installed missing test compilers")
        for variant in ("shared-v3", "shared-v3-ownership"):
            data = variant.encode()
            (folder / f"abc-linux-x64-{variant}").write_bytes(data)
            (folder / f"abc-linux-x64-{variant}.sha256").write_text(
                f"{hashlib.sha256(data).hexdigest()}  abc-linux-x64-{variant}\n")
        (folder / "abc-linux-x64-shared-v3").write_bytes(b"tampered")
        require(not install() and not env.exists(), "installed a test compiler that does not match its checksum")
        (folder / "abc-linux-x64-shared-v3").write_bytes(b"shared-v3")
        require(install(), "the test compilers were not installed")
        lines = env.read_text().splitlines()
        require(lines == [f"V3_TEST_UNIT_SHARED_V3={runner}/v-test-compilers/shared-v3",
                          f"V3_TEST_UNIT_SHARED_V3_OWNERSHIP={runner}/v-test-compilers/shared-v3-ownership",
                          f"V3_TEST_UNIT_V3_SRC={ROOT}/vlib/v/v.v"], "test compiler variables changed")
        require(os.access(runner / "v-test-compilers/shared-v3", os.X_OK), "the test compilers must be executable")


def check_msan_bootstrap_snapshot(prepare, checkout):
    prepare_script, checkout_script = (textwrap.dedent(step.split("        run: |\n", 1)[1])
                                       for step in (prepare, checkout))
    with tempfile.TemporaryDirectory(prefix="msan snapshot ") as directory:
        root = Path(directory)
        source, commands = root / "source", root / "bin"
        source.mkdir()
        commands.mkdir()
        git = shutil.which("git")
        require(git is not None, "the snapshot check needs Git")
        contents = b"verified snapshot\n"
        (source / "v.c").write_bytes(contents)
        (source / "v_win.c").write_bytes(b"Windows snapshot\n")
        subprocess.run([git, "init", "--quiet", str(source)], check=True)
        subprocess.run([git, "-C", str(source), "add", "v.c", "v_win.c"], check=True)
        subprocess.run([git, "-C", str(source), "-c", "user.name=CI", "-c", "user.email=ci@example.invalid",
                        "-c", "commit.gpgsign=false", "commit", "--quiet", "-m", "Fixture"], check=True)
        subprocess.run([git, "-C", str(source), "config", "uploadpack.allowFilter", "true"], check=True)
        revision = subprocess.check_output([git, "-C", str(source), "rev-parse", "HEAD"], text=True).strip()
        blob = subprocess.check_output([git, "-C", str(source), "rev-parse", "HEAD:v.c"], text=True).strip()
        (commands / "git").write_text(r'''#!/bin/bash
set -eu
if [ "$1" = ls-remote ]; then
  case "$VC_PREPARATION" in
    prepared) printf '%040d\tHEAD\n' 0 ;;
    revision-only) printf '%s\tHEAD\n' "$VC_REVISION" ;;
    unavailable) printf '%s\tHEAD\n' "$VC_REVISION"; exit 1 ;;
  esac
  exit 0
fi
if [ "$1" = clone ]; then
  if [[ " $* " == *" --no-checkout "* ]]; then
    printf '%s\n' "$VC_PHASE" >> metadata-clones
    if [ "$VC_PHASE" = prepare ] && [ "$VC_PREPARATION" != prepared ]; then
      exit 1
    fi
    if [ "$VC_MODE" = partial ]; then
      mkdir -p "${!#}/.git"
      exit 124
    fi
    exec "$GIT_BIN" clone --quiet --depth=1 --filter=blob:none --no-checkout "file://$VC_SOURCE" "${!#}"
  fi
  echo full >> transfers
  if [[ "$VC_MODE" = standard || "$VC_MODE" = exhausted ]]; then
    mkdir -p "${!#}/.git"
    exit 124
  fi
  exec "$GIT_BIN" clone --quiet "$VC_SOURCE" "${!#}"
fi
if [ "$1" = -C ] && [ "$3" = checkout ]; then
  case "$VC_MODE" in
    git|slow|corrupt) ;;
    *) exit 1 ;;
  esac
fi
exec "$GIT_BIN" "$@"
''')
        (commands / "timeout").write_text('''#!/bin/sh
set -eu
if [ "$1" = 5s ]; then
  test "$2" = git
  shift
  exec "$@"
fi
test "$1" = --kill-after=5s
case "$2 $3 $4" in
  "10s git clone"|"60s git clone"|"60s make -j4") ;;
  "30s git -C")
    test ! -e "$5/v.c.download"
    echo git >> transfers
    test "$VC_MODE" != deadline || exit 124
    ;;
  *) exit 1 ;;
esac
shift 2
exec "$@"
''')
        (commands / "make").write_text('''#!/bin/sh
set -eu
test "$1 $2 $3" = "-j4 CC=clang latest_vc"
test ! -e vc
checkout=${4#VC=}
echo standard >> transfers
if [ "$VC_MODE" = exhausted ]; then
  mkdir -p "$checkout/.git"
  exit 124
fi
exec "$GIT_BIN" clone --quiet "$VC_SOURCE" "$checkout"
''')
        (commands / "curl").write_text(r'''#!/bin/bash
set -eu
test "${!#}" = "https://raw.githubusercontent.com/vlang/vc/$VC_REVISION/v.c"
test "${@: -3:1}" = --output
[[ " $* " == *" --max-time 30 "* ]]
[[ " $* " == *" --speed-limit 16384 --speed-time 15 "* ]]
echo raw >> transfers
case "$VC_MODE" in
  git|unavailable|standard|exhausted) exit 22 ;;
  slow|deadline) printf 'partial snapshot\n' > "${@: -2:1}"; exit 28 ;;
  corrupt) printf 'corrupt snapshot\n' > "${@: -2:1}" ;;
  raw) cp "$VC_SOURCE/v.c" "${@: -2:1}" ;;
  *) exit 1 ;;
esac
''')
        for tool in commands.iterdir():
            tool.chmod(0o755)
        expected_transfers = {
            "raw": ["raw"], "git": ["raw", "git"], "slow": ["raw", "git"], "corrupt": ["raw", "git"],
            "deadline": ["raw", "git", "full"], "unavailable": ["raw", "git", "full"],
            "partial": ["full"], "standard": ["raw", "git", "full", "standard"],
            "exhausted": ["raw", "git", "full", "standard"],
        }
        cases = [(mode, "prepared") for mode in expected_transfers if mode != "partial"]
        cases.extend((("git", "revision-only"), ("git", "unavailable"), ("partial", "revision-only")))
        for mode, preparation in cases:
            workspace = root / f"{mode}-{preparation}"
            workspace.mkdir()
            runner = workspace / "runner"
            runner.mkdir()
            output = workspace / "output"
            output.write_text("")
            env = dict(os.environ, PATH=f"{commands}{os.pathsep}{os.environ['PATH']}", GIT_BIN=git,
                       VC_SOURCE=str(source), VC_MODE=mode, VC_REVISION=revision, GITHUB_OUTPUT=str(output),
                       RUNNER_TEMP=str(runner), VC_PREPARATION=preparation, VC_PHASE="prepare")
            subprocess.run(["bash", "-e", "-o", "pipefail", "-c", prepare_script], cwd=workspace, env=env,
                           capture_output=True, text=True, check=True)
            prepared = dict(line.split("=", 1) for line in output.read_text().splitlines())
            snapshot = prepared.get("snapshot-directory", "")
            require(prepared.get("vc-revision") == (None if preparation == "unavailable" else revision)
                    and bool(snapshot) == (preparation == "prepared")
                    and (not snapshot or ((Path(snapshot) / ".git").is_dir()
                                         and not (Path(snapshot) / "v.c").exists())),
                    f"prepare only VC metadata or fall back to looking up its revision ({preparation})")
            output.write_text("")
            result = subprocess.run(["bash", "-e", "-o", "pipefail", "-c", checkout_script], cwd=workspace,
                                    env=dict(env, VC_PHASE="checkout", VC_SNAPSHOT=snapshot),
                                    capture_output=True, text=True)
            clones = (workspace / "metadata-clones").read_text().splitlines()
            require(clones == (["prepare"] if snapshot else ["prepare", "checkout"])
                    and not any(runner.iterdir()) and not list(workspace.glob(".vc-snapshot.*")),
                    f"reuse the prepared checkout and clean up temporary directories ({preparation})")
            require((workspace / "transfers").read_text().splitlines() == expected_transfers[mode],
                    f"use the checkout methods in order ({mode})")
            if mode == "exhausted":
                require(result.returncode == 124 and not (workspace / "vc").exists() and not output.read_text(),
                        "fail after the last deadline and leave no partial checkout")
                continue
            result.check_returncode()
            require(output.read_text() == f"revision={revision}\n"
                    and (workspace / "vc/v.c").read_bytes() == contents
                    and not (workspace / "vc/v.c.download").exists()
                    and (workspace / "vc/v_win.c").exists() == ("full" in expected_transfers[mode])
                    and ("does not match the VC commit" in result.stderr) == (mode == "corrupt"),
                    f"prefer the verified raw snapshot and fall back to Git when necessary ({mode})")
            checkout_git = [git, "-C", str(workspace / "vc")]
            require(not subprocess.check_output(checkout_git + ["status", "--porcelain", "--", "v.c"], text=True),
                    f"leave the verified snapshot in the Git index ({mode})")
            if mode == "raw":
                objects = subprocess.check_output(
                    checkout_git + ["rev-list", "--objects", "--missing=print", "HEAD"], text=True
                ).splitlines()
                require(f"?{blob}" in objects, "use the verified raw file directly from the worktree")


def check_msan_bootstrap_toolchain(capture, prepare):
    def script(step):
        return textwrap.dedent(step.split("        run: |\n", 1)[1])

    with tempfile.TemporaryDirectory(prefix="msan bootstrap toolchain ") as directory:
        root = Path(directory)
        tools = root / "bin"
        tools.mkdir()
        commands = {
            "clang": 'printf "clang version 18\\nTarget: x86_64-linux-gnu\\n"\n',
            "dpkg-query": 'printf "zlib1g=1.3\\nclang=18\\n"\n',
            "git": r'printf "H 100644 %s 0\tGNUmakefile\nS 100644 %s 0\tvlib/v/tests/fixture_test.v\n" '
                   '"$BUILD_BLOB" "$TEST_BLOB"\n',
        }
        for name, command in commands.items():
            path = tools / name
            path.write_text(f'#!/bin/sh\necho {name} >> "$CALLS"\n' + command)
            path.chmod(0o755)
        output, calls = root / "output", root / "calls"
        env = dict(os.environ, PATH=f"{tools}{os.pathsep}{os.environ['PATH']}",
                   RUNNER_TEMP=directory, GITHUB_WORKSPACE=str(root / "checkout"),
                   ImageOS="ubuntu24", ImageVersion="image", CALLS=str(calls),
                   GITHUB_OUTPUT=str(output), MSAN_BOOTSTRAP_ARGS="-j4 local=1",
                   MSAN_BOOTSTRAP_VFLAGS="-cc clang", VC_REVISION="1" * 40,
                   BUILD_BLOB="2" * 40, TEST_BLOB="3" * 40)
        bash = ["bash", "-e", "-o", "pipefail", "-c"]
        subprocess.run([*bash, script(capture)], cwd=root, env=env, check=True)
        toolchain = Path(output.read_text().strip().removeprefix("path="))
        require(calls.read_text().splitlines() == ["clang", "dpkg-query"],
                "capture the Clang version and installed packages before checkout")
        def expected_fingerprint(build_blob):
            sources = hashlib.sha256(f"H 100644 {build_blob} 0\tGNUmakefile\n".encode()).hexdigest()
            inputs = "\n".join([
                directory, env["GITHUB_WORKSPACE"], env["ImageOS"], env["ImageVersion"],
                env["MSAN_BOOTSTRAP_ARGS"], env["MSAN_BOOTSTRAP_VFLAGS"], sources, env["VC_REVISION"],
                "clang version 18\nTarget: x86_64-linux-gnu", "clang=18\nzlib1g=1.3", "",
            ])
            return hashlib.sha256(inputs.encode()).hexdigest()

        cases = (
            (str(toolchain), env["BUILD_BLOB"], env["TEST_BLOB"], ["git"]),
            ("", env["BUILD_BLOB"], "4" * 40, ["git", "clang", "dpkg-query"]),
            (str(toolchain), "5" * 40, env["TEST_BLOB"], ["git"]),
        )
        for path, build_blob, test_blob, expected in cases:
            output.write_text("")
            calls.write_text("")
            subprocess.run([*bash, script(prepare)], cwd=root, check=True,
                           env=dict(env, MSAN_BOOTSTRAP_TOOLCHAIN=path, BUILD_BLOB=build_blob,
                                    TEST_BLOB=test_blob))
            require(output.read_text() == f"fingerprint={expected_fingerprint(build_blob)}\n",
                    "fingerprint checked-out sources with prefetched or live toolchain data")
            require(calls.read_text().splitlines() == expected,
                    "reuse the available toolchain data and query again when it is missing")


def check_msan_bootstrap_cache(producer):
    fetch_tcc = script_step(producer, "VFLAGS= make -j4 CC=clang latest_tcc")
    vc_lookup = 'timeout 5s git ls-remote --exit-code "$repository" HEAD > "$remote_head" 2>/dev/null &'
    revision = script_step(producer, vc_lookup)
    capture = script_step(producer, 'echo "path=$toolchain" >> "$GITHUB_OUTPUT"')
    wait_inputs = "wait: [msan_bootstrap_revision, msan_bootstrap_toolchain]"
    prepare = script_step(producer, 'echo "fingerprint=${fingerprint%% *}" >> "$GITHUB_OUTPUT"')
    wait_tcc = "wait: msan_bootstrap_tcc"
    partial_clone = 'git clone --quiet --depth=1 --single-branch --filter=blob:none --no-checkout "$repository" "$snapshot"'
    checkout = script_step(producer, "snapshot=${VC_SNAPSHOT:-}")
    bootstrap = "name: Build V from the snapshot when needed"
    stage = script_step(producer, 'directory="$RUNNER_TEMP/v-msan-bootstrap"')
    verify = script_step(
        producer,
        'if bash .github/workflows/install_shared_v.sh "$RUNNER_TEMP/v-msan-bootstrap" v && ./v version; then',
    )
    restore, save = (next(step for step in re.split(r"^      - ", producer, flags=re.M)[1:]
                          if f"uses: actions/cache/{action}@v6" in step)
                     for action in ("restore", "save"))
    require("ls-files -t --stage -- GNUmakefile cmd thirdparty v.mod vlib" in prepare
            and "grep '^H ' | sha256sum" in prepare
            and field(prepare, "if", 8) == "steps.msan_bootstrap_revision.outputs.vc-revision != ''"
            and field(prepare, "VC_REVISION", 10) == "${{ steps.msan_bootstrap_revision.outputs.vc-revision }}"
            and '"$MSAN_BOOTSTRAP_ARGS" "$MSAN_BOOTSTRAP_VFLAGS" "${sources%% *}" "$VC_REVISION"' in prepare
            and 'cat -- "$toolchain"' in prepare
            and field(prepare, "MSAN_BOOTSTRAP_TOOLCHAIN", 10)
            == "${{ steps.msan_bootstrap_toolchain.outputs.path }}"
            and "clang --version" in prepare and "dpkg-query -W" in prepare,
            "fingerprint the exact sources and Clang toolchain")
    require(field(capture, "id", 8) == "msan_bootstrap_toolchain"
            and field(capture, "background", 8) == "true"
            and field(capture, "continue-on-error", 8) == "true"
            and "clang --version" in capture and "dpkg-query -W" in capture,
            "capture the toolchain while checkout runs and fall back when needed")
    check_msan_bootstrap_toolchain(capture, prepare)
    require(field(fetch_tcc, "id", 8) == "msan_bootstrap_tcc"
            and field(fetch_tcc, "background", 8) == "true"
            and "continue-on-error:" not in fetch_tcc
            and "git -C thirdparty/tcc rev-parse --verify HEAD" in fetch_tcc,
            "select and report the host-compatible TCC in the background")
    require(field(revision, "id", 8) == "msan_bootstrap_revision"
            and field(revision, "background", 8) == "true"
            and revision.index(vc_lookup) < revision.index(f"timeout 5s {partial_clone}")
            < revision.index("rev-parse --verify HEAD") < revision.index('kill "$remote_lookup"')
            < revision.index("snapshot-directory=%s") < revision.index('if wait "$remote_lookup"; then')
            < revision.index('! "$vc" =~ ^[0-9a-f]{40}$') < revision.index('echo "vc-revision=$vc"'),
            "prepare VC metadata and look up its revision concurrently, preferring the prepared checkout")
    require(field(restore, "if", 8) == "steps.msan_bootstrap_inputs.outputs.fingerprint != ''"
            and "steps.msan_bootstrap_inputs.outputs.fingerprint" in field(restore, "key", 10)
            and field(restore, "timeout-minutes", 8) == "1"
            and field(restore, "continue-on-error", 8) == "true"
            and "restore-keys:" not in restore
            and field(save, "key", 10) == "*msan_bootstrap_key",
            "give the exact bootstrap cache restore one minute before falling back to a build")
    require(field(verify, "if", 8) == "steps.msan_bootstrap_cache.outputs.cache-hit == 'true'"
            and field(checkout, "if", 8) == "steps.msan_bootstrap.outputs.ready != 'true'"
            and field(checkout, "id", 8) == "msan_bootstrap_vc"
            and field(checkout, "GIT_HTTP_LOW_SPEED_LIMIT", 10) == "'1'"
            and field(checkout, "GIT_HTTP_LOW_SPEED_TIME", 10) == "'15'"
            and field(checkout, "VC_SNAPSHOT", 10) == "${{ steps.msan_bootstrap_revision.outputs.snapshot-directory }}"
            and checkout.index('timeout --kill-after=5s 10s git clone') < checkout.index('fetch_snapshot_file ||')
            < checkout.index('timeout --kill-after=5s 30s git -C "$snapshot" checkout --quiet HEAD -- v.c')
            < checkout.index('mv -- "$snapshot" vc')
            < checkout.index('timeout --kill-after=5s 60s git clone')
            < checkout.index('VFLAGS= timeout --kill-after=5s 60s make -j4 CC=clang latest_vc')
            < checkout.index("git -C vc rev-parse HEAD") < checkout.index('echo "revision=$revision"'),
            "give each cold bootstrap snapshot fetch a deadline")
    check_msan_bootstrap_snapshot(revision, checkout)
    require("steps.msan_bootstrap_cache.outputs.cache-hit != 'true' &&" in stage
            and "steps.msan_bootstrap_revision.outputs.vc-revision != '' &&" in stage
            and "steps.msan_bootstrap_vc.outputs.revision == steps.msan_bootstrap_revision.outputs.vc-revision" in stage,
            "save the bootstrap only when the fetched VC matches the cache key")
    require(field(save, "if", 8) == "steps.msan_bootstrap_stage.outcome == 'success'"
            and producer.index(revision) < producer.index(capture) < producer.index("uses: actions/checkout@v7")
            < producer.index(fetch_tcc) < producer.index(wait_inputs) < producer.index(prepare) < producer.index(restore)
            < producer.index(verify) < producer.index(checkout) < producer.index(bootstrap) < producer.index(stage)
            < producer.index("name: Build V with MemorySanitizer") < producer.index(save) < producer.index(wait_tcc)
            < producer.index("name: Stage the instrumented compiler and bundled TCC"),
            "wait for TCC only after the compiler builds and before the artifact is packaged")
    require(field(save, "background", 8) == "true"
            and field(save, "timeout-minutes", 8) == "1"
            and field(save, "continue-on-error", 8) == "true"
            and producer.index(save) < producer.index("name: Stage the instrumented compiler and bundled TCC"),
            "save the optional bootstrap cache while publishing the required artifact, with a one-minute limit")

    command = textwrap.dedent(verify.split("        run: |\n", 1)[1])
    with tempfile.TemporaryDirectory(prefix="msan bootstrap ") as directory:
        root = Path(directory)
        files = root / ".github/workflows"
        files.mkdir(parents=True)
        installer = "install_shared_v.sh"
        (files / installer).write_bytes((ROOT / ".github/workflows" / installer).read_bytes())
        cache = root / "v-msan-bootstrap"
        cache.mkdir()
        output = root / "output"
        env = dict(os.environ, RUNNER_TEMP=directory, GITHUB_WORKSPACE=directory, GITHUB_OUTPUT=str(output))
        valid_binary = b"#!/bin/sh\nexit 0\n"
        unbootable_binary = b"#!/bin/sh\nexit 1\n"
        for binary, checksum_input, ready in (
                (valid_binary, valid_binary, True),
                (unbootable_binary, unbootable_binary, False),
                (b"truncated binary", valid_binary, False),
                (valid_binary, None, False)):
            output.write_text("")
            (cache / "v").write_bytes(binary)
            checksum = cache / "v.sha256"
            if checksum_input is None:
                checksum.unlink(missing_ok=True)
            else:
                digest = hashlib.sha256(checksum_input).hexdigest()
                checksum.write_text(f"{digest}  v\n")
            subprocess.run(["bash", "-e", "-o", "pipefail", "-c", command], cwd=root, env=env,
                           capture_output=True, check=True)
            require((root / "v").is_file() == ready
                    and output.read_text() == ("ready=true\n" if ready else ""),
                    "accept only a bootable compiler with a matching checksum")


def check_msan_compiler(workflow):
    require(field(workflow, "MSAN_CLANG_PACKAGES", 2) == "clang libclang-rt-18-dev",
            "install the Clang runtime explicitly when skipping APT recommendations")
    producer = job(workflow, "build-memory-compiler")
    consumers = job(workflow, "test-memory-compiler")
    producer_checkout = next(step for step in re.split(r"^      - ", producer, flags=re.M)[1:]
                             if step.startswith("uses: actions/checkout@v7\n"))
    require(field(producer_checkout, "sparse-checkout-cone-mode", 10) == "false"
            and "          sparse-checkout: |\n" in producer_checkout
            and "            !/examples/\n" in producer_checkout
            and "            !/vlib/v/tests/\n" in producer_checkout
            and "sparse-checkout:" not in consumers,
            "only the compiler producer skips examples and test sources at checkout")
    compiler_vflags = field(producer, "VFLAGS", 6)
    require(compiler_vflags == "&msan_compiler_vflags -cc clang -gc none -cflags -fno-omit-frame-pointer",
            "MSan compiler flags changed")
    require(field(consumers, "VFLAGS", 6) == "*msan_compiler_vflags", "MSan compiler flags must match")
    dependency = "uses: ./.github/actions/cache-msan-apt"
    require(dependency in consumers and "SANITIZER_RUNTIME_PACKAGES" not in consumers,
            "the MSan compiler tests and examples do not need PostgreSQL or Valgrind at runtime")
    packages = set(field(workflow, "SANITIZER_BASE_PACKAGES", 2).split())
    require({"libssl-dev", "libsqlite3-dev"} <= packages
            and not {"sqlite3", "libpq-dev", "valgrind", "postgresql"}.intersection(packages),
            "keep the OpenSSL and SQLite headers shared and install suite-specific dependencies where used")
    graphics_packages = set(field(workflow, "SANITIZER_GRAPHICS_PACKAGES", 2).split())
    freetype_alsa = set(field(workflow, "SANITIZER_FREETYPE_ALSA_PACKAGES", 2).split())
    require({"libxi-dev", "libxcursor-dev", "libgl-dev", "libxrandr-dev", "libegl-dev"} <= graphics_packages
            and freetype_alsa == {"libfreetype6-dev", "libasound2-dev"}
            and not graphics_packages.intersection(freetype_alsa)
            and not packages.intersection(freetype_alsa)
            and "${{ env.SANITIZER_GRAPHICS_PACKAGES }}" in consumers,
            "keep OpenGL and X11 for compiler tests and examples")
    require("${{ env.MSAN_CLANG_PACKAGES }}" in consumers, "keep the Clang runtime in every MSan test job")
    shard_packages = ("${{ matrix.shard == 'examples' && "
                      "format('libpq-dev {0}', env.SANITIZER_FREETYPE_ALSA_PACKAGES) || 'sqlite3' }}")
    require(shard_packages in consumers and "${{ env.SANITIZER_FREETYPE_ALSA_PACKAGES }}" not in consumers,
            "install libpq, FreeType and ALSA for examples and the SQLite CLI for compiler ORM tests")
    library_tests = job(workflow, "sanitize-linux")
    require("$SANITIZER_BASE_PACKAGES libpq-dev sqlite3" in library_tests
            and "${{ env.SANITIZER_BASE_PACKAGES }} libpq-dev sqlite3" in library_tests
            and "$SANITIZER_FREETYPE_ALSA_PACKAGES" in library_tests
            and "${{ env.SANITIZER_FREETYPE_ALSA_PACKAGES }}" in library_tests,
            "keep both database packages, FreeType and ALSA for the full sanitizer suites")
    for lane in (producer, consumers):
        require(field(lane, "runs-on", 4) == "ubuntu-24.04", "MSan compiler and tests need the same runner")
    setup = script_step(producer, 'bash .github/workflows/prepare_v.sh "${make_args[@]}" "VFLAGS=$MSAN_BOOTSTRAP_VFLAGS"')
    require(field(setup, "if", 8) == "steps.msan_bootstrap.outputs.ready != 'true'"
            and field(setup, "V_CI_REPORT_TCC", 10) == "'0'"
            and field(setup, "V_CI_SOURCE_BUILD", 10) == "'1'"
            and field(setup, "V_CI_BOOTSTRAP_FALLBACK", 10) == "'1'"
            and field(producer, "MSAN_BOOTSTRAP_ARGS", 6)
            == "'-j4 local=1 CC=clang --old-file=latest_tcc BOOTSTRAP_CACHE_WARMUP=0'"
            and field(producer, "MSAN_BOOTSTRAP_VFLAGS", 6) == "-cc clang",
            "select Clang for both bootstrap stages and probe TCC separately")
    check_msan_bootstrap_cache(producer)
    require(field(consumers, "needs", 4) == "build-memory-compiler", "MSan tests need the compiler artifact")
    require(axis(consumers, "shard") == ["0", "1", "examples"],
            "MSan needs two runners for the compiler shards and one for the example builds")
    require(field(consumers, "fail-fast", 6) == "false", "MSan must run all shards and examples")
    require(field(consumers, "VJOBS", 6) == "'3'", "MSan test workers per shard")
    require("VTEST_ONLY" not in consumers, "MSan retains the full suite selection")
    build = 'VFLAGS="$VFLAGS -ldflags -fuse-ld=lld-18" bash .github/workflows/prepare_msan_compiler.sh'
    build_step = command_step(producer, build)
    require(field(build_step, "VJOBS", 10) == "'4'", "MSan compiler build workers")
    require(workflow.count(build) == 1, "build the instrumented compiler once")
    check_msan_compiler_preparation(field(build_step, "run", 8), compiler_vflags.split(maxsplit=1)[1])
    tests = 'GITHUB_JOB="$SANITIZER_GITHUB_JOB" ./v -cc tcc -silent test-self -msan-compiler vlib/v/tests/'
    compiler_tests = command_step(consumers, tests)
    examples = (f'GITHUB_JOB="$SANITIZER_GITHUB_JOB" bash {NATIVE_OBJECT_WRAPPER}'
                ' python3 .github/workflows/msan_build_examples.py')
    examples_only = "matrix.shard == 'examples'"
    require(field(compiler_tests, "if", 8) == "${{ matrix.shard != 'examples' }}"
            and field(compiler_tests, "shell", 8) == "bash"
            and field(compiler_tests, "VTEST_SELF_SHARD_INDEX", 10) == "${{ matrix.shard }}"
            and field(compiler_tests, "VTEST_SELF_SHARD_COUNT", 10) == "'2'"
            and field(compiler_tests, "VTEST_FAIL_FAST", 10) == "'0'",
            "each compiler job runs one shard and reports failures after running its tests")
    routed_command(consumers, examples, examples_only)
    example_step = command_step(consumers, examples)
    require(field(example_step, "VJOBS", 10) == "'4'", "MSan example build workers")
    require(field(example_step, "id", 8) == "msan_example_builds"
            and field(example_step, "V3CACHE", 10) == "${{ runner.temp }}/msan-test-cache"
            and field(example_step, "NATIVE_OBJECT_CACHE_MATCHED_KEY", 10)
            == "${{ steps.msan_example_objects.outputs.cache-matched-key }}",
            "pass the completed example restore key to the private native cache launcher")
    steps = re.split(r"^      - ", consumers, flags=re.M)[1:]
    example_toolchain = next(step for step in steps if step.startswith("name: Identify the MemorySanitizer example toolchain\n"))
    example_restore = next(step for step in steps if step.startswith("name: Restore native C objects for MemorySanitizer examples\n"))
    example_save = next(step for step in steps if step.startswith("name: Save new native C objects from MemorySanitizer examples\n"))
    example_prefix = ("msan-example-objects-v1-${{ runner.arch }}-"
                      "${{ steps.msan_example_toolchain.outputs.fingerprint }}-")
    example_key = example_prefix + "examples-all-"
    require(field(example_toolchain, "if", 8) == examples_only
            and field(example_toolchain, "id", 8) == "msan_example_toolchain"
            and "clang --version" in example_toolchain and "dpkg-query -W" in example_toolchain
            and consumers.index(dependency) < consumers.index(example_toolchain) < consumers.index(example_restore),
            "fingerprint the installed example toolchain before restoring its objects")
    require(field(example_restore, "if", 8) == examples_only
            and field(example_restore, "id", 8) == "msan_example_objects"
            and field(example_restore, "env", 8) == "*msan_cache_download_env"
            and field(example_restore, "timeout-minutes", 8) == "1"
            and field(example_restore, "continue-on-error", 8) == "true"
            and field(example_restore, "uses", 8) == "actions/cache/restore@v6"
            and field(example_restore, "path", 10) == "*msan_native_object_path"
            and field(example_restore, "key", 10) == f"&msan_example_object_key {example_key}" + "${{ github.sha }}"
            and field(example_restore, "restore-keys", 10) == "|"
            and re.findall(r"^ {12}(msan-example-objects-v1-.+)$", example_restore, re.M)
            == [example_key, example_prefix + "examples-"],
            "prefer the combined example cache and fall back to an older cache with the same toolchain")
    require(field(example_save, "if", 8)
            == "${{ matrix.shard == 'examples' && steps.msan_example_objects.outputs.cache-hit != 'true' && steps.msan_example_builds.outputs.native-objects-changed == 'true' }}"
            and field(example_save, "timeout-minutes", 8) == "2"
            and field(example_save, "continue-on-error", 8) == "true"
            and field(example_save, "uses", 8) == "actions/cache/save@v6"
            and field(example_save, "path", 10) == "*msan_native_object_path"
            and field(example_save, "key", 10) == "*msan_example_object_key"
            and consumers.index(example_restore) < consumers.index(example_step) < consumers.index(example_save),
            "give the optional native object upload two minutes after successful example builds")
    require(field(producer, "name", 10) == "&msan_compiler_artifact v-msan-linux-x64",
            "publish the MSan compiler under the path selector's discovery name")
    download = next(step for step in steps if "uses: actions/download-artifact@v8" in step)
    require(field(download, "name", 10) == "*msan_compiler_artifact"
            and field(download, "path", 10) == "${{ runner.temp }}/v-msan"
            and field(download, "id", 8) == "msan_compiler_download"
            and field(download, "background", 8) == "true"
            and "continue-on-error:" not in download,
            "download the required same-run compiler outside the checkout in the background")
    package = 'tar --exclude=.git -cf - v thirdparty/tcc | zstd -q -4 -T4 --long=24 -c > "$artifact/v-msan.tar.zst"'
    checksum = "sha256sum v-msan.tar.zst > v-msan.tar.zst.sha256"
    require(producer.index(build) < producer.index(package) < producer.index(checksum)
            < producer.index("upload-artifact"),
            "stream the MSan compiler and bundled TCC into one checksummed archive")
    require(field(producer, "compression-level", 10) == "0", "avoid compressing the MSan artifact twice")
    verify = "sha256sum --check v-msan.tar.zst.sha256"
    unpack = 'zstd -q -dc "$artifact/v-msan.tar.zst" | tar -xf - -C "$GITHUB_WORKSPACE"'
    register_path = 'echo "$GITHUB_WORKSPACE" >> "$GITHUB_PATH"'
    wait = "wait: msan_compiler_download"
    require(consumers.index(download) < consumers.index("uses: actions/checkout@v7")
            < consumers.index("name: Start refreshing MemorySanitizer APT lists")
            < consumers.index(dependency) < consumers.index(wait) < consumers.index(verify)
            < consumers.index(unpack) < consumers.index(register_path)
            < consumers.index('bash "$helper/warm_test_tool.sh"')
            < consumers.index("wait: msan_compiler_setup")
            < min(consumers.index(tests), consumers.index(examples)),
            "install the verified compiler and TCC before using V")
    require("uses: ./.github/actions/setup-v" not in consumers,
            "the MSan compiler consumers use a single compiler artifact")


def check_msvc(workflow):
    lane = job(workflow, "sanitize-address-msvc")
    require(sorted(axis(lane, "stage")) == ["fmt", "vet"], "MSVC must retain both cleancode stages")
    require("exclude:" not in lane and "include:" not in lane, "unexpected MSVC matrix overrides")
    require(field(lane, "fail-fast", 6) == "false", "MSVC must run both cleancode stages")
    require(field(lane, "timeout-minutes", 4) == "45", "MSVC deadline changed")
    require(field(lane, "VTEST_CLEANCODE_STAGE", 6) == "${{ matrix.stage }}", "MSVC stage selection")
    require(field(lane, "VJOBS", 6) == "4", "MSVC cleancode must not serialize all files")
    require(field(lane, "VTEST_SHOW_START", 6) == "'1'", "MSVC must report the active file")
    cache = r".\.github\workflows\setup_windows_tool_cache.ps1"
    checks = r".\v.exe -silent test-cleancode"
    command_step(lane, cache)
    command_step(lane, checks)
    require(field(lane, "doctor", 10) == "'false'",
            "MSVC cleancode setup must skip the V doctor diagnostic")
    routed_command(lane, cache + " -Verify", "matrix.stage == 'vet'")
    positions = [lane.index(part) for part in (cache, "uses: ./.github/actions/setup-v",
                                               cache + " -Verify", checks)]
    require(positions == sorted(positions), "MSVC cleancode cache setup order")


def check_sanitizer_platforms(workflow):
    dispatch = job(workflow, "workflow_dispatch")
    require(dispatch.startswith("    inputs:\n      platform:\n")
            and field(dispatch, "type", 8) == "choice"
            and axis(dispatch, "options") == ["all", "linux", "windows"]
            and field(dispatch, "default", 8) == "all",
            "manual sanitizer runs can select Windows while defaulting to all platforms")
    require("group: sanitized-sanitized_ci-${{ inputs.platform || 'all' }}-${{ inputs.suite || 'all' }}-" in workflow,
            "each sanitizer invocation needs its own concurrency group")
    for excluded, jobs in (
        ("msan-compiler", ("sanitize-linux", "sanitize-address-clang-without-gc",
                           "sanitize-undefined-linux", "sanitize-memory-linux",
                           "build-sanitizer-compilers")),
        ("other-sanitizers", ("build-memory-compiler", "test-memory-compiler")),
    ):
        for name in jobs:
            body = job(workflow, name)
            condition = field(body, "if", 4)
            if condition == ">-":
                folded = re.search(r"^    if: >-\n((?:^      .+\n)+)", body, re.MULTILINE)
                require(folded is not None, f"missing condition for {name}")
                condition = " ".join(folded[1].split())
            require("github.ref == 'refs/heads/master' && inputs.platform != 'windows'" in condition
                    and f"inputs.suite != '{excluded}'" in condition,
                    f"{name} needs the Linux platform, master, and its selected suite")
    condition = field(job(workflow, "sanitize-address-msvc"), "if", 4)
    require(condition == "github.ref == 'refs/heads/master' && inputs.platform != 'linux' && inputs.suite != 'msan-compiler'",
            "the MSVC sanitizer needs the Windows platform and master")


if __name__ == "__main__":
    check_linux((ROOT / ".github/workflows/linux_ci.yml").read_text())
    check_macos_self_tests((ROOT / ".github/workflows/macos_ci.yml").read_text())
    check_macos((ROOT / ".github/workflows/tools_ci.yml").read_text())
    check_openbsd((ROOT / ".github/workflows/tools_ci.yml").read_text())
    check_bsd_compilers((ROOT / ".github/workflows/tools_ci.yml").read_text())
    check_docker_ubuntu_musl((ROOT / ".github/workflows/docker_ci.yml").read_text())
    check_windows_gcc((ROOT / ".github/workflows/windows_ci_gcc.yml").read_text())
    check_windows_msvc((ROOT / ".github/workflows/windows_ci_msvc.yml").read_text())
    sanitized = (ROOT / ".github/workflows/sanitized_ci.yml").read_text()
    check_sanitizer_platforms(sanitized)
    check_sanitizer_shards(sanitized)
    check_asan_without_gc(sanitized)
    check_msan_bundle_download()
    check_sanitizer_compilers(sanitized)
    check_instrumented_compiler_install()
    check_test_compilers()
    check_compiler_unit_shards()
    check_msan_apt_refresh(sanitized)
    check_msan_apt_cache(sanitized)
    check_msan_apt_slow_archive()
    check_msan_apt_early_mirror_switch()
    check_msan_native_objects()
    check_msan_example_filters()
    check_msan_compiler(sanitized)
    check_riscv((ROOT / ".github/workflows/riscv64_linux_ci.yml").read_text())
    check_s390x((ROOT / ".github/workflows/s390x_linux_ci.yml").read_text())
    check_msvc(sanitized)
    print("CI suite routing, complete shard coverage, and bootstrap prerequisites passed")
