"""Exercise compiler setup without downloading or compiling a real toolchain."""

import hashlib
import json
import os
import re
from pathlib import Path
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[2]
SHA = "0123456789abcdef0123456789abcdef01234567"
ISOLATED = ("VFLAGS", "VEXE", "VPROD", "MAKEFLAGS", "MFLAGS")

MOCK = r'''
import json
import os
import sys

tool = os.path.basename(sys.argv[0])
args = sys.argv[1:]
with open(os.environ["MOCK_LOG"], "a") as log:
    log.write(json.dumps({"tool": tool, "args": args, "cwd": os.getcwd(),
        "env": {key: os.environ.get(key) for key in
                ("VFLAGS", "VEXE", "VPROD", "MAKEFLAGS", "MFLAGS")}}) + "\n")
if tool == "git":
    assert args == ["rev-parse", "HEAD^{commit}"], args
    print(os.environ["MOCK_SHA"])
elif tool == "uname":
    print(os.environ["MOCK_ARCH" if args == ["-m"] else "MOCK_OS"])
elif tool == "getconf":
    if args == ["LONG_BIT"]:
        print(os.environ["MOCK_LONG_BIT"])
    else:
        assert args == ["GNU_LIBC_VERSION"], args
        print(os.environ["MOCK_LIBC"])
elif tool == "sw_vers":
    print(os.environ.get("MOCK_MACOS", "15.0"))
elif tool == "curl":
    sys.exit("Compiler setup must not download a binary")
elif tool == "tcc.exe":
    from pathlib import Path

    output = Path(args[args.index("-o") + 1])
    assert "GC_MALLOC" in output.with_suffix(".c").read_text()
    assert "thirdparty/tcc/lib/libgc.a" in args
    libgc = Path("thirdparty/tcc/lib/libgc.a")
    assert libgc.read_text() == "shared libgc"
    assert "C_INCLUDE_PATH" not in os.environ and "CPATH" not in os.environ
    output.write_text("#!/bin/sh\nexit " + os.environ.get("MOCK_TCC_STATUS", "0") + "\n")
    output.chmod(0o755)
elif tool == "make":
    from pathlib import Path
    import shutil

    if os.environ.get("MOCK_FAIL_FAST_BOOTSTRAP") and args[-1].startswith("BOOTSTRAP_VC_FAST_CC="):
        sys.exit(124)
    if "-C" in args:
        project = Path(args[args.index("-C") + 1])
        assert (project / "generated").is_file(), project
        if os.environ.get("MOCK_FAIL_BUILD"):
            (project / "v").write_text("incomplete production compiler")
            sys.exit(23)
        shutil.copyfile(os.environ["MOCK_PRODUCTION"], project / "v")
    elif not any(arg in args for arg in
                 ("latest_vc", "latest_tcc", "latest_legacy", "cache-basic-modules")):
        shutil.copyfile(os.environ["MOCK_BOOTSTRAP"], "v")
        Path("v").chmod(0o755)
'''

# The bundled TCC compiles the first stage of glibc x64 builds.
FAST_BOOTSTRAP = ["BOOTSTRAP_VC_FAST_CC=./thirdparty/tcc/tcc.exe"]

COMPILER = r'''
import json
import os
import sys

args = sys.argv[1:]
with open(os.environ["MOCK_LOG"], "a") as log:
    log.write(json.dumps({"tool": "compiler", "identity": COMPILER_ID,
        "args": args, "env": {key: os.environ.get(key) for key in
        ("VFLAGS", "VEXE", "VPROD", "MAKEFLAGS", "MFLAGS")}}) + "\n")
if "-generate-c-project" in args:
    from pathlib import Path

    assert args[0] == "self" and "-prod" in args, args
    Path(args[args.index("-generate-c-project") + 1], "generated").touch()
elif args and args[0] == "self":
    from pathlib import Path

    assert "-prod" in args and "-parallel-cc" in args, args
    output = Path(args[args.index("-o") + 1])
    if os.environ.get("MOCK_FAIL_PARALLEL"):
        output.write_text("incomplete production compiler")
        sys.exit(23)
    output.write_bytes(Path(os.environ["MOCK_PRODUCTION"]).read_bytes())
    output.chmod(0o755)
elif args == ["-version"]:
    if os.environ.get("MOCK_FAIL_VERSION"):
        sys.exit(24)
    print("V optimized compiler " + os.environ["MOCK_SHA"])
'''


class PrepareVTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(prefix="prepare-v-test-")
        self.addCleanup(temporary.cleanup)
        self.base = Path(temporary.name)
        self.repo = self.base / "你好 my $path, @с интервали"
        workflows = self.repo / ".github/workflows"
        workflows.mkdir(parents=True)
        shutil.copyfile(ROOT / ".github/workflows/prepare_v.sh", workflows / "prepare_v.sh")
        matchers = self.repo / ".github/problem-matchers"
        (matchers / "nested folder").mkdir(parents=True)
        (matchers / "v.json").write_text("{}\n")
        (matchers / "nested folder" / "test.json").write_text("{}\n")
        (matchers / "register_all.vsh").touch()
        build_tools = self.repo / "cmd/tools"
        build_tools.mkdir(parents=True)
        shutil.copyfile(ROOT / "cmd/tools/build_vprod.sh", build_tools / "build_vprod.sh")
        self.bin = self.base / "bin"
        self.bin.mkdir()
        for tool in ("make", "curl", "git", "uname", "getconf", "sw_vers", "clang", "gcc"):
            self.executable(self.bin / tool, MOCK)
        self.bootstrap = self.base / "bootstrap"
        self.production = self.base / "production"
        self.executable(self.bootstrap, COMPILER.replace("COMPILER_ID", repr("bootstrap")))
        self.executable(self.production, COMPILER.replace("COMPILER_ID", repr("production")))
        shutil.copyfile(self.bootstrap, self.repo / "v")
        (self.repo / "v").chmod(0o755)
        self.original = (self.repo / "v").read_bytes()
        self.log = self.base / "commands.jsonl"
        self.log.touch()
        temporary_files = self.base / "runner temp"
        temporary_files.mkdir()
        self.env = dict(os.environ)
        for key in list(self.env):
            if key.startswith(("V_CI_", "MOCK_")) or key in (
                *ISOLATED, "TERMUX_VERSION", "PREFIX", "GITHUB_JOB"
            ):
                self.env.pop(key)
        self.env.update({
            "PATH": str(self.bin) + os.pathsep + os.environ["PATH"],
            "RUNNER_TEMP": str(temporary_files),
            "TMPDIR": str(temporary_files),
            "MOCK_LOG": str(self.log),
            "MOCK_SHA": SHA,
            "MOCK_OS": "Linux",
            "MOCK_ARCH": "x86_64",
            "MOCK_LIBC": "glibc 2.35",
            "MOCK_LONG_BIT": "64",
            "MOCK_BOOTSTRAP": str(self.bootstrap),
            "MOCK_PRODUCTION": str(self.production),
            "VFLAGS": "-cc tcc -d test_configuration",
            "VEXE": "/must-not-build-with-this-compiler",
            "VPROD": "/must-not-recursively-build-this",
            "MAKEFLAGS": "inherited-make-flags",
            "MFLAGS": "inherited-short-make-flags",
        })

    def executable(self, path, source):
        # The stand-ins only use the standard library and run many times per case.
        path.write_text("#!" + sys.executable + " -S\n" + source)
        path.chmod(0o755)

    def run_prepare(self, *args, **env):
        return subprocess.run(
            ["sh", ".github/workflows/prepare_v.sh", *args],
            cwd=self.repo, env={**self.env, **env}, capture_output=True, text=True,
            timeout=15,
        )

    def events(self, tool=None):
        events = [json.loads(line) for line in self.log.read_text().splitlines()]
        return [event for event in events if tool is None or event["tool"] == tool]

    def asset(self, name=None, digest=None):
        folder = self.base / "workflow artifacts"
        folder.mkdir(exist_ok=True)
        path = folder / (name or f"{SHA}-linux-x64")
        shutil.copyfile(self.production, path)
        checksum = digest if digest is not None else hashlib.sha256(path.read_bytes()).hexdigest()
        Path(str(path) + ".sha256").write_text(checksum + "  " + path.name + "\n")
        return path

    def assert_success(self, result):
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual((self.repo / "v").read_bytes(), self.production.read_bytes())

    def assert_optimized_source_build(self):
        builds = [event for event in self.events("compiler") if "self" in event["args"]]
        self.assertEqual(len(builds), 1)
        self.assertIn("-prod", builds[0]["args"])
        for name in ISOLATED:
            self.assertIsNone(builds[0]["env"][name], name)
        native_builds = [event for event in self.events("make") if "-C" in event["args"]]
        self.assertEqual(len(native_builds), 1)
        self.assertTrue(str(self.repo) in native_builds[0]["args"][-1])
        for name in ISOLATED:
            self.assertIsNone(native_builds[0]["env"][name], name)

    def test_source_build_is_optimized_and_isolates_only_build_flags(self):
        result = self.run_prepare("-j2", V_CI_SOURCE_BUILD="1", V_CI_CC="gcc")
        self.assert_success(result)
        self.assert_optimized_source_build()
        self.assertEqual(self.events("curl"), [])
        build = next(event for event in self.events("compiler") if "self" in event["args"])
        self.assertEqual(build["args"][build["args"].index("-cc") + 1], "gcc")
        caches = [event for event in self.events("make") if "cache-basic-modules" in event["args"]]
        self.assertEqual(caches[0]["args"], ["-j2", "cache-basic-modules"])
        self.assertEqual(caches[0]["env"]["VFLAGS"], self.env["VFLAGS"])

    def test_parallel_source_build_installs_its_optimized_compiler(self):
        result = self.run_prepare(V_CI_SOURCE_BUILD="1", V_CI_VPROD_PARALLEL_CC="1")
        self.assert_success(result)
        builds = [event for event in self.events("compiler") if "self" in event["args"]]
        self.assertEqual([build["args"] for build in builds], [
            ["self", "-prod", "-cc", "clang", "-parallel-cc", "-o", "./vprod"],
        ])
        for name in ISOLATED:
            self.assertIsNone(builds[0]["env"][name], name)
        self.assertFalse(any("-C" in event["args"] for event in self.events("make")))

    def test_parallel_build_failure_retries_with_an_exported_c_project(self):
        result = self.run_prepare(
            V_CI_SOURCE_BUILD="1", V_CI_VPROD_PARALLEL_CC="1", MOCK_FAIL_PARALLEL="1"
        )
        self.assert_success(result)
        self.assertIn("retrying with the exported C project", result.stderr)
        builds = [event for event in self.events("compiler") if "self" in event["args"]]
        self.assertEqual(len(builds), 2)
        self.assertNotIn("-generate-c-project", builds[0]["args"])
        self.assertIn("-generate-c-project", builds[1]["args"])
        self.assertEqual(len([event for event in self.events("make") if "-C" in event["args"]]), 1)

    def test_source_only_ignores_prebuilt_and_never_downloads(self):
        result = self.run_prepare(V_CI_SOURCE_BUILD="1", V_CI_PREBUILT=str(self.asset()))
        self.assert_success(result)
        self.assert_optimized_source_build()
        self.assertEqual(self.events("curl"), [])

    def test_verified_artifact_reuses_compiler_and_provisions_dependencies(self):
        result = self.run_prepare(V_CI_PREBUILT=str(self.asset()), GITHUB_JOB="sanitize-memory-clang")
        self.assert_success(result)
        self.assertEqual(self.events("curl"), [])
        self.assertEqual([event["args"] for event in self.events("make")], [
            ["-j4", "latest_vc", "latest_tcc", "latest_legacy"],
            ["-j4", "cache-basic-modules"],
        ])
        self.assertEqual([event["args"] for event in self.events("compiler")], [
            ["-version"],
            ["-gc", "none", "run", "cmd/tools/detect_tcc.v"],
        ])
        matchers = self.repo.resolve() / ".github/problem-matchers"
        self.assertEqual(
            [line for line in result.stdout.splitlines() if line.startswith("::add-matcher::")],
            [
                f"::add-matcher::{matchers / 'nested folder/test.json'}",
                f"::add-matcher::{matchers / 'v.json'}",
            ],
        )

    def test_prebuilt_tcc_only_installs_compiler_and_tcc(self):
        (self.repo / "v").unlink()
        result = self.run_prepare("-j2", V_CI_PREBUILT=str(self.asset()), V_CI_PREBUILT_TCC_ONLY="1")
        self.assert_success(result)
        self.assertEqual([event["args"] for event in self.events("make")], [["-j2", "latest_tcc"]])
        self.assertEqual([event["args"] for event in self.events("compiler")], [["-version"]])

    def test_prebuilt_compiler_only_skips_dependency_setup(self):
        (self.repo / "v").unlink()
        result = self.run_prepare(
            V_CI_PREBUILT=str(self.asset()), V_CI_PREBUILT_COMPILER_ONLY="1"
        )
        self.assert_success(result)
        self.assertEqual(self.events("make"), [])
        self.assertEqual([event["args"] for event in self.events("compiler")], [["-version"]])

    def test_prebuilt_can_skip_cache_warmup_and_keep_test_setup(self):
        result = self.run_prepare(V_CI_PREBUILT=str(self.asset()), V_CI_PREBUILT_CACHE_WARMUP="0")
        self.assert_success(result)
        self.assertEqual([event["args"] for event in self.events("make")], [
            ["-j4", "latest_vc", "latest_tcc", "latest_legacy"],
        ])
        self.assertEqual([event["args"] for event in self.events("compiler")], [
            ["-version"],
            ["-gc", "none", "run", "cmd/tools/detect_tcc.v"],
        ])
        self.assertNotIn("::add-matcher::", result.stdout)

    def test_msan_prebuilt_setup_retains_tcc_and_problem_matchers(self):
        result = self.run_prepare(
            V_CI_PREBUILT=str(self.asset()), V_CI_PREBUILT_CACHE_WARMUP="0",
            V_CI_REPORT_TCC="0", VFLAGS="-cc clang -gc none", GITHUB_JOB="sanitize-memory-clang",
            V_CI_PREBUILT_BOOTSTRAP_SOURCES="0",
        )
        self.assert_success(result)
        self.assertEqual([event["args"] for event in self.events("make")], [
            ["-j4", "latest_tcc"],
        ])
        self.assertEqual([event["args"] for event in self.events("compiler")], [["-version"]])
        self.assertIn(f"::add-matcher::{self.repo.resolve()}/.github/problem-matchers/v.json", result.stdout)

    def test_shared_tcc_is_verified_and_checked_on_the_consumer(self):
        installed = self.repo / "thirdparty/tcc"
        installed.parent.mkdir()
        fixture = self.base / "tcc"
        (fixture / "lib").mkdir(parents=True)
        (fixture / "lib/libgc.a").write_text("shared libgc")
        self.executable(fixture / "tcc.exe", MOCK)
        compiler = self.asset()
        shared = compiler.parent
        archive = shared / "tcc.tar"
        with tarfile.open(archive, "w") as tar:
            tar.add(fixture, arcname="tcc")
        digest = hashlib.sha256(archive.read_bytes()).hexdigest()
        for checksum, probe_status, reused in (("0" * 64, "0", False), (digest, "7", False), (digest, "0", True)):
            with self.subTest(checksum=checksum, probe_status=probe_status):
                self.log.write_text("")
                (shared / "tcc.tar.sha256").write_text(f"{checksum}  tcc.tar\n")
                result = self.run_prepare(
                    "-j2", V_CI_PREBUILT=str(compiler), V_CI_PREBUILT_TCC=str(shared),
                    V_CI_PREBUILT_BOOTSTRAP_SOURCES="0", V_CI_PREBUILT_CACHE_WARMUP="0",
                    V_CI_REPORT_TCC="0", MOCK_TCC_STATUS=probe_status,
                )
                self.assert_success(result)
                self.assertEqual(bool(self.events("make")), not reused)
                self.assertEqual(installed.is_dir(), reused)
                self.assertEqual(list(installed.parent.glob(".v-ci-tcc.*")), [])
                self.assertEqual(len(self.events("tcc.exe")), int(checksum == digest))

    def test_artifact_reuse_does_not_bootstrap_a_missing_compiler(self):
        (self.repo / "v").unlink()
        result = self.run_prepare(V_CI_PREBUILT=str(self.asset()))
        self.assert_success(result)
        self.assertEqual([event["args"] for event in self.events("make")], [
            ["-j4", "latest_vc", "latest_tcc", "latest_legacy"],
            ["-j4", "cache-basic-modules"],
        ])
        self.assertEqual(self.events("curl"), [])

    def test_bootstrap_fallback_prefers_a_verified_artifact(self):
        (self.repo / "v").unlink()
        result = self.run_prepare(V_CI_BOOTSTRAP_FALLBACK="1", V_CI_PREBUILT=str(self.asset()))
        self.assert_success(result)
        self.assertEqual([event["args"] for event in self.events("make")], [
            ["-j4", "latest_vc", "latest_tcc", "latest_legacy"],
            ["-j4", "cache-basic-modules"],
        ])

    def test_bootstrap_fallback_uses_two_stages_without_test_flags(self):
        (self.repo / "v").unlink()
        result = self.run_prepare(
            "-j4", "BOOTSTRAP_CACHE_WARMUP=0",
            V_CI_SOURCE_BUILD="1", V_CI_BOOTSTRAP_FALLBACK="1", V_CI_PREBUILT_COMPILER_ONLY="1",
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual((self.repo / "v").read_bytes(), self.original)
        builds = self.events("make")
        self.assertEqual([event["args"] for event in builds], [
            ["-j4", "BOOTSTRAP_CACHE_WARMUP=0", "BOOTSTRAP_STAGES=2", *FAST_BOOTSTRAP],
        ])
        self.assertEqual(builds[0]["env"]["VFLAGS"], "")
        self.assertEqual(self.events("compiler"), [])

    def test_macos_images_reuse_the_same_exact_commit_arm64_compiler(self):
        for version in ("15.0", "26.0"):
            with self.subTest(version=version):
                self.log.write_text("")
                (self.repo / "v").unlink()
                result = self.run_prepare(
                    MOCK_OS="Darwin", MOCK_ARCH="arm64", MOCK_MACOS=version,
                    V_CI_PREBUILT=str(self.asset(f"{SHA}-macos-arm64")),
                )
                self.assert_success(result)
                self.assertEqual([event["args"] for event in self.events("make")], [
                    ["-j4", "latest_vc", "latest_tcc", "latest_legacy"],
                    ["-j4", "cache-basic-modules"],
                ])
                self.assertFalse(any("self" in event["args"] for event in self.events("compiler")))

    def test_macos_artifacts_require_matching_commit_platform_and_checksum(self):
        for name, digest in [
            ("f" * 40 + "-macos-arm64", None),
            (f"{SHA}-macos-x64", None),
            (f"{SHA}-linux-x64", None),
            (f"{SHA}-macos-arm64", "0" * 64),
        ]:
            with self.subTest(name=name, digest=digest):
                self.log.write_text("")
                result = self.run_prepare(
                    MOCK_OS="Darwin", MOCK_ARCH="arm64", MOCK_MACOS="26.0",
                    V_CI_PREBUILT=str(self.asset(name, digest)),
                )
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual((self.repo / "v").read_bytes(), self.original)
                self.assertEqual(self.events("make") + self.events("compiler"), [])

    def test_verified_termux_artifacts_reuse_compiler_for_each_architecture(self):
        for arch, platform in [("aarch64", "termux-arm64"), ("x86_64", "termux-x64")]:
            with self.subTest(arch=arch):
                self.log.write_text("")
                result = self.run_prepare(
                    TERMUX_VERSION="0.118.3", MOCK_ARCH=arch, MOCK_LIBC="bionic",
                    V_CI_PREBUILT=str(self.asset(f"{SHA}-{platform}")),
                )
                self.assert_success(result)
                self.assertEqual([event["args"] for event in self.events("make")], [
                    ["-j4", "latest_vc", "latest_tcc", "latest_legacy"],
                    ["-j4", "cache-basic-modules"],
                ])
                self.assertFalse(any("self" in event["args"] for event in self.events("compiler")))

    def test_termux_artifacts_require_matching_platform_and_checksum(self):
        for arch, version, platform, digest in [
            ("x86_64", "0.118.3", "linux-x64", None),
            ("aarch64", "0.118.3", "termux-x64", None),
            ("x86_64", "0.118.3", "termux-arm64", None),
            ("x86_64", "", "termux-x64", None),
            ("aarch64", "0.118.3", "termux-arm64", "0" * 64),
        ]:
            with self.subTest(arch=arch, version=version, platform=platform, digest=digest):
                self.log.write_text("")
                result = self.run_prepare(
                    TERMUX_VERSION=version, MOCK_ARCH=arch,
                    V_CI_PREBUILT=str(self.asset(f"{SHA}-{platform}", digest)),
                )
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual((self.repo / "v").read_bytes(), self.original)
                self.assertEqual(self.events("make") + self.events("compiler") + self.events("curl"), [])

    def test_wrong_checksum_commit_or_platform_cannot_replace_compiler(self):
        cases = [
            (None, "0" * 64),
            (None, "not-a-checksum"),
            (None, "f" * 63),
            ("f" * 40 + "-linux-x64", None),
            (SHA + "-macos-arm64", None),
        ]
        for name, digest in cases:
            with self.subTest(name=name, digest=digest):
                self.log.write_text("")
                result = self.run_prepare(V_CI_PREBUILT=str(self.asset(name, digest)))
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual((self.repo / "v").read_bytes(), self.original)
                self.assertEqual(self.events("make") + self.events("compiler") + self.events("curl"), [])

    def test_missing_artifact_or_checksum_cannot_replace_compiler(self):
        for missing_checksum in (False, True):
            with self.subTest(missing_checksum=missing_checksum):
                self.log.write_text("")
                asset = self.asset()
                missing = Path(str(asset) + ".sha256") if missing_checksum else asset
                missing.unlink()
                result = self.run_prepare(V_CI_PREBUILT=str(asset))
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual((self.repo / "v").read_bytes(), self.original)
                self.assertEqual(self.events("make") + self.events("compiler") + self.events("curl"), [])

    def test_failed_production_build_preserves_bootstrap_compiler(self):
        result = self.run_prepare(V_CI_SOURCE_BUILD="1", MOCK_FAIL_BUILD="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual((self.repo / "v").read_bytes(), self.original)
        self.assertEqual(list(self.repo.glob("vprod.build.*")), [])
        self.assertFalse(any("cache-basic-modules" in event["args"] for event in self.events("make")))

    def test_failed_parallel_and_exported_builds_preserve_bootstrap_compiler(self):
        result = self.run_prepare(
            V_CI_SOURCE_BUILD="1", V_CI_VPROD_PARALLEL_CC="1",
            MOCK_FAIL_PARALLEL="1", MOCK_FAIL_BUILD="1",
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual((self.repo / "v").read_bytes(), self.original)
        self.assertFalse((self.repo / "vprod").exists())

    def test_unusable_artifact_preserves_bootstrap_compiler(self):
        result = self.run_prepare(V_CI_PREBUILT=str(self.asset()), MOCK_FAIL_VERSION="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual((self.repo / "v").read_bytes(), self.original)

    def test_default_build_optimizes_source_without_fetching_a_binary(self):
        result = self.run_prepare()
        self.assert_success(result)
        self.assert_optimized_source_build()
        self.assertEqual(self.events("curl"), [])

    def test_invalid_source_build_option_fails_before_modifying_checkout(self):
        result = self.run_prepare(V_CI_SOURCE_BUILD="true")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("V_CI_SOURCE_BUILD must be 0 or 1", result.stderr)
        self.assertEqual((self.repo / "v").read_bytes(), self.original)
        self.assertEqual(self.events(), [])

    def test_generate_stage_only_writes_the_c_project(self):
        result = self.run_prepare(V_CI_SOURCE_BUILD="1", V_CI_VPROD_STAGE="generate")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertTrue((self.repo / "vprod.project" / "generated").is_file())
        self.assertEqual((self.repo / "v").read_bytes(), self.original)
        builds = [event for event in self.events("compiler") if "self" in event["args"]]
        self.assertEqual(len(builds), 1)
        self.assertIn("-prod", builds[0]["args"])
        for name in ISOLATED:
            self.assertIsNone(builds[0]["env"][name], name)
        # Neither the native C compile, the version check nor the caches run here.
        self.assertEqual([event for event in self.events("make") if "-C" in event["args"]], [])
        self.assertNotIn(["-version"], [event["args"] for event in self.events("compiler")])
        self.assertFalse(any("cache-basic-modules" in event["args"] for event in self.events("make")))

    def test_install_stage_installs_the_compiled_project(self):
        project = self.repo / "vprod.project"
        project.mkdir()
        shutil.copyfile(self.production, project / "v")
        result = self.run_prepare("-j2", V_CI_SOURCE_BUILD="1", V_CI_VPROD_STAGE="install")
        self.assert_success(result)
        self.assertFalse(project.exists())
        self.assertEqual([event for event in self.events("compiler") if "self" in event["args"]], [])
        self.assertEqual([event for event in self.events("make") if "-C" in event["args"]], [])
        caches = [event for event in self.events("make") if "cache-basic-modules" in event["args"]]
        self.assertEqual(caches[0]["args"], ["-j2", "cache-basic-modules"])

    def test_install_stage_without_a_compiled_project_preserves_compiler(self):
        (self.repo / "vprod.project").mkdir()
        result = self.run_prepare(V_CI_SOURCE_BUILD="1", V_CI_VPROD_STAGE="install")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("No compiled compiler", result.stderr)
        self.assertEqual((self.repo / "v").read_bytes(), self.original)
        self.assertEqual(self.events("make") + self.events("compiler"), [])

    def test_invalid_vprod_stage_options_fail_before_modifying_checkout(self):
        for env, message in [
            ({"V_CI_SOURCE_BUILD": "1", "V_CI_VPROD_STAGE": "compile"}, "must be generate or install"),
            ({"V_CI_VPROD_STAGE": "generate"}, "needs V_CI_SOURCE_BUILD=1"),
        ]:
            with self.subTest(env=env):
                result = self.run_prepare(**env)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(message, result.stderr)
                self.assertEqual((self.repo / "v").read_bytes(), self.original)
                self.assertEqual(self.events(), [])

    def test_empty_checkout_bootstraps_before_optimized_build(self):
        (self.repo / "v").unlink()
        result = self.run_prepare(
            "-j2", V_CI_SOURCE_BUILD="1", V_CI_PREBUILT_TCC_ONLY="1", V_CI_PREBUILT_CACHE_WARMUP="0",
            V_CI_PREBUILT_BOOTSTRAP_SOURCES="0",
        )
        self.assert_success(result)
        self.assert_optimized_source_build()
        self.assertEqual(self.events("make")[0]["args"], ["-j2", *FAST_BOOTSTRAP])
        self.assertEqual(self.events("make")[-1]["args"], ["-j2", "cache-basic-modules"])

    def test_requested_c_compiler_builds_the_first_stage(self):
        (self.repo / "v").unlink()
        self.assert_success(self.run_prepare("-j2", V_CI_SOURCE_BUILD="1", CC="gcc"))
        self.assertEqual(self.events("make")[0]["args"], ["-j2"])

    def test_failed_fast_bootstrap_starts_again_with_the_c_compiler(self):
        (self.repo / "v").unlink()
        self.assert_success(self.run_prepare("-j2", V_CI_SOURCE_BUILD="1", MOCK_FAIL_FAST_BOOTSTRAP="1"))
        self.assertEqual([event["args"] for event in self.events("make")[:2]], [["-j2", *FAST_BOOTSTRAP], ["-j2"]])

    def test_incompatible_libc_builds_native_optimized_compiler(self):
        result = self.run_prepare(MOCK_LIBC="glibc 2.31")
        self.assert_success(result)
        self.assert_optimized_source_build()
        self.assertEqual(self.events("curl"), [])

    def test_incompatible_libc_rejects_explicit_linux_artifact(self):
        result = self.run_prepare(MOCK_LIBC="glibc 2.31", V_CI_PREBUILT=str(self.asset()))
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual((self.repo / "v").read_bytes(), self.original)
        self.assertEqual(self.events("make") + self.events("compiler") + self.events("curl"), [])

    def test_platform_selection_rejects_incompatible_hosts(self):
        for operating_system, arch, libc, macos, expected in [
            ("Linux", "x86_64", "glibc 2.35", "", "linux-x64"),
            ("Linux", "x86_64", "glibc 2.31", "", ""),
            ("Linux", "x86_64", "musl", "", ""),
            ("Linux", "x86_64", "bionic", "", ""),
            ("Linux", "aarch64", "glibc 2.35", "", ""),
            ("Darwin", "arm64", "", "15.0", "macos-arm64"),
            ("Darwin", "x86_64", "", "15.0", "macos-x64"),
            ("Darwin", "arm64", "", "14.0", ""),
            ("FreeBSD", "amd64", "", "", ""),
        ]:
            with self.subTest(os=operating_system, arch=arch, libc=libc, macos=macos):
                result = self.run_prepare("--platform", MOCK_OS=operating_system,
                                          MOCK_ARCH=arch, MOCK_LIBC=libc, MOCK_MACOS=macos)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout.strip(), expected)

    def test_termux_platform_selection_precedes_glibc_detection(self):
        for marker in [{"TERMUX_VERSION": "0.118.3"},
                       {"PREFIX": "/data/data/com.termux/files/usr"}]:
            for arch, expected in [("aarch64", "termux-arm64"),
                                   ("x86_64", "termux-x64"), ("armv7l", "")]:
                with self.subTest(marker=marker, arch=arch):
                    self.log.write_text("")
                    result = self.run_prepare("--platform", MOCK_ARCH=arch, **marker)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(result.stdout.strip(), expected)
                    self.assertNotIn(["GNU_LIBC_VERSION"],
                                     [event["args"] for event in self.events("getconf")])

    def test_termux_32bit_or_unknown_userland_does_not_reuse_64bit_artifacts(self):
        for arch, platform in [("aarch64", "termux-arm64"), ("x86_64", "termux-x64")]:
            for word_size in ("32", "", "unknown"):
                with self.subTest(arch=arch, word_size=word_size):
                    self.log.write_text("")
                    env = {"TERMUX_VERSION": "0.118.3", "MOCK_ARCH": arch,
                           "MOCK_LONG_BIT": word_size}
                    result = self.run_prepare("--platform", **env)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(result.stdout.strip(), "")
                    result = self.run_prepare(
                        V_CI_PREBUILT=str(self.asset(f"{SHA}-{platform}")), **env,
                    )
                    self.assertNotEqual(result.returncode, 0)
                    self.assertEqual((self.repo / "v").read_bytes(), self.original)
                    self.assertEqual(self.events("make") + self.events("compiler"), [])

    def test_termux_prefix_requires_literal_package_name(self):
        result = self.run_prepare("--platform", MOCK_LIBC="bionic",
                                  PREFIX="/data/data/comXtermux/files/usr")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), "")


class SetupVSelectionTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(prefix="setup-v-selection-")
        self.addCleanup(temporary.cleanup)
        self.base = Path(temporary.name)
        self.artifacts = self.base / "artifacts"
        self.artifacts.mkdir()
        self.output = self.base / "output"
        action = (ROOT / ".github/actions/setup-v/action.yml").read_text(encoding="utf-8")
        step = action.split("    - name: Select the downloaded compiler\n", 1)[1]
        step = step.split("\n    - name: ", 1)[0]
        script = step.split("      run: |\n", 1)[1]
        self.script = "\n".join(line[8:] for line in script.splitlines())

    def select(self, **overrides):
        env = dict(os.environ, USE_PREBUILT="true", PREBUILT_REQUIRED="true",
                   DOWNLOAD_OUTCOME="skipped", COMPILER_SHA=SHA, RUN_SHA=SHA,
                   COMPILER_PLATFORM="linux-x64", RUNNER_OS="Linux",
                   ARTIFACT_DIRECTORY=str(self.artifacts), GITHUB_OUTPUT=str(self.output))
        env.update(overrides)
        return subprocess.run(["bash", "-c", self.script], env=env, cwd=self.base,
                              capture_output=True, text=True, timeout=10)

    def test_bootstrap_fallback_leaves_out_the_optimized_windows_build(self):
        action = (ROOT / ".github/actions/setup-v/action.yml").read_text(encoding="utf-8")
        step = action.split("    - name: Prepare optimized V (Windows)\n", 1)[1]
        self.assertIn("V_CI_BOOTSTRAP_FALLBACK: ${{ inputs.bootstrap-fallback == 'true' && '1' || '0' }}", step)
        # A prebuilt compiler is still installed, and jobs without the input still build one.
        guard = "        if ($env:V_CI_PREBUILT -or $env:V_CI_BOOTSTRAP_FALLBACK -ne '1') {\n"
        self.assertEqual(step.count("prepare_v.ps1"), 1)
        self.assertRegex(step, re.escape(guard) + r"          & [^\n]*prepare_v\.ps1")
        self.assertLess(step.index(r".\makev.bat"), step.index(guard))

    def test_pull_request_jobs_do_not_optimize_a_compiler_for_short_tests(self):
        # Optimizing it took 5 to 16 minutes, the tests that use it about one.
        for name in ("canvas_ci", "global_shadow_diagnostic_ci", "master_ci_regressions",
                     "os_mmap_ownership_ci", "portable_escape_rune_ci", "progress_signal_disposition_ci",
                     "windows_dll_argv_ci", "windows_gc_closure_voidptr_ci"):
            with self.subTest(workflow=name):
                source = (ROOT / f".github/workflows/{name}.yml").read_text(encoding="utf-8")
                setups = re.findall(r"^( *)(?:- )?uses: \./\.github/actions/setup-v\n((?:\1 .*\n)*)", source, re.M)
                self.assertTrue(setups)
                self.assertEqual(source.count("bootstrap-fallback: 'true'"), len(setups))
                self.assertNotIn("-prod -cc gcc self", source)

    def test_advanced_checkout_builds_its_own_compiler(self):
        old_sha = "f" * 40
        (self.artifacts / f"{old_sha}-linux-x64").touch()
        result = self.select(RUN_SHA=old_sha)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(self.output.read_text(), "path=\n")

    def test_same_checkout_requires_artifact(self):
        result = self.select(DOWNLOAD_OUTCOME="failure")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("there is no artifact", result.stdout + result.stderr)
        self.assertFalse(self.output.exists())

    def test_successful_download_requires_binary_and_checksum(self):
        (self.artifacts / f"{SHA}-linux-x64").touch()
        result = self.select(DOWNLOAD_OUTCOME="success")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("missing its binary or checksum", result.stdout + result.stderr)
        self.assertFalse(self.output.exists())

    def test_same_checkout_selects_matching_artifact(self):
        candidate = self.artifacts / f"{SHA}-linux-x64"
        candidate.touch()
        candidate.with_suffix(".sha256").touch()
        result = self.select(DOWNLOAD_OUTCOME="success")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(self.output.read_text(), f"path={candidate}\n")


if __name__ == "__main__":
    unittest.main()
