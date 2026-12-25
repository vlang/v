"""Check target-only bootstrap execution and failures at the host/target handoffs."""

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / ".github/workflows/bootstrap_emulated.sh"

MOCK = r'''
import json
import os
from pathlib import Path
import shutil
import sys

tool = Path(sys.argv[0]).name
args = sys.argv[1:]
with open(os.environ["MOCK_LOG"], "a") as log:
    log.write(json.dumps({"tool": tool, "args": args,
                         "vflags": os.environ.get("VFLAGS")}) + "\n")
if tool == "uname":
    print(os.environ["MOCK_ARCH"])
elif tool == "git":
    print("0123456789abcdef0123456789abcdef01234567")
elif tool == "make":
    sys.exit(int(os.environ.get("MOCK_MAKE_STATUS", "0")))
elif tool.endswith("-gcc"):
    if args == ["-dumpmachine"]:
        print(os.environ.get("MOCK_MACHINE", tool.removesuffix("-gcc")))
    else:
        assert "int main(void)" in sys.stdin.read()
        status = int(os.environ.get("MOCK_CC_STATUS", "0"))
        if status:
            sys.exit(status)
        shutil.copyfile(os.environ["MOCK_COMPILER"], args[args.index("-o") + 1])
        Path(args[args.index("-o") + 1]).chmod(0o755)
elif tool in ("v1", "v"):
    if args == ["-version"]:
        sys.exit(int(os.environ.get("MOCK_VERSION_STATUS", "0")))
    assert tool == "v1", "Only the target snapshot generates the bootstrap C"
    status = int(os.environ.get("MOCK_GENERATE_STATUS", "0"))
    if status:
        sys.exit(status)
    project = Path(args[args.index("-generate-c-project") + 1])
    project.mkdir()
    (project / "generated").write_text("target bootstrap C")
else:
    raise AssertionError(tool)
'''


class EmulatedBootstrapTest(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory(prefix="v-emulated-bootstrap-")
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name) / "checkout with spaces"
        self.root.mkdir()
        self.bin = self.root / "bin"
        self.bin.mkdir()
        self.log = self.root / "calls.jsonl"
        self.compiler = self.root / "compiler"
        self.compiler.write_text(f"#!{sys.executable}\n" + MOCK)
        self.compiler.chmod(0o755)
        for tool in ("make", "git", "uname", "s390x-linux-gnu-gcc", "riscv64-linux-gnu-gcc"):
            shutil.copyfile(self.compiler, self.bin / tool)
            (self.bin / tool).chmod(0o755)
        self.env = dict(os.environ, PATH=str(self.bin) + os.pathsep + os.environ["PATH"],
                        TMPDIR=str(self.root), MOCK_LOG=str(self.log),
                        MOCK_COMPILER=str(self.compiler), MOCK_ARCH="s390x")
        for key in tuple(self.env):
            if key.startswith("MOCK_") and key not in (
                    "MOCK_LOG", "MOCK_COMPILER", "MOCK_ARCH"):
                del self.env[key]
        (self.root / "vc").mkdir()
        (self.root / "vc/v.c").write_text("int main(void) { return 0; }\n")
        (self.root / "cmd/tools").mkdir(parents=True)
        for name in ("vc_compat.sh", "vc_compat.awk"):
            shutil.copyfile(ROOT / "cmd/tools" / name, self.root / "cmd/tools" / name)

    def run_stage(self, stage, arch="s390x", **env):
        return subprocess.run(["sh", str(SCRIPT), stage, arch], cwd=self.root,
                              env=dict(self.env, **env), text=True, capture_output=True)

    def calls(self):
        return [json.loads(line) for line in self.log.read_text().splitlines()]

    def snapshot(self, arch="s390x"):
        result = self.run_stage("snapshot", arch)
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_snapshot_compiles_the_snapshot_for_each_target_without_executing_it(self):
        for arch in ("s390x", "riscv64"):
            with self.subTest(arch=arch):
                self.log.unlink(missing_ok=True)
                self.snapshot(arch)
                calls = self.calls()
                self.assertEqual([call["tool"] for call in calls],
                                 [f"{arch}-linux-gnu-gcc", "make", "git", f"{arch}-linux-gnu-gcc"])
                self.assertEqual(calls[1]["args"], ["--no-print-directory", "latest_vc"])
                self.assertEqual(calls[2]["args"], ["-C", "vc", "rev-parse", "HEAD"])
                flags = calls[-1]["args"]
                for flag in ("-DCUSTOM_DEFINE_v1_fallback", "-std=c99", "-lm", "-lpthread"):
                    self.assertIn(flag, flags)
                self.assertEqual("-latomic" in flags, arch == "riscv64")
                self.assertEqual("-mno-relax" in flags, arch == "riscv64")

    def test_wrong_cross_compiler_fails_before_fetching_sources(self):
        result = self.run_stage("snapshot", MOCK_MACHINE="x86_64-linux-gnu")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(len(self.calls()), 1)
        self.assertFalse((self.root / "v1").exists())

    def test_snapshot_source_and_compilation_failures_stop_the_build(self):
        for key in ("MOCK_MAKE_STATUS", "MOCK_CC_STATUS"):
            with self.subTest(key=key):
                result = self.run_stage("snapshot", **{key: "31"})
                self.assertEqual(result.returncode, 31, result.stderr)
                self.assertFalse((self.root / "v1").exists())

    def test_target_stages_reject_the_host_before_mutating_files(self):
        for stage in ("generate", "install"):
            with self.subTest(stage=stage):
                self.log.unlink(missing_ok=True)
                result = self.run_stage(stage, MOCK_ARCH="x86_64")
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual([call["tool"] for call in self.calls()], ["uname"])
                self.assertFalse((self.root / "v").exists())

    def test_target_generation_exports_link_flags_and_clears_inherited_compiler_flags(self):
        for arch in ("s390x", "riscv64"):
            with self.subTest(arch=arch):
                self.snapshot(arch)
                self.log.unlink()
                result = self.run_stage("generate", arch, MOCK_ARCH=arch, VFLAGS="-cc cc -prod")
                self.assertEqual(result.returncode, 0, result.stderr)
                calls = self.calls()
                self.assertEqual([call["tool"] for call in calls], ["uname", "make", "v1", "v1"])
                self.assertEqual(calls[1]["args"], ["--no-print-directory", "latest_tcc"])
                self.assertEqual(calls[2]["args"], ["-version"])
                args = calls[-1]["args"]
                self.assertEqual(args[:4], ["-gc", "none", "-cc", "gcc"])
                self.assertNotIn("-no-parallel", args)
                self.assertIn("-glibc", args)
                self.assertIsNone(calls[-1]["vflags"])
                self.assertEqual("-latomic" in args, arch == "riscv64")
                self.assertEqual("-no-retry-compilation" in args, arch == "riscv64")
                self.assertEqual(args[-1], "cmd/v")
                self.assertTrue((self.root / "vbootstrap.project/generated").exists())
                self.assertFalse((self.root / "v").exists())
                shutil.rmtree(self.root / "vbootstrap.project")

    def test_native_dependency_or_execution_failure_prevents_generation(self):
        self.snapshot()
        for key in ("MOCK_MAKE_STATUS", "MOCK_VERSION_STATUS", "MOCK_GENERATE_STATUS"):
            with self.subTest(key=key):
                result = self.run_stage("generate", **{key: "37"})
                self.assertEqual(result.returncode, 37, result.stderr)
                self.assertFalse((self.root / "vbootstrap.project").exists())

    def test_install_requires_the_host_output_to_run_on_the_target(self):
        self.snapshot()
        result = self.run_stage("install")
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse((self.root / "v").exists())
        project = self.root / "vbootstrap.project"
        project.mkdir()
        shutil.copyfile(self.compiler, project / "v")
        result = self.run_stage("install", MOCK_VERSION_STATUS="41")
        self.assertEqual(result.returncode, 41, result.stderr)
        self.assertTrue((self.root / "v1").exists())
        self.assertTrue(project.exists())
        result = self.run_stage("install")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(os.access(self.root / "v", os.X_OK))
        self.assertFalse((self.root / "v1").exists())
        self.assertFalse(project.exists())


if __name__ == "__main__":
    unittest.main()
