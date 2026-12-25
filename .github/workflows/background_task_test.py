"""Check that background CI tasks report their output and every kind of failure."""

import os
from pathlib import Path
import signal
import subprocess
import tempfile
import time
import unittest


SCRIPT = Path(__file__).resolve().parent / "background_task.sh"


class BackgroundTaskTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(prefix="v background task ")
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.env = dict(os.environ, RUNNER_TEMP=str(self.root))

    def run_script(self, *args):
        return subprocess.run(["sh", str(SCRIPT), *args], cwd=self.root, env=self.env,
                              text=True, capture_output=True, timeout=300)

    def start(self, name, command):
        result = self.run_script("start", name, "sh", "-c", command, "task", "two words")
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_start_returns_while_the_task_runs(self):
        # The task can only finish after `start` returned, as its output pipes would block.
        self.start("held", 'until [ -f go ]; do sleep 0.1; done; echo "out $1"; echo err >&2')
        self.assertFalse((self.root / "background-task-held/status").exists())
        (self.root / "go").touch()
        result = self.run_script("wait", "held")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "out two words\nerr\n")

    def test_wait_returns_the_status_of_each_task(self):
        self.start("bad", "echo broken; exit 37")
        self.start("good", "true")
        result = self.run_script("wait", "bad")
        self.assertEqual((result.returncode, result.stdout), (37, "broken\n"))
        self.assertEqual(self.run_script("wait", "good").returncode, 0)

    def test_wait_fails_for_a_killed_or_missing_task(self):
        self.start("killed", "echo begun; exec sleep 300")
        log = self.root / "background-task-killed/log"
        deadline = time.monotonic() + 200
        while not (log.exists() and log.read_text()) and time.monotonic() < deadline:
            time.sleep(0.05)
        pid = int((self.root / "background-task-killed/pid").read_text())
        children = subprocess.run(["pgrep", "-P", str(pid)], text=True, capture_output=True)
        os.kill(pid, signal.SIGKILL)
        for child in children.stdout.split():
            os.kill(int(child), signal.SIGKILL)
        result = self.run_script("wait", "killed")
        self.assertEqual((result.returncode, result.stdout), (1, "begun\n"))
        self.assertNotEqual(self.run_script("wait", "missing").returncode, 0)

    def test_invalid_use_is_rejected(self):
        self.start("once", "true")
        self.assertNotEqual(self.run_script("start", "once", "true").returncode, 0)
        for args in ((), ("start", "name"), ("start", "../name", "true"), ("wait", "once", "more"), ("stop", "once")):
            with self.subTest(args=args):
                self.assertEqual(self.run_script(*args).returncode, 2)


if __name__ == "__main__":
    unittest.main()
