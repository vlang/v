#!/usr/bin/env python3
"""Check MemorySanitizer source archive downloads without building the libraries."""
import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import threading
import unittest


class MemorySanitizerSourceDownloadTests(unittest.TestCase):
    def download(self, failures=0, corrupt=False, cached=None, library="freetype", stalled=False,
                 resume_behavior=None, expected_mirrors=None):
        urls = {
            "libpq": "https://ftp.postgresql.org/pub/source/",
            "sqlite": "https://www.sqlite.org/2026/",
            "freetype": "https://download.savannah.gnu.org/releases/freetype/",
        }
        payload = b"MemorySanitizer source archive fixture"
        prefix_size = 1 if resume_behavior in ("idle", "trickle") else 12
        requests = []
        mirrors = []
        release = threading.Event()

        class Handler(BaseHTTPRequestHandler):
            def do_GET(self):
                offset = self.headers.get("Range")
                requests.append(offset)
                mirrors.append("alternate" if self.path.startswith("/alternate/") else "primary")
                if stalled:
                    release.wait(6)
                    return
                if len(requests) <= failures:
                    self.close_connection = True
                    return
                if resume_behavior == "complete-before-error":
                    if len(requests) == 1:
                        self.send_response(200)
                        self.send_header("Content-Length", str(len(payload) + 1))
                        self.end_headers()
                        self.wfile.write(payload)
                    self.close_connection = True
                    return
                if resume_behavior and len(requests) == 1:
                    self.send_response(200)
                    self.send_header("Content-Length", str(len(payload)))
                    self.end_headers()
                    prefix = payload[:prefix_size]
                    self.wfile.write(b"!" + prefix[1:] if resume_behavior == "corrupt-prefix" else prefix)
                    if resume_behavior == "idle":
                        self.wfile.flush()
                        release.wait(12)
                    elif resume_behavior == "trickle":
                        try:
                            for byte in payload[prefix_size:]:
                                if release.wait(0.2):
                                    break
                                self.wfile.write(bytes([byte]))
                        except (BrokenPipeError, ConnectionResetError):
                            pass
                    self.close_connection = True
                    return
                if offset and resume_behavior == "reject-range":
                    self.send_response(416)
                    self.send_header("Content-Range", f"bytes */{len(payload)}")
                    self.end_headers()
                    return
                if offset and resume_behavior != "ignore-range":
                    start = int(offset.removeprefix("bytes=").split("-")[0])
                    self.send_response(206)
                    self.send_header("Content-Range", f"bytes {start}-{len(payload) - 1}/{len(payload)}")
                    self.send_header("Content-Length", str(len(payload) - start))
                    self.end_headers()
                    self.wfile.write(payload[start:])
                    return
                self.send_response(200)
                self.end_headers()
                self.wfile.write(b"corrupt" if corrupt else payload)

            def log_message(self, *args):
                pass

        server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        thread = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.01}, daemon=True)
        thread.start()
        try:
            source = Path(__file__).with_name(f"build_msan_{library}.sh").read_text()
            # Execute the real download/checksum stage with a local fixture.
            source = source.split("\ntar -x", 1)[0]
            source = re.sub(r"^checksum=[0-9a-f]{64}$", f"checksum={hashlib.sha256(payload).hexdigest()}",
                            source, flags=re.M)
            origin = f"http://127.0.0.1:{server.server_port}"
            source = source.replace(urls[library], f"{origin}/primary/")
            source = source.replace("https://downloads.sourceforge.net/project/freetype/freetype2/",
                                    f"{origin}/alternate/")
            with tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                recipe = root / f"build_msan_{library}.sh"
                recipe.write_text(source)
                helper = Path(__file__).with_name("fetch_msan_source.sh")
                helper_source = helper.read_text()
                if resume_behavior in ("idle", "trickle"):
                    # Exercise curl's low-speed timeout without waiting for the production limit.
                    timeout_option = "--speed-time 15"
                    self.assertIn(timeout_option, helper_source)
                    helper_source = helper_source.replace(timeout_option, "--speed-time 1")
                (root / helper.name).write_text(helper_source)
                cache = root / "archives"
                archive = cache / library
                if cached is not None:
                    cache.mkdir()
                    archive.write_bytes(cached)
                # Keep checking the retry delays without waiting for each one.
                delays = root / "retry_delays"
                delays.touch()
                sleep = root / "sleep"
                sleep.write_text('#!/bin/sh\nprintf "%s\\n" "$@" >> "$RETRY_DELAYS"\n')
                sleep.chmod(0o755)
                env = dict(os.environ, MSAN_SOURCE_CACHE=str(cache), RETRY_DELAYS=str(delays),
                           PATH=f"{root}{os.pathsep}{os.environ['PATH']}")
                if stalled:
                    # Shorten the deadline while exercising the real timeout and a stalled transfer.
                    timeout = root / "timeout"
                    timeout.write_text(
                        '#!/bin/sh\n'
                        '[ "$1" = --kill-after=5s ] && [ "$2" = 3m ] || exit 90\n'
                        'shift 2\nexec "$REAL_TIMEOUT" --kill-after=1s 2s "$@"\n'
                    )
                    timeout.chmod(0o755)
                    system_timeout = shutil.which("timeout")
                    self.assertIsNotNone(system_timeout)
                    env["REAL_TIMEOUT"] = system_timeout
                result = subprocess.run(
                    ["bash", str(recipe), directory],
                    env=env,
                    capture_output=True, text=True, timeout=30,
                )
                self.assertEqual(delays.read_text().splitlines(), ["1"] * max(0, len(requests) - 1))
                if expected_mirrors is not None:
                    self.assertEqual(mirrors, expected_mirrors)
                return result, requests, archive.read_bytes() if archive.is_file() else None
        finally:
            release.set()
            server.shutdown()
            server.server_close()
            thread.join()

    def test_empty_replies_are_retried(self):
        result, requests, archived = self.download(failures=2)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len(requests), 3)
        self.assertIn(": OK", result.stdout)
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_freetype_resumes_on_the_alternate_download(self):
        result, requests, archived = self.download(
            resume_behavior="resume", expected_mirrors=["primary", "alternate"])
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(requests, [None, "bytes=12-"])
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_freetype_switches_away_from_a_trickling_mirror(self):
        result, requests, archived = self.download(
            resume_behavior="trickle", expected_mirrors=["primary", "alternate"])
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("Operation too slow", result.stderr)
        self.assertIsNone(requests[0])
        self.assertRegex(requests[1], r"^bytes=[1-9][0-9]*-$")
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_freetype_retries_the_alternate_without_a_rejected_range(self):
        result, requests, archived = self.download(
            resume_behavior="reject-range", expected_mirrors=["primary", "alternate", "alternate"])
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(requests, [None, "bytes=12-", None])
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_sqlite_and_libpq_retry_empty_replies(self):
        for library in ("sqlite", "libpq"):
            with self.subTest(library=library):
                result, requests, archived = self.download(failures=1, library=library)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(len(requests), 2)
                self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_stalled_download_reaches_deadline(self):
        result, requests, archived = self.download(library="libpq", stalled=True)
        self.assertEqual(result.returncode, 124, result.stderr)
        self.assertEqual(len(requests), 1)
        self.assertIsNone(archived)

    def test_interrupted_download_resumes(self):
        result, requests, archived = self.download(library="libpq", resume_behavior="resume")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(requests, [None, "bytes=12-"])
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_idle_download_resumes(self):
        result, requests, archived = self.download(library="libpq", resume_behavior="idle")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("curl: (28)", result.stderr)
        self.assertEqual(requests, [None, "bytes=1-"])
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_interrupted_download_keeps_a_checksum_verified_archive(self):
        result, requests, archived = self.download(resume_behavior="complete-before-error")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(requests, [None])
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_unsuccessful_resume_restarts_the_download(self):
        for behavior in ("ignore-range", "reject-range", "corrupt-prefix"):
            with self.subTest(behavior=behavior):
                result, requests, archived = self.download(resume_behavior=behavior)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(requests, [None, "bytes=12-", None])
                self.assertEqual(archived, b"MemorySanitizer source archive fixture")

    def test_persistent_failure_is_reported(self):
        result, requests, archived = self.download(
            failures=10, expected_mirrors=["primary", "alternate", "primary", "alternate"])
        self.assertEqual(result.returncode, 52, result.stderr)
        self.assertEqual(len(requests), 4)
        self.assertNotIn(": OK", result.stdout)
        self.assertIsNone(archived)

    def test_corrupt_archive_is_rejected(self):
        result, requests, archived = self.download(
            corrupt=True, expected_mirrors=["primary", "alternate", "primary", "alternate"])
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(len(requests), 4)
        self.assertIn("FAILED", result.stdout)
        self.assertIsNone(archived)

    def test_corrupt_archive_without_a_mirror_fails_immediately(self):
        result, requests, archived = self.download(corrupt=True, library="libpq")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(len(requests), 1)
        self.assertIn("FAILED", result.stdout)
        self.assertIsNone(archived)

    def test_matching_archive_skips_the_download(self):
        payload = b"MemorySanitizer source archive fixture"
        result, requests, archived = self.download(cached=payload)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(requests, [])
        self.assertIn("Using cached source archive for freetype", result.stdout)
        self.assertEqual(archived, payload)

    def test_corrupt_cached_archive_is_replaced(self):
        result, requests, archived = self.download(cached=b"stale source")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len(requests), 1)
        self.assertEqual(archived, b"MemorySanitizer source archive fixture")


if __name__ == "__main__":
    unittest.main()
