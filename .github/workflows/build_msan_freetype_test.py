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
    def download(self, failures=0, corrupt=False, cached=None, library="freetype", stalled=False):
        urls = {
            "libpq": "https://ftp.postgresql.org/pub/source/",
            "sqlite": "https://www.sqlite.org/2026/",
            "freetype": "https://download.savannah.gnu.org/releases/freetype/",
        }
        payload = b"MemorySanitizer source archive fixture"
        requests = []
        release = threading.Event()

        class Handler(BaseHTTPRequestHandler):
            def do_GET(self):
                requests.append(self.path)
                if stalled:
                    release.wait(6)
                    return
                if len(requests) <= failures:
                    self.close_connection = True
                    return
                self.send_response(200)
                self.end_headers()
                self.wfile.write(b"corrupt" if corrupt else payload)

            def log_message(self, *args):
                pass

        server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            source = Path(__file__).with_name(f"build_msan_{library}.sh").read_text()
            # Execute the real download/checksum stage with a local fixture.
            source = source.split("\ntar -x", 1)[0]
            source = re.sub(r"^checksum=[0-9a-f]{64}$", f"checksum={hashlib.sha256(payload).hexdigest()}",
                            source, flags=re.M)
            source = source.replace(urls[library], f"http://127.0.0.1:{server.server_port}/")
            with tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                recipe = root / f"build_msan_{library}.sh"
                recipe.write_text(source)
                helper = Path(__file__).with_name("fetch_msan_source.sh")
                (root / helper.name).write_bytes(helper.read_bytes())
                cache = root / "archives"
                archive = cache / library
                if cached is not None:
                    cache.mkdir()
                    archive.write_bytes(cached)
                env = dict(os.environ, MSAN_SOURCE_CACHE=str(cache))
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
                    env.update(PATH=f"{root}{os.pathsep}{env['PATH']}", REAL_TIMEOUT=system_timeout)
                result = subprocess.run(
                    ["bash", str(recipe), directory],
                    env=env,
                    capture_output=True, text=True, timeout=30,
                )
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

    def test_persistent_failure_is_reported(self):
        result, requests, archived = self.download(failures=10)
        self.assertEqual(result.returncode, 52, result.stderr)
        self.assertEqual(len(requests), 4)
        self.assertNotIn(": OK", result.stdout)
        self.assertIsNone(archived)

    def test_corrupt_archive_is_rejected(self):
        result, requests, archived = self.download(corrupt=True)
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
