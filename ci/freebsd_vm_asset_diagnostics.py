#!/usr/bin/env python3
"""Probe the public release assets used by the pinned FreeBSD VM action."""

import http.client
import re
import urllib.error
import urllib.parse
import urllib.request

# cross-platform-actions/action v1.7.0, FreeBSD 15.1, x86-64, Linux host.
# Keep these in sync with the VM action pin in .github/workflows/freebsd_ci.yml.
ASSETS = (
    "https://github.com/cross-platform-actions/freebsd-builder/releases/download/v0.17.0/freebsd-15.1-x86-64.qcow2",
    "https://github.com/cross-platform-actions/resources/releases/download/v2.0.0/qemu-system-x86_64-linux.tar",
    "https://github.com/cross-platform-actions/resources/releases/download/v2.0.0/resources-linux.tar",
)


def report_response(url, status, headers):
    # Never print Location, full redirected URLs, response bodies or exceptions:
    # GitHub's release redirects can contain signed credentials in their query.
    host = urllib.parse.urlsplit(url).hostname or "unknown"
    if not re.fullmatch(r"[a-zA-Z0-9.-]+", host):
        host = "unknown"
    fields = [f"{host}: HTTP {status}"]
    for name in (
        "x-github-request-id",
        "x-ms-request-id",
        "x-request-id",
        "x-ratelimit-remaining",
        "x-ratelimit-reset",
        "retry-after",
    ):
        value = headers.get(name, "") if headers else ""
        if re.fullmatch(r"[a-zA-Z0-9:._-]{1,128}", value):
            fields.append(f"{name}={value}")
    print(" ".join(fields), flush=True)


class ReportRedirects(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        report_response(req.full_url, code, headers)
        return super().redirect_request(req, fp, code, msg, headers, newurl)


def probe(opener, url):
    print(f"Probing {url}", flush=True)
    # Use an anonymous GET rather than HEAD; request one byte and close without
    # reading the body even if the server ignores Range. No retries or tokens.
    request = urllib.request.Request(
        url, headers={"Range": "bytes=0-0", "User-Agent": "vlang-freebsd-asset-diagnostics"}
    )
    try:
        with opener.open(request, timeout=10) as response:
            report_response(response.geturl(), response.status, response.headers)
    except urllib.error.HTTPError as error:
        with error:
            report_response(error.geturl(), error.code, error.headers)
    except (OSError, ValueError, http.client.HTTPException) as error:
        print(f"Probe failed: {type(error).__name__}", flush=True)


def main():
    print("Anonymous ranged GET probes after VM setup failure; these may not reproduce a transient 403.")
    opener = urllib.request.build_opener(ReportRedirects())
    for url in ASSETS:
        probe(opener, url)


if __name__ == "__main__":
    main()
