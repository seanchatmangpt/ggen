#!/usr/bin/env python3
"""secret_scan_unpushed.py - read-only: list credential-shaped ADDED lines in a repo's unpushed commits.

Prints the key name, the file, and only a 4-character prefix + length of the value - never the value
itself. A hit is a reason to look, not a verdict: test fixtures say "token" too.

Usage: secret_scan_unpushed.py REPO [REPO ...]
"""
from __future__ import annotations

import re
import subprocess
import sys

PAT = re.compile(r"""(api[_-]?key|secret|passw(?:or)?d|token|private[_-]?key|auth[_-]?key|client[_-]?secret)
                    ["' ]*[:=]["' ]*([A-Za-z0-9/+_.\-]{16,})""", re.I | re.X)


def scan(repo: str) -> None:
    p = subprocess.run(["git", "-C", repo, "log", "-p", "--no-color", "HEAD", "--not", "--remotes"],
                       capture_output=True, timeout=300)
    cur_file = ""
    hits = []
    for line in p.stdout.decode("utf-8", errors="replace").splitlines():
        if line.startswith("+++ b/"):
            cur_file = line[6:]
        elif line.startswith("+") and not line.startswith("+++"):
            for m in PAT.finditer(line):
                val = m.group(2)
                hits.append((cur_file, m.group(1).lower(), val[:4], len(val), "looks-like-var" if val.startswith(("$", "%", "{", "<")) else "literal"))
    print(f"{repo}: {len(hits)} credential-shaped added line(s)")
    seen = set()
    for f, k, pre, n, kind in hits:
        sig = (f, k, pre, n)
        if sig in seen:
            continue
        seen.add(sig)
        print(f"    {kind:15} {k:14} value prefix '{pre}…' len {n:<4} {f[:90]}")


if __name__ == "__main__":
    for r in sys.argv[1:]:
        scan(r)
