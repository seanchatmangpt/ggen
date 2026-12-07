#!/usr/bin/env python3
"""preserve_targets.py - read-only: which repos hold commits that exist on no remote?

The 2026-12-06 sweep committed dirty trees and pushed what it committed. A clean tree whose local
commits were never pushed got no push from it - and those commits exist on one disk. This census
lists them: for every known repo, how many commits are reachable from HEAD but from no remote-tracking
ref, who owns the remote, and how yesterday's receipt classified it. Nothing is written to any repo.

Usage: preserve_targets.py --repos /tmp/all-known-repos.txt --receipt /tmp/final-receipt.tsv --out TSV
"""
from __future__ import annotations

import argparse
import csv
import re
import subprocess
import sys
from pathlib import Path

USER_ACCOUNT_RE = re.compile(r"github\.com[:/]([A-Za-z0-9_.-]+)/", re.I)


def git(repo: str, *args: str, timeout: int = 60) -> tuple[int, str]:
    try:
        p = subprocess.run(["git", "-C", repo, *args], capture_output=True, text=True, timeout=timeout)
        return p.returncode, p.stdout.strip()
    except (subprocess.TimeoutExpired, OSError):
        return 124, ""


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--repos", required=True)
    ap.add_argument("--receipt", required=True)
    ap.add_argument("--out", required=True)
    a = ap.parse_args(argv)
    last: dict[str, list[str]] = {}
    for row in csv.reader(open(a.receipt), delimiter="\t"):
        if row and row[0].startswith("/"):
            last[row[0]] = row
    accounts: dict[str, int] = {}
    rows = []
    for line in Path(a.repos).read_text().splitlines():
        repo = line.strip()
        if not repo or repo.startswith("#") or not Path(repo, ".git").exists():
            continue
        rec = last.get(repo, ["", "-", "NOT-IN-RECEIPT", "-", "-", "-"])
        rc, url = git(repo, "remote", "get-url", "origin")
        m = USER_ACCOUNT_RE.search(url) if rc == 0 else None
        owner = m.group(1).lower() if m else ("local:" + url[:40] if url else "")
        rc, head = git(repo, "rev-parse", "HEAD")
        if rc != 0:
            rows.append([repo, "NO-COMMITS", "", "", "", "", "", rec[2], "", ""])
            continue
        rc, remotes = git(repo, "branch", "-r", "--contains", "HEAD")
        n_remote_containing = len([x for x in remotes.splitlines() if x.strip() and "->" not in x])
        rc, unpushed = git(repo, "rev-list", "--count", "HEAD", "--not", "--remotes")
        unpushed_n = int(unpushed) if rc == 0 and unpushed.isdigit() else -1
        rc, branch = git(repo, "symbolic-ref", "-q", "--short", "HEAD")
        rc, dirty = git(repo, "status", "--porcelain")
        dirty_n = len([x for x in dirty.splitlines() if x.strip()])
        if owner:
            accounts[owner] = accounts.get(owner, 0) + 1
        rows.append([repo, branch or "(detached)", head[:10], str(unpushed_n), str(n_remote_containing),
                     str(dirty_n), rec[2], owner, url[:90], rec[4]])
    with open(a.out, "w") as f:
        for r in rows:
            f.write("\t".join(r) + "\n")
    print("remote owners:", sorted(accounts.items(), key=lambda kv: -kv[1])[:12])
    cand = [r for r in rows if r[3] not in ("-1", "0") and r[6] not in ("SKIPPED", "OWNED-ELSEWHERE", "COMMITTED_LOCAL_ORPHAN")]
    print(f"repos scanned {len(rows)}; with commits on no remote (not SKIPPED/orphan/owned-elsewhere): {len(cand)}")
    for r in sorted(cand, key=lambda r: -int(r[3])):
        print(f"  {r[3]:>5} {r[1]:34} {r[6]:20} {r[7]:22} dirty={r[5]:<5} {r[0]}")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
