#!/usr/bin/env python3
"""filter_unpushed.py - a pushable copy of a repo's remote-less commits with named paths removed.

Built for open-ontologies on 2026-12-07: 11 commits existed on no remote, one carried a 155.4 MB
blob (over GitHub's limit) and eight carried `.ggen/keys/signing.key` in their trees. Neither the
push nor the local branch could hold them as written.

Plumbing only, on the repo's own object database (the wasm4pm s4-mk1 precedent): each remote-less
commit is re-created with `commit-tree` over its own tree minus the dropped paths, with its original
message, author and dates. No existing ref moves, the working tree is not read, nothing is rebased.
The result is ONE new ref. Commits that no longer change anything are kept (their message is part
of the record). Signatures on signed commits are not carried over.

  range   commits reachable from HEAD and from no remote-tracking ref (`HEAD --not --remotes`),
          or everything when the repo has no remote refs
  proof   commit count equal; every original message, author and date preserved in order; no dropped
          path in any new tree; no blob over --max-mib reachable from the new ref but not from the
          range's parents; `git diff --stat HEAD <new>` lists only the dropped paths

Usage: filter_unpushed.py --repo /path --ref refs/heads/preserve/DATE-filtered --drop PATH [--drop PATH]
       [--max-mib 100] [--dry-run]
Exit 0 the ref is written and proven · 1 any proof failed (the ref is then not left behind) ·
2 nothing to do or unreadable repo.
"""
from __future__ import annotations

import argparse
import os
import re
import subprocess
import sys
from pathlib import Path


def git(repo: str, *args: str, env: dict | None = None, timeout: int = 900) -> tuple[int, str]:
    p = subprocess.run(["git", "-C", repo, *args], capture_output=True, text=True, timeout=timeout,
                       errors="replace", env={**os.environ, **(env or {})})
    return p.returncode, p.stdout


def raw_message(repo: str, c: str) -> bytes:
    """The commit's message exactly as stored. `log --format=%B` adds a terminator newline, and
    feeding that back through commit-tree gave every rewrite one newline too many."""
    p = subprocess.run(["git", "-C", repo, "cat-file", "commit", c], capture_output=True, timeout=900)
    return p.stdout.partition(b"\n\n")[2]


def commit_tree(repo: str, tree: str, parents: list[str], env: dict, message: bytes) -> str:
    args = ["git", "-C", repo, "commit-tree", tree, *[x for par in parents for x in ("-p", par)]]
    p = subprocess.run(args, capture_output=True, input=message, env={**os.environ, **env}, timeout=900)
    return p.stdout.decode().strip()


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--repo", required=True)
    ap.add_argument("--ref", required=True, help="the ONE ref this script creates, e.g. refs/heads/preserve/x")
    ap.add_argument("--drop", action="append", default=[])
    ap.add_argument("--max-mib", type=float, default=100.0)
    ap.add_argument("--dry-run", action="store_true")
    a = ap.parse_args(argv)
    repo = a.repo
    if not a.ref.startswith("refs/heads/preserve/"):
        print("REFUSED: --ref must be a preserve branch (refs/heads/preserve/...); no existing branch is rewritten")
        return 2
    rc, head = git(repo, "rev-parse", "HEAD")
    if rc != 0 or not head.strip():
        print("REFUSED: no HEAD")
        return 2
    head = head.strip()
    rc, existing = git(repo, "rev-parse", "--verify", "--quiet", a.ref)
    if rc == 0:
        print(f"REFUSED: {a.ref} already exists at {existing.strip()[:10]} - remove it deliberately first")
        return 2
    rc, remotes = git(repo, "for-each-ref", "--format=%(refname)", "refs/remotes")
    has_remote_refs = bool(remotes.strip())
    rng = ["HEAD", "--not", "--remotes"] if has_remote_refs else ["HEAD"]
    rc, out = git(repo, "rev-list", "--reverse", "--topo-order", *rng)
    commits = [c for c in out.split() if c]
    if not commits:
        print("ON-REMOTE: nothing to filter")
        return 2
    bad = [p for p in a.drop if p.startswith("/") or ".." in p]
    if bad:
        print(f"REFUSED: paths must be repo-relative: {bad}")
        return 2

    mapping: dict[str, str] = {}
    import tempfile
    with tempfile.TemporaryDirectory(prefix="filter-unpushed-") as td:
        env = {"GIT_INDEX_FILE": str(Path(td) / "idx")}
        for c in commits:
            rc, meta = git(repo, "log", "-1", "--format=%an%x00%ae%x00%aI%x00%cn%x00%ce%x00%cI", c)
            an, ae, ad, cn, ce, cd = meta.rstrip("\n").split("\x00")
            rc, parents = git(repo, "log", "-1", "--format=%P", c)
            plines = parents.split()
            rc, _ = git(repo, "read-tree", c + "^{tree}", env=env)
            if rc != 0:
                print(f"REFUSED: read-tree failed for {c[:10]}")
                return 1
            for path in a.drop:
                git(repo, "update-index", "--force-remove", "--", path, env=env)
            rc, new_tree = git(repo, "write-tree", env=env)
            if rc != 0:
                print(f"REFUSED: write-tree failed for {c[:10]}")
                return 1
            new_parents = [mapping.get(p, p) for p in plines]
            cenv = {"GIT_AUTHOR_NAME": an, "GIT_AUTHOR_EMAIL": ae, "GIT_AUTHOR_DATE": ad,
                    "GIT_COMMITTER_NAME": cn, "GIT_COMMITTER_EMAIL": ce, "GIT_COMMITTER_DATE": cd}
            new_c = commit_tree(repo, new_tree.strip(), new_parents, cenv, raw_message(repo, c))
            if not re.fullmatch(r"[0-9a-f]{40}", new_c):
                print(f"REFUSED: commit-tree failed for {c[:10]}: {new_c[:120]}")
                return 1
            mapping[c] = new_c
    tip = mapping[commits[-1]]

    # ---- proofs
    problems = []
    rc, out = git(repo, "rev-list", "--reverse", "--topo-order", *([tip, "--not", "--remotes"] if has_remote_refs else [tip]))
    new_commits = [c for c in out.split() if c]
    if len(new_commits) != len(commits):
        problems.append(f"commit count {len(new_commits)} != {len(commits)}")
    for old, new in zip(commits, [mapping[c] for c in commits]):
        fmt = "--format=%an%x00%ae%x00%aI%x00%cn%x00%ce%x00%cI"
        rc, m_old = git(repo, "log", "-1", fmt, old)
        rc, m_new = git(repo, "log", "-1", fmt, new)
        if m_old != m_new or raw_message(repo, old) != raw_message(repo, new):
            problems.append(f"metadata/message changed for {old[:10]} -> {new[:10]}")
        rc, files = git(repo, "ls-tree", "-r", "--name-only", new)
        names = set(files.splitlines())
        for path in a.drop:
            if path in names:
                problems.append(f"{path} still in tree of {new[:10]}")
    # Objects reachable from the new tip and from no remote: these are what a push would upload.
    rc, objs = git(repo, "rev-list", "--objects", tip, *(["--not", "--remotes"] if has_remote_refs else []))
    ids = [line.split(" ", 1)[0] for line in objs.splitlines() if line.strip()]
    biggest = 0
    big_path = ""
    if ids:
        sizes = subprocess.run(["git", "-C", repo, "cat-file", "--batch-check=%(objecttype) %(objectsize) %(rest)"],
                               capture_output=True, text=True, errors="replace", input="\n".join(ids) + "\n",
                               timeout=900).stdout
        for line in sizes.splitlines():
            parts = line.split(" ", 2)
            if len(parts) >= 2 and parts[0] == "blob":
                n = int(parts[1])
                if n > biggest:
                    biggest, big_path = n, parts[2] if len(parts) > 2 else ""
    if biggest > a.max_mib * 1048576:
        problems.append(f"blob {biggest / 1048576:.1f} MiB over {a.max_mib} MiB: {big_path}")
    rc, stat = git(repo, "diff", "--name-status", "HEAD", tip)
    changed = [l.split("\t")[-1] for l in stat.splitlines() if l.strip()]
    outside = [p for p in changed if p not in a.drop]
    if outside:
        problems.append(f"final tree differs from HEAD outside the dropped paths: {outside[:5]}")

    print(f"range: {len(commits)} remote-less commits; new tip {tip[:10]}; largest new-reachable blob "
          f"{biggest / 1048576:.1f} MiB ({big_path})")
    for old in commits:
        print(f"  {old[:10]} -> {mapping[old][:10]}  {git(repo, 'log', '-1', '--format=%s', old)[1].strip()[:80]}")
    print("HEAD vs new tip: " + "; ".join(f"{l}" for l in stat.splitlines() if l.strip()))
    if problems:
        for p in problems:
            print("PROOF-FAILED:", p)
        return 1
    if a.dry_run:
        print("DRY-RUN: all proofs passed; ref not written")
        return 0
    rc, _ = git(repo, "update-ref", a.ref, tip)
    if rc != 0:
        print("REFUSED: update-ref failed")
        return 1
    print(f"PASS: wrote {a.ref} -> {tip[:10]}; no existing ref moved")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
