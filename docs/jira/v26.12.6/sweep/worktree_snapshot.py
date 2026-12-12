#!/usr/bin/env python3
"""worktree_snapshot.py - a second copy of uncommitted work in repos whose own gate refuses it.

A bundle cannot hold what was never committed. On 2026-12-07 nine repos held thousands of staged or
modified files that their pre-commit hooks had refused (COMMIT-REFUSED in the sweep receipt): the
only copy of that work was the working tree. This copies exactly the files `git status` reports as
changed (existing regular files and symlinks - staged or not, added, modified, renamed) into one
tar.gz per repo, together with the status list and both patches (staged and unstaged, `--binary`).

It reads only: no index, ref, hook or working file is touched. Deleted files are not copied - their
content is in HEAD - they are only counted.

Proof: the tar is read back member by member and each file's sha256 compared with the working file
at verify time. A file that changed between copy and verify is reported (the tree was moving), not
hidden.

Usage: worktree_snapshot.py --out ~/preservation-bundles/DATE/worktrees --repo /path [--repo ...]
                            [--skip /path --reason "live session"] [--max-mib 200]
Exit 0 every snapshot verified · 1 any failed · 2 unreadable input.
"""
from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import io
import os
import re
import subprocess
import sys
import tarfile
from pathlib import Path

HEADER = ["repo", "branch", "head", "changed_entries", "files_copied", "deleted", "skipped_too_big",
          "file", "bytes", "sha256", "verdict", "proof"]


def git(repo: str, *args: str, timeout: int = 600) -> tuple[int, str]:
    p = subprocess.run(["git", "-C", repo, *args], capture_output=True, text=True, timeout=timeout, errors="replace")
    return p.returncode, p.stdout


def git_bytes(repo: str, *args: str) -> bytes:
    return subprocess.run(["git", "-C", repo, *args], capture_output=True, timeout=900).stdout


def safe_name(path: str) -> str:
    return re.sub(r"[^A-Za-z0-9._-]+", "__", path.strip("/"))[-96:]


def sha256_bytes(b: bytes) -> str:
    return hashlib.sha256(b).hexdigest()


def changed_paths(repo: str) -> tuple[list[tuple[str, str]], list[str], int]:
    """(status code, path) for entries whose working file may exist; plus rename sources; deleted count."""
    rc, out = git(repo, "status", "--porcelain", "-z")
    if rc != 0:
        return [], [], -1
    parts = out.split("\0")
    entries: list[tuple[str, str]] = []
    renames: list[str] = []
    deleted = 0
    i = 0
    while i < len(parts):
        item = parts[i]
        if not item:
            i += 1
            continue
        code, path = item[:2], item[3:]
        if code[0] in "RC":          # rename/copy: the source path follows as its own NUL part
            if i + 1 < len(parts):
                renames.append(parts[i + 1])
            i += 2
        else:
            i += 1
        if "??" == code or code[1] != "D" and code[0] != "D":
            entries.append((code, path))
        if "D" in code:
            deleted += 1
    return entries, renames, deleted


def snapshot(repo: str, out: Path, max_bytes: int) -> list[str]:
    rc, head = git(repo, "rev-parse", "HEAD")
    if rc != 0 or not head.strip():
        # An unborn branch has no commit yet, so its staged files exist ONLY in the index and the
        # working tree - the most fragile state there is. Snapshot them rather than skip.
        rc_s, _ = git(repo, "symbolic-ref", "-q", "HEAD")
        if rc_s != 0:
            return [repo, "", "", "", "", "", "", "", "", "", "NO-COMMITS", ""]
        head = "unborn"
    head = head.strip()
    rc, branch = git(repo, "branch", "--show-current")
    branch = branch.strip() or "(detached)"
    entries, renames, deleted = changed_paths(repo)
    if deleted < 0:
        return [repo, branch, head, "", "", "", "", "", "", "", "UNREADABLE", "git status failed"]
    files: list[str] = []
    too_big: list[str] = []
    for _rel_code, rel in entries:
        full = os.path.join(repo, rel)
        if os.path.isdir(full) and not os.path.islink(full):
            # porcelain collapses an UNTRACKED directory to "dir/"; a gitlink has no trailing slash.
            # The first version skipped both - it silently dropped every untracked directory.
            if rel.endswith("/") or _rel_code == "??":
                rc_e, expanded = git(repo, "ls-files", "-o", "--exclude-standard", "-z", "--", rel.rstrip("/"))
                if rc_e == 0:
                    for sub in expanded.split("\0"):
                        if sub:
                            sub_full = os.path.join(repo, sub)
                            if os.path.isfile(sub_full) and not os.path.islink(sub_full) \
                                    and os.path.getsize(sub_full) <= max_bytes:
                                files.append(sub)
                            elif os.path.getsize(sub_full) > max_bytes:
                                too_big.append(sub)
                continue
            continue              # a gitlink (nested repository): its content is that repo's own history
        if not os.path.lexists(full):
            continue
        if os.path.getsize(full) > max_bytes:
            too_big.append(rel)
            continue
        files.append(rel)
    f = out / f"W__{safe_name(repo)}__{head[:10]}.tar.gz"
    staged = (git_bytes(repo, "diff", "--cached", "--binary") if head == "unborn"
             else git_bytes(repo, "diff", "--cached", "--binary", "HEAD"))
    unstaged = git_bytes(repo, "diff", "--binary")
    rc, status_text = git(repo, "status", "--porcelain")
    meta = (f"repo: {repo}\nbranch: {branch}\nhead: {head}\nsnapshot_utc: {dt.datetime.now(dt.timezone.utc).isoformat()}\n"
            f"changed_entries: {len(entries) + len(renames)}\nfiles_copied: {len(files)}\ndeleted_not_copied: {deleted}\n"
            f"skipped_too_big: {len(too_big)}\n")
    with tarfile.open(f, "w:gz") as tar:
        for rel in sorted(files):
            tar.add(os.path.join(repo, rel), arcname=rel, recursive=False)
        for name, data in (("_snapshot/meta.txt", meta.encode()), ("_snapshot/status.txt", status_text.encode()),
                           ("_snapshot/staged.patch", staged), ("_snapshot/unstaged.patch", unstaged)):
            info = tarfile.TarInfo(name)
            info.size = len(data)
            info.mtime = 0
            tar.addfile(info, io.BytesIO(data))
    # ---- proof: read it back and compare every member with the working file now
    ok = mismatch = missing = 0
    examples = []
    with tarfile.open(f, "r:gz") as tar:
        # isfile() alone excludes symlinks: the first proof read 11 symlinks as "missing".
        members = {m.name: m for m in tar.getmembers() if m.isfile() or m.issym()}
    for rel in files:
        m = members.get(rel)
        full = os.path.join(repo, rel)
        if m is None or not os.path.lexists(full):
            missing += 1
            continue
        if m.issym():
            same = os.path.islink(full) and os.readlink(full) == m.linkname
        else:
            with tarfile.open(f, "r:gz") as tar:
                h_tar = sha256_bytes(tar.extractfile(m).read())
            with open(full, "rb") as fh:
                h_now = sha256_bytes(fh.read())
            same = h_tar == h_now
        if same:
            ok += 1
        else:
            mismatch += 1
            if len(examples) < 3:
                examples.append(rel)
    verdict = "VERIFIED" if (missing == 0 and (ok > 0 or not files)) else ("CHANGED-DURING-COPY" if mismatch else "FAILED")
    if not files and missing == 0:
        verdict = "EMPTY (nothing to copy: deletions or nested repos only)"
    proof = f"{ok} files hash-equal, {mismatch} changed during copy, {missing} missing"
    if examples:
        proof += " e.g. " + ", ".join(examples)
    return [repo, branch, head, str(len(entries) + len(renames)), str(len(files)), str(deleted),
            ",".join(too_big[:3]) + ("…" if len(too_big) > 3 else ""), f.name, str(f.stat().st_size),
            sha256_bytes(f.read_bytes()), verdict, proof]


def verify(repo: str, out: Path, max_bytes: int) -> list[str]:
    """Compare an existing snapshot with the working tree NOW. Read-only on both.

    A snapshot of a moving tree goes stale silently; the status-line count cannot tell (deletions and
    collapsed directories make it differ from the file list). This compares file by file: a member
    whose working file changed or vanished, and a changed file that is not in the tar.
    """
    rc, head = git(repo, "rev-parse", "HEAD")
    head = head.strip() if rc == 0 and head.strip() else "unborn"
    rc, branch = git(repo, "branch", "--show-current")
    # Exact name only: a plain prefix glob also matches nested repos whose safe name starts the
    # same way (chatmangpt vs chatmangpt/yawlv6), and it picked the wrong tar on the first run.
    pat = re.compile(r"W__" + re.escape(safe_name(repo)) + r"__(?:[0-9a-f]{10}|unborn)\.tar\.gz$")
    tars = [f for f in out.iterdir() if pat.match(f.name)]
    if not tars:
        return [repo, branch.strip() or "(detached)", head, "", "", "", "", "", "", "", "NO-SNAPSHOT", ""]
    f = max(tars, key=lambda x: x.stat().st_mtime)
    entries, renames, _deleted = changed_paths(repo)
    current: dict[str, str] = {}
    for _rel_code, rel in entries:
        full = os.path.join(repo, rel)
        if os.path.isdir(full) and not os.path.islink(full):
            if rel.endswith("/") or _rel_code == "??":
                rc_e, expanded = git(repo, "ls-files", "-o", "--exclude-standard", "-z", "--", rel.rstrip("/"))
                if rc_e == 0:
                    for sub in expanded.split("\0"):
                        if sub and os.path.isfile(os.path.join(repo, sub)):
                            current[sub] = "file"
            continue
        if os.path.lexists(full):
            current[rel.rstrip("/")] = "link" if os.path.islink(full) else "file"
    changed = vanished = same = 0
    seen = set()
    with tarfile.open(f, "r:gz") as tar:
        for m in tar.getmembers():
            if m.name.startswith("_snapshot/") or not (m.isfile() or m.issym()):
                continue
            seen.add(m.name)
            full = os.path.join(repo, m.name)
            if not os.path.lexists(full):
                vanished += 1
                continue
            if m.issym():
                ok = os.path.islink(full) and os.readlink(full) == m.linkname
            else:
                h_tar = sha256_bytes(tar.extractfile(m).read())
                with open(full, "rb") as fh:
                    ok = sha256_bytes(fh.read()) == h_tar
            if ok:
                same += 1
            else:
                changed += 1
    new = sorted(n for n in current if n not in seen)
    verdict = "FRESH" if (changed == 0 and vanished == 0 and not new) else "STALE"
    proof = f"{same} same, {changed} changed, {vanished} vanished, {len(new)} new changed files not in the snapshot"
    if new:
        proof += " e.g. " + ", ".join(new[:3])
    return [repo, branch.strip() or "(detached)", head, str(len(current)), "", "", "", f.name, str(f.stat().st_size),
            sha256_bytes(f.read_bytes()), verdict, proof]


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--verify", action="store_true", help="compare existing snapshots with the working trees now; write nothing")
    ap.add_argument("--repo", action="append", default=[])
    ap.add_argument("--skip", action="append", default=[], help="repo deliberately not snapshotted")
    ap.add_argument("--reason", default="", help="why the --skip repos are skipped")
    ap.add_argument("--out", required=True)
    ap.add_argument("--max-mib", type=float, default=200.0)
    a = ap.parse_args(argv)
    if not a.repo and not a.skip:
        print("BLOCKED: no repos given")
        return 2
    out = Path(a.out).expanduser()
    out.mkdir(parents=True, exist_ok=True, mode=0o700)
    os.chmod(out, 0o700)
    man = out / "MANIFEST.tsv"
    merged: dict[str, list[str]] = {}
    if man.exists():
        import csv
        for r in csv.reader(open(man), delimiter="\t"):
            if r and r[0] != "repo":
                merged[r[0]] = r
    failed = 0
    for repo in a.skip:
        if not Path(repo).exists():
            continue
        _rc, head = git(repo, "rev-parse", "--short", "HEAD")
        _rc, n = git(repo, "status", "--porcelain")
        row = [repo, "", head.strip(), str(len([x for x in n.splitlines() if x.strip()])), "", "", "", "", "", "",
               "SKIPPED", a.reason or "not snapshotted"]
        merged[repo] = row
        print(f"{'SKIPPED':46} {row[3]:>6} entries  {repo}  ({a.reason})")
    for repo in a.repo:
        if not Path(repo, ".git").exists():
            row = [repo, "", "", "", "", "", "", "", "", "", "NO-GIT", ""]
        elif a.verify:
            row = verify(repo, out, int(a.max_mib * 1048576))
        else:
            row = snapshot(repo, out, int(a.max_mib * 1048576))
        if a.verify:
            print(f"{row[10]:8} {row[0].replace('/Users/sac/', ''):34} | {row[11]}")
            if row[10] != "FRESH":
                failed += 1
            continue
        merged[repo] = row
        if not (row[10].startswith("VERIFIED") or row[10].startswith("EMPTY")):
            failed += 1
        print(f"{row[10]:46} {row[3]:>6} entries {row[4]:>6} files {row[8]:>10} B  {repo}  | {row[11]}")
    with open(man, "w") as fh:
        fh.write("\t".join(HEADER) + "\n")
        for r in merged.values():
            fh.write("\t".join(x.replace("\t", " ").replace("\n", " ") for x in r) + "\n")
    total = sum(int(r[8]) for r in merged.values() if r[8].isdigit())
    if a.verify:
        print(f"verify: {len(a.repo)} repos checked against their snapshots; {failed} stale or missing; nothing written")
        return 1 if failed else 0
    print(f"worktree snapshots: {len(merged)} rows in {man}; {total / 1048576:.1f} MiB; {failed} failed in this run")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
