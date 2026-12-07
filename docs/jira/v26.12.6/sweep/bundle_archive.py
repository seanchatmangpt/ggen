#!/usr/bin/env python3
"""bundle_archive.py - a local safety net for repos whose commits exist on no remote.

A bundle is one file holding refs and objects; `git clone <bundle>` restores the repo. The
2026-12-07 pass pushed a preserve branch for repos with an origin the user owns. What is left has
no usable origin at all - 57 repos with no origin (13,419 commits on one disk), local-path origins,
third-party origins, and the typed residues - and for those the only lawful protection on this
machine is a bundle or a patch.

  class A  no origin, not shallow -> full bundle (--all). RESTORE-TESTED: cloned back, every ref
                                     fetched, HEAD and commit count compared with the source
  class B  has an origin           -> segment bundle (HEAD --not --remotes). VERIFIED only:
                                     `git bundle verify` checks the prerequisites exist here; a
                                     restore also needs the upstream base (one carries 91,720
                                     upstream commits), so these are not bundled whole
  class S  shallow clone           -> patch series of the commits after the shallow boundary
                                     (`git format-patch`). A shallow repo cannot be bundled into a
                                     standalone file: cloning the bundle fails at the grafted
                                     parent. PROVEN by reverse-applying the patch with --check
                                     against a temporary index loaded from HEAD
  ON-REMOTE  nothing left to archive (an earlier push today put HEAD on a remote-tracking ref)

The archive directory is created 0700: a segment bundle can contain anything the unpushed commits
contain (one holds a revoked signing key in history).

Usage: bundle_archive.py --targets 2026-12-07-unpushed-census.tsv --out ~/preservation-bundles/DATE
       bundle_archive.py --out DIR --repo /path [--repo /path ...] [--skip-existing]
Exit 0 every repo archived and proven · 1 any archive failed its proof · 2 unreadable input.
"""
from __future__ import annotations

import argparse
import csv
import hashlib
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

HEADER = ["repo", "class", "head", "commits_on_no_remote", "file", "bytes", "sha256", "verdict", "proof"]


def git(repo: str, *args: str, timeout: int = 1800, env: dict | None = None) -> tuple[int, str]:
    p = subprocess.run(["git", "-C", repo, *args], capture_output=True, text=True, timeout=timeout,
                       errors="replace", env={**os.environ, **(env or {})})
    return p.returncode, (p.stdout + p.stderr).strip()


def safe_name(path: str) -> str:
    return re.sub(r"[^A-Za-z0-9._-]+", "__", path.strip("/"))[-96:]


def sha256(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def row_for(repo: str, klass: str, head: str, unpushed: str, f: Path | None, verdict: str, proof: str) -> list[str]:
    return [repo, klass, head, unpushed, f.name if f else "", str(f.stat().st_size) if f else "",
            sha256(f) if f and f.exists() else "", verdict, proof]


def restore_test(repo: str, bundle: Path, head: str) -> tuple[bool, str]:
    """Clone the bundle back, fetch EVERY ref it carries, compare HEAD and commit count."""
    with tempfile.TemporaryDirectory(prefix="bundle-restore-") as td:
        rc_c, cmsg = git(td, "clone", "--quiet", "--bare", str(bundle), "restored")
        if rc_c != 0:
            return False, "RESTORE-FAILED: " + cmsg[:160].replace("\n", " ")
        restored = str(Path(td) / "restored")
        # A clone materialises heads and tags only; the source may carry other ref hierarchies
        # (refs/preserve/*, refs/remotes/*), so pull the rest in before counting.
        git(restored, "fetch", "--quiet", str(bundle), "refs/*:refs/*")
        rc_h, r_head = git(restored, "rev-parse", "HEAD")
        rc_n, n_src = git(repo, "rev-list", "--count", "--all")
        rc_m, n_dst = git(restored, "rev-list", "--count", "--all")
        if rc_h == 0 and rc_n == 0 and rc_m == 0 and r_head == head and n_src == n_dst:
            return True, f"RESTORED head={r_head[:10]} commits={n_dst}"
        return False, (f"RESTORE-MISMATCH head={r_head[:10]} vs {head[:10]} commits {n_dst} vs {n_src} "
                       f"(rc {rc_h},{rc_n},{rc_m})")


def archive_shallow(repo: str, head: str, out: Path, unpushed: str) -> list[str]:
    """A shallow clone cannot be bundled standalone: archive its remote-less commits as a patch series.

    The range is `HEAD --not --remotes` wherever remote-tracking refs exist. The first version took
    everything after the single shallow boundary instead, and produced a 187 MB, 586-commit series
    for one repo whose actual local work was one commit (and failed its own proof)."""
    rc_r, remotes = git(repo, "for-each-ref", "--format=%(refname)", "refs/remotes")
    has_remote_refs = rc_r == 0 and bool(remotes.strip())
    if has_remote_refs:
        rng = ["HEAD", "--not", "--remotes"]
        rc, n = git(repo, "rev-list", "--count", *rng)
    else:
        rc, roots = git(repo, "rev-list", "--max-parents=0", "HEAD")
        roots = [r for r in roots.splitlines() if r.strip()]
        if rc != 0 or len(roots) != 1:
            return row_for(repo, "S", head, unpushed, None, "SHALLOW-UNREADABLE", f"boundary roots: {len(roots)}")
        rng = [f"{roots[0]}..HEAD"]
        rc, n = git(repo, "rev-list", "--count", *rng)
    n = n.strip() if rc == 0 else "?"
    if n == "0":
        return row_for(repo, "S", head, "0", None, "ON-REMOTE", "no remote-less commits")
    f = out / f"S__{safe_name(repo)}__{head[:10]}.patch"
    rc, patch = git(repo, "format-patch", "--stdout", "--binary", *rng)
    if rc != 0 or not patch.strip():
        return row_for(repo, "S", head, n, None, "CREATE-FAILED", patch[:160])
    f.write_text(patch + "\n")
    # Proof: the patch applied in reverse must reproduce HEAD's tree - checked against a temporary
    # index loaded from HEAD, so a dirty working tree is neither read nor touched.
    with tempfile.TemporaryDirectory(prefix="patch-proof-") as td:
        env = {"GIT_INDEX_FILE": str(Path(td) / "idx")}
        git(repo, "read-tree", "HEAD", env=env)
        rc_p, pmsg = git(repo, "apply", "--check", "--reverse", "--cached", str(f), env=env)
    verdict = "PROVEN" if rc_p == 0 else "PROOF-FAILED"
    return row_for(repo, "S", head, n, f, verdict,
                   f"reverse-apply --check against a HEAD index rc={rc_p}" + ("" if rc_p == 0 else ": " + pmsg[:120]))


def archive(repo: str, out: Path, skip_existing: bool) -> list[str]:
    if not Path(repo, ".git").exists():
        return row_for(repo, "-", "", "", None, "NO-GIT", "")
    rc, head = git(repo, "rev-parse", "HEAD")
    if rc != 0 or not head:
        return row_for(repo, "-", "", "", None, "NO-COMMITS", "")
    rc, unpushed = git(repo, "rev-list", "--count", "HEAD", "--not", "--remotes")
    unpushed = unpushed.strip() if rc == 0 else "?"
    if unpushed == "0":
        return row_for(repo, "-", head, "0", None, "ON-REMOTE", "HEAD is reachable from a remote-tracking ref")
    if Path(repo, ".git", "shallow").exists():
        return archive_shallow(repo, head, out, unpushed)
    rc, url = git(repo, "remote", "get-url", "origin")
    rc_r, remotes = git(repo, "for-each-ref", "--format=%(refname)", "refs/remotes")
    remote_refs = [r for r in remotes.splitlines() if r.strip()] if rc_r == 0 else []
    klass = "B" if (rc == 0 and url) and remote_refs else "A"
    f = out / f"{klass}__{safe_name(repo)}__{head[:10]}.bundle"
    if not (skip_existing and f.exists()):
        if f.exists():
            f.unlink()
        args = ["bundle", "create", str(f), "--all"] if klass == "A" else \
               ["bundle", "create", str(f), "HEAD", "--not", "--remotes"]
        rc_c, msg = git(repo, *args)
        if rc_c != 0 or not f.exists():
            return row_for(repo, klass, head, unpushed, None, "CREATE-FAILED", msg[:160].replace("\n", " "))
    rc_v, verify = git(repo, "bundle", "verify", str(f))
    if rc_v != 0:
        return row_for(repo, klass, head, unpushed, f, "VERIFY-FAILED", verify[:160].replace("\n", " "))
    if klass == "A":
        ok, proof = restore_test(repo, f, head)
        return row_for(repo, klass, head, unpushed, f, "VERIFIED" if ok else "RESTORE-FAILED", proof)
    return row_for(repo, klass, head, unpushed, f, "VERIFIED",
                   "bundle verify ok; restore needs the upstream base (segment bundle)")


GOOD = {"VERIFIED", "PROVEN", "ON-REMOTE"}


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--targets", default="", help="the unpushed-census TSV (commits col 4, sweep class col 7)")
    ap.add_argument("--repo", action="append", default=[], help="archive this repo too (typed residues)")
    ap.add_argument("--out", required=True)
    ap.add_argument("--skip-existing", action="store_true", help="reuse a bundle already named for this HEAD")
    a = ap.parse_args(argv)
    repos: list[str] = list(a.repo)
    if a.targets:
        for r in csv.reader(open(a.targets), delimiter="\t"):
            if len(r) >= 7 and r[3] not in ("", "-1", "0") and r[2] != "NO-COMMITS" \
                    and r[6] not in ("SKIPPED", "COMMITTED_LOCAL_ORPHAN", "OWNED-ELSEWHERE"):
                repos.append(r[0])
    repos = list(dict.fromkeys(repos))
    if not repos:
        print("BLOCKED: nothing to archive")
        return 2
    out = Path(a.out).expanduser()
    out.mkdir(parents=True, exist_ok=True, mode=0o700)
    os.chmod(out, 0o700)
    # A partial re-run (a few --repo) must not shrink the manifest: merge by repo.
    man = out / "MANIFEST.tsv"
    merged: dict[str, list[str]] = {}
    if man.exists():
        for r in csv.reader(open(man), delimiter="\t"):
            if r and r[0] != "repo":
                merged[r[0]] = r
    rows, failed = [], 0
    for repo in repos:
        r = archive(repo, out, a.skip_existing)
        merged[r[0]] = r
        rows.append(r)
        if r[7] not in GOOD:
            failed += 1
        print(f"{r[7]:16} {r[1]:1} {r[3]:>6} {r[5]:>10}  {r[0]}" + (f"  | {r[8]}" if r[8] else ""))
    with open(man, "w") as fh:
        fh.write("\t".join(HEADER) + "\n")
        for r in merged.values():
            fh.write("\t".join(x.replace("\t", " ").replace("\n", " ") for x in r) + "\n")
    # A file in the archive that the manifest no longer names is an orphan of an earlier run
    # (e.g. a bundle written for a repo later reclassified as shallow). Remove it.
    named = {r[4] for r in merged.values() if r[4]}
    orphans = [f.name for f in out.iterdir() if f.is_file() and f.name not in named and f.name != man.name]
    for name in orphans:
        (out / name).unlink()
    if orphans:
        print(f"removed {len(orphans)} orphaned archive file(s) not named by the manifest")
    tally: dict[str, int] = {}
    for r in merged.values():
        k = f"{r[1]}:{r[7]}"
        tally[k] = tally.get(k, 0) + 1
    total = sum(int(r[5]) for r in merged.values() if r[5].isdigit())
    n_all = len(merged)
    print(f"archive: {n_all} repos in the manifest ({len(rows)} re-run); " + " ".join(f"{k}={v}" for k, v in sorted(tally.items()))
          + f"; {failed} failed in this run; {total / 1048576:.1f} MiB; manifest {man}")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
