#!/usr/bin/env python3
"""Read-only receipt sha gate.

Usage: receipt_sha_gate.py [ROOT] [--strict] | --selftest
Classes: AT_HEAD / ANCESTOR / UNKNOWN_SHA / NO_SHA.
Exit 0 unless --strict and a receipt dated within 14 days is not AT_HEAD/ANCESTOR.
"""
import glob
import os
import re
import subprocess
import sys
import tempfile
import time

LINE_RE = re.compile(r"^(sha|commit|head|subject)[: ]+([0-9a-f]{7,40})\b", re.I)
SUBJ_RE = re.compile(r"^\W*(subject|head)\b", re.I)
TICK_RE = re.compile(r"`([0-9a-f]{7,40})`", re.I)
DATE_RE = re.compile(r"^\W*date\W+(\d{4}-\d{2}-\d{2})", re.I | re.M)
NOT_SHAS = {"ed25519"}
WINDOW = 14 * 86400


def git(root, *args):
    return subprocess.run(["git", "-C", root, *args], capture_output=True, text=True)


def extract(text):
    out = []
    for line in text.splitlines():
        m = LINE_RE.match(line)
        if m:
            out.append(m.group(2).lower())
        if SUBJ_RE.match(line):
            out += [t.lower() for t in TICK_RE.findall(line)]
    return [s for s in dict.fromkeys(out) if s not in NOT_SHAS]


def classify(root, head, shas):
    if not shas:
        return "NO_SHA"
    best = "UNKNOWN_SHA"
    for s in shas:
        if git(root, "cat-file", "-e", s + "^{commit}").returncode != 0:
            continue
        full = git(root, "rev-parse", s).stdout.strip()
        if full == head:
            return "AT_HEAD"
        if git(root, "merge-base", "--is-ancestor", full, head).returncode == 0:
            best = "ANCESTOR"
    return best


def receipt_time(path, text):
    m = DATE_RE.search(text)
    if m:
        try:
            return time.mktime(time.strptime(m.group(1), "%Y-%m-%d"))
        except ValueError:
            pass
    return os.path.getmtime(path)


def scan(root):
    head = git(root, "rev-parse", "HEAD").stdout.strip()
    paths = sorted(set(glob.glob(os.path.join(root, "docs/jira/*/receipts/*.md"))
                       + glob.glob(os.path.join(root, "receipts/*.md"))))
    res = []
    for p in paths:
        with open(p, encoding="utf-8", errors="replace") as f:
            text = f.read()
        res.append((p, classify(root, head, extract(text)), receipt_time(p, text)))
    return res


def selftest():
    with tempfile.TemporaryDirectory() as d:
        def g(*a):
            r = git(d, "-c", "user.name=t", "-c", "user.email=t@t", *a)
            assert r.returncode == 0, r.stderr
            return r.stdout.strip()
        g("init", "-q")
        os.makedirs(d + "/receipts")
        open(d + "/f", "w").write("1")
        g("add", "f"); g("commit", "-qm", "one")
        old = g("rev-parse", "HEAD")
        open(d + "/f", "w").write("2")
        g("commit", "-qam", "two")
        head = g("rev-parse", "HEAD")
        fx = {
            "at.md": "# r\nsha: %s\n" % head,
            "anc.md": "# r\nSubject: `%s`\n" % old[:12],
            "unk.md": "# r\ncommit: deadbeefdeadbeef\n",
            "none.md": "# r\nno hash here\n",
            "ed.md": "# r\nSubject: ed25519 signature\nsee `%s` elsewhere\n" % head,
        }
        for n, t in fx.items():
            open(d + "/receipts/" + n, "w").write(t)
        got = {os.path.basename(p): c for p, c, _ in scan(d)}
        want = {"at.md": "AT_HEAD", "anc.md": "ANCESTOR", "unk.md": "UNKNOWN_SHA",
                "none.md": "NO_SHA", "ed.md": "NO_SHA"}
        assert got == want, (got, want)
        assert extract("Subject: ed25519") == []
    print("selftest PASS: AT_HEAD ANCESTOR UNKNOWN_SHA NO_SHA ed25519-nonmatch")
    return 0


def main(argv):
    if "--selftest" in argv:
        return selftest()
    strict = "--strict" in argv
    args = [a for a in argv if not a.startswith("--")]
    root = args[0] if args else os.getcwd()
    res = scan(root)
    counts = {k: 0 for k in ("AT_HEAD", "ANCESTOR", "UNKNOWN_SHA", "NO_SHA")}
    for _, c, _ in res:
        counts[c] += 1
    print("receipts=%d %s" % (len(res), " ".join("%s=%d" % kv for kv in counts.items())))
    now = time.time()
    bad = [(p, c) for p, c, t in res if c in ("UNKNOWN_SHA", "NO_SHA")]
    for p, c in bad:
        print("OFFENDER %s %s" % (c, os.path.relpath(p, root)))
    recent = [p for p, c, t in res if c in ("UNKNOWN_SHA", "NO_SHA") and now - t <= WINDOW]
    print("recent_offenders=%d" % len(recent))
    return 1 if strict and recent else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
