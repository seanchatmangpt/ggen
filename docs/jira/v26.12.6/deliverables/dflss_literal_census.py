#!/usr/bin/env python3
"""Literal-receipt census for the DFLSS deliverables (docs/jira/v26.12.6/deliverables/13..16).

Every number in an essay is a claim (O). This census answers one question per claim: does the
estate actually RECORD that number anywhere - and where. It is a locator, not a standing: a hit
says the literal is written down in the repo, not that the record is a valid receipt (identity /
authority / consequence / replay / standing). Standing is adjudicated in the register.

Usage: dflss_literal_census.py [--out TSV] [--only PREFIX]
Exit 0 always (a census reports; it does not gate) - except exit 2 when rg is missing, because an
rg-dependent sweep with an `|| true` fallback silently fake-passes when ripgrep is absent.
"""
from __future__ import annotations

import argparse
import subprocess
import sys
from pathlib import Path

HOME = Path("/Users/sac")
TEXT = "*.{md,toml,json,txt,rs,ex,exs,ttl,sh,py,mjs,ts,yaml,yml,c,h}"
EXCLUDES = ["!target", "!_build*", "!node_modules", "!deps", "!.lith", "!_build-slot*", "!.git",
            "!dist", "!*.lock", "!*.jsonl", "!*.jsonocel", "!*.csv", "!*.log"]

# (claim id, repo dir, regex, what the essay asserts)
LOOKUPS = [
    # --- lith: charter baseline + gates
    ("L01", "lith", r"b7f6b3c9", "two-stage fixed-point blake3:b7f6b3c9"),
    ("L02", "lith", r"byte-identical", "199 (charter) vs 204 (essay 09) byte-identical files"),
    ("L03", "lith", r"non-vacuity", "69 shim_court non-vacuity cases"),
    ("L04", "lith", r"\b553\b", "553+ workspace tests"),
    ("L05", "lith", r"pendingSlocCap", "res:pendingSlocCap <= 6,221"),
    ("L06", "lith", r"1,?779", "lith-pack 1,779 SLOC"),
    ("L07", "lith", r"S3\*?-?03", "S3*-03 full-suite gaps"),
    ("L08", "lith", r"S4-02", "S4-02 governor caps"),
    ("L09", "lith", r"Channel\.__struct__/0", "Channel.__struct__/0 compile-order defect"),
    ("L10", "lith", r"116/117", "116/117 vs 117/117 ExUnit"),
    ("L11", "lith", r"74\.0\s?%", "74.0% explorer error"),
    ("L12", "lith", r"0\.82\s?MiB", "wasm4pm 0.82 MiB stripped"),
    ("L13", "lith", r"BENCH-L2-CYB", "BENCH-L2-CYB-01..06"),
    ("L14", "lith", r"DON27BZ02", "DoW FY27 Navy SBIR topics"),
    ("L15", "lith", r"10/8/4/4", "10/8/4/4 -> 0/2/6/6 covenant"),
    ("L16", "lith", r"\b351\b", "351x compute/labor arbitrage"),
    ("L17", "lith", r"EEP 76", "EEP 76 priority off-ramp"),
    ("L18", "lith", r"lith-sched|Kingman", "lith-sched AIMD [0.20, 0.92] Kingman clamp"),
    ("L19", "lith", r"lith-ks", "lith-ks 363 SLOC"),
    ("L20", "lith", r"loadavg", "loadavg > 16 / > 20 host saturation"),
    ("L21", "lith", r"0xE53[0-9]", "lith refusal range 0xE530+"),
    ("L22", "lith", r"lith-quarantine", "lith-quarantine Stage-0"),
    ("L23", "lith", r"lith-court", "lith-court ANOVA / ABI offset oracle"),
    ("L24", "lith", r"0xE50[1-7]", "align 0xE501..0xE507 verbatim with fmam-abi"),
    ("L25", "lith", r"errc-census|errc-gaps-census", "ERRC census files"),
    ("L26", "lith", r"CountingAlloc", "CountingAlloc zero-alloc court"),
    ("L27", "lith", r"self-host-fixed-point", "just self-host-fixed-point"),
    # --- fmam: seam budget + wire records + refusal codes
    ("F01", "fmam", r"5\.33", "fmam_verify 5.33 us"),
    ("F02", "fmam", r"31\.96", "4 KiB .aod seal 31.96 us"),
    ("F03", "fmam", r"19\.61", "AoQ1 batch-64 frame 19.61 us"),
    ("F04", "fmam", r"SealedMorselEnvelope", "448B SealedMorselEnvelope"),
    ("F05", "fmam", r"AffidavitShadowTrailer", "352B AffidavitShadowTrailer"),
    ("F06", "fmam", r"UsageMeterState", "UsageMeterState 240B (vs 280B FMUM witness)"),
    ("F07", "fmam", r"3,?309", "ML-DSA-65 raw signature 3,309 bytes"),
    ("F08", "fmam", r"ct_eq_32", "ct_eq_32 constant-time court"),
    ("F09", "fmam", r"ArrowSlab|SeamPipeline|PmuCounter", "Aleph.ArrowSlab/SeamPipeline/PmuCounter (governor aliases)"),
    ("F10", "fmam", r"0xE53[2-9]", "0xE532..0xE539 already minted in fmam"),
    ("F11", "fmam", r"TwoPortGate|fmfa", "fmfa PSI/KS + TwoPortGate"),
    ("F12", "fmam", r"FNV-1a32|RepopIngress", "legacy FNV-1a32 RepopIngress"),
    ("F13", "fmam", r"280-byte|280B|280 byte", "280B FMUM witness"),
    ("F14", "fmam", r"ML-DSA-65", "ML-DSA-65 in fmam"),
    ("F15", "fmam", r"enif_make_sub_binary", "enif_make_sub_binary zero-copy view"),
    ("F16", "fmam", r"FmamOtp\.Vsm|FmamOtp.Vsm", "FmamOtp.Vsm capability mask narrowing"),
    ("F17", "fmam", r"p999|p99\.9", "p99.9 <= 5,000 ms gate 0xE532"),
    ("F18", "fmam", r"\b35\.8", "35.8% single-agent claim error"),
    ("F19", "fmam", r"AodShadow", "AodShadow 352B"),
    ("F20", "fmam", r"MorselHeader", "MorselHeader 64B"),
    # --- avec: bandwidth physics
    ("A01", "avec", r"64\.8", "64.8 GiB/s scan"),
    ("A02", "avec", r"74\.7", "RLE decode 74.7 GiB/s"),
    ("A03", "avec", r"80\.6", "RLE decode 80.6 GiB/s"),
    ("A04", "avec", r"26\.97", "1-core SIMD Mask 26.97 GiB/s"),
    ("A05", "avec", r"PAYLOAD-SUM|PAYLOAD_SUM", "PAYLOAD-SUM 64.8-65.6 GiB/s"),
    ("A06", "avec", r"65\.6", "PAYLOAD-SUM upper 65.6"),
    ("A07", "avec", r"0xE54[0-5]", "avec infer-peripheral refusals 0xE540..0xE545"),
    ("A08", "avec", r"NIF alloc", "0 NIF allocs"),
    ("A09", "avec", r"320", "12-P-core SIMD Mask ~320+ GiB/s"),
    # --- cgap
    ("C01", "cgap", r"4\.35\s?M", "4.35M BLAKE3 receipts/s"),
    ("C02", "cgap", r"6\.00\s?ns", "6.00 ns branchless ingress"),
    ("C03", "cgap", r"800\s?M", "C6 DRed >= 800M facts/s"),
    ("C04", "cgap", r"25\s?ms", "C3 closure <= 25 ms"),
    ("C05", "cgap", r"cgap-ffi", "cgap-ffi exports"),
    # --- wasm4pm / graphlaw / planlaw
    ("W01", "wasm4pm", r"8\.7\s?(µs|us)", "8.7 us SIMD DFG"),
    ("W02", "wasm4pm", r"115\s?M", "115M events/s"),
    ("G01", "graphlaw", r"340\s?ns", "340 ns/node SHACL"),
    ("P01", "planlaw", r"18\.4", "POWL 2.0 hook 18.4 ns"),
    ("P02", "planlaw", r"standalone", "standalone planlaw receipts"),
    ("B01", "beam4pm", r"standalone", "standalone beam4pm receipts"),
    # --- tai: governor collaborators
    ("T01", "tai", r"ViableCliGovernor", "Tai.ViableCliGovernor exists"),
    ("T02", "tai", r"PortReaper", "Tai.PortReaper exists"),
    ("T03", "tai", r"StarToml", "StarToml (Elixir TOML decoder the governor calls)"),
    ("T04", "tai", r"Ocel2ArrowSink", "Tai.Ocel2ArrowSink exists"),
    ("T05", "tai", r"SeamWorker|LaneSupervisor", "Tai.SeamWorker / LaneSupervisor exist"),
    ("T06", "tai", r"117/117", "117/117 solo"),
    ("T07", "tai", r"setpgrp", "setpgrp -PGID"),
    ("T08", "tai", r"tai-surface", "tai-surface pristine parity"),
    # --- ash_surface / smalt
    ("S01", "ash_surface", r"Channel\.__struct__/0", "Channel.__struct__/0 in ash_surface"),
    ("S02", "ash_surface", r"S3\*?-?03", "S3*-03 in ash_surface"),
    ("S03", "smalt", r"loopback", "smalt sovereign loopback"),
    ("S04", "smalt", r"zero-Python|no Python|python-free", "smalt zero-Python loopback"),
]

EXISTENCE = [
    ("E01", "lith/ontology/abi-morsel.ttl", "AffidavitShadowTrailer / SealedMorselEnvelope geometry"),
    ("E02", "lith/ontology/residue.ttl", "residue ledger (pendingSlocCap)"),
    ("E03", "lith/ontology/workspace.ttl", "charter authority"),
    ("E04", "lith/lith.toml", "charter authority"),
    ("E05", "lith/docs/errc-lock.toml", "sac-f4 ERRC lock"),   # the first path was the repo root: ABSENT was wrong
    ("E06", "lith/docs/errc-census.md", "sac-f4 ERRC census"),
    ("E07", "lith/docs/errc-gaps-census.md", "gap-wave census"),
]


def rg(args: list[str], cwd: Path) -> tuple[int, str, str]:
    try:
        p = subprocess.run(["rg", "--no-heading", "--color", "never", "-n", "-m", "2", *args],
                           cwd=cwd, capture_output=True, text=True, timeout=90)
        return p.returncode, p.stdout, p.stderr
    except subprocess.TimeoutExpired:
        return 124, "", "timeout after 90s"


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", default="/tmp/dflss_census.tsv")
    ap.add_argument("--only", default="", help="only ids starting with this prefix")
    ap.add_argument("--max-hits", type=int, default=4)
    a = ap.parse_args(argv)
    import shutil
    if shutil.which("rg") is None:
        print("refusing to fake-pass: rg not on PATH (rg fail-loud guard)", file=sys.stderr)
        return 2
    globs = []
    for e in EXCLUDES:
        globs += ["-g", e]
    globs += ["-g", TEXT]
    rows = []
    for cid, repo, pat, what in LOOKUPS:
        if a.only and not cid.startswith(a.only):
            continue
        d = HOME / repo
        if not d.is_dir():
            rows.append((cid, "NO_REPO", repo, pat, what, ""))
            continue
        rc, out, err = rg([*globs, "-e", pat, "."], d)
        hits = [ln.strip() for ln in out.splitlines() if ln.strip()][: a.max_hits]
        verdict = "FOUND" if hits else ("RG_TIMEOUT" if rc == 124 else "NO_LOCAL_RECEIPT")
        rows.append((cid, verdict, repo, pat, what, " || ".join(h[:220] for h in hits) or err.strip()[:120]))
    for cid, rel, what in EXISTENCE:
        if a.only and not cid.startswith(a.only):
            continue
        p = HOME / rel
        rows.append((cid, "EXISTS" if p.exists() else "ABSENT", rel, "(path)", what,
                     (f"{p.stat().st_size} bytes" if p.exists() else "")))
    with open(a.out, "w") as f:
        for r in rows:
            f.write("\t".join(x.replace("\t", " ") for x in r) + "\n")
    for r in rows:
        print(f"{r[0]:5} {r[1]:17} {r[2]:12} {r[4]}")
    # The census prints its own size. It was cited as "96 lookups over 12 repos" from memory in
    # three committed places; the artifact has 86 rows over 11 repos. A count is read, not recalled.
    repos = sorted({repo for _, repo, _, _ in LOOKUPS if a.only == "" or True})
    tally: dict[str, int] = {}
    for r in rows:
        tally[r[1]] = tally.get(r[1], 0) + 1
    print(f"census: {len(rows)} rows = {len(LOOKUPS)} literal lookups over {len(repos)} repos "
          f"+ {len(EXISTENCE)} path checks; " + " ".join(f"{k}={v}" for k, v in sorted(tally.items())))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
