#!/usr/bin/env python3
"""dflss_reticle_court.py - courts over the 2027 exploit-phase deliverables (13-16).

Every number an essay asserts is a claim. This court runs the claims that CAN be run against real
collaborators and reports the rest as not run - it never rounds a claim up:

  S1  projection == source     the on-disk reticle / DOE config / HoQ input are byte-equal to the
                               fenced blocks and tables of the preserved essays (no silent retyping)
  S2  wafer kernel (0x0415/0x0432/0x043A/0x0438) through fmam's own host, plus a second, independent
                               implementation of the same arithmetic in this file (double-compile)
  S3  SHACL                    the reticle's SprintWorkItemShape against conformant and violating
                               work items - a shape that cannot refuse is a vacuous gate
  S4  refusal-code registry    every 0xE5xx the reticles emit, resolved against lith's canonical
                               refusal.ttl (the estate's cross-substrate registry)
  S5  DOE config               TOML parses; matrix == generators == kernel design; balance and
                               pairwise orthogonality; response thresholds == reticle bounds
  S6  essay-16 governor        the L16 generator extracted VERBATIM from the essay and executed on
                               the real Elixir toolchain; static reads of the supervised-exit path,
                               the lane dispatcher, the collaborators and the test's controls
  S7  charter tolerance arithmetic (stage budget vs USL vs tail ratio)

Exit 0  every checked claim holds.
Exit 1  >= 1 claim REFUTED (the court is healthy; the artifact does not hold) - an honest FAIL.
Exit 2  BLOCKED: a collaborator is missing or a positive control did not refuse (the court itself
        cannot flip), so its results are not evidence.

Usage: dflss_reticle_court.py [--probe JSON] [--report PATH] [--skip-probe]
       LITH_ROOT / TAI_ROOT / FMAM_ROOT env override the canonical checkouts (read-only).
"""
from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
HOME = Path("/Users/sac")
LITH = Path(os.environ.get("LITH_ROOT", str(HOME / "lith")))
TAI = Path(os.environ.get("TAI_ROOT", str(HOME / "tai")))
FMAM = Path(os.environ.get("FMAM_ROOT", str(HOME / "fmam")))

try:
    import tomllib
except ModuleNotFoundError:  # python 3.9/3.10
    try:
        import tomli as tomllib  # type: ignore[no-redef]
    except ModuleNotFoundError:
        tomllib = None  # type: ignore[assignment]
try:
    from pyshacl import validate
    from rdflib import RDF, XSD, Graph, Literal, Namespace, URIRef
except ModuleNotFoundError:
    validate = None

SH = Namespace("http://www.w3.org/ns/shacl#")
PPLAN = Namespace("http://purl.org/net/p-plan#")
DFLSS = Namespace("urn:aleph:dflss:exploit-2027#")
DX = Namespace("https://lith.dev/ontology/dflss-exploit#")

CTQS = ["CTQ_1_ZeroCopyPointer", "CTQ_2_SeamEfficiency", "CTQ_3_FailClosedAdmission",
        "CTQ_4_BijectivePqcReceipt", "CTQ_5_AutonomicSoak72h", "CTQ_6_ZeroEgressWasmSmalt"]
FACTORS = "ABCDEFG"


class Court:
    def __init__(self) -> None:
        self.rows: list[tuple[str, str, str]] = []
        self.report: dict = {}

    def _add(self, kind: str, cid: str, detail: str) -> None:
        self.rows.append((kind, cid, detail))
        print(f"{kind:8} {cid:44} {detail}")

    def health(self, cid: str, holds: bool, detail: str) -> bool:
        self._add("HEALTH" if holds else "BROKEN", cid, detail)
        return holds

    def claim(self, cid: str, holds: bool, detail: str) -> bool:
        self._add("PASS" if holds else "REFUTED", cid, detail)
        return holds

    def finding(self, cid: str, detail: str) -> None:
        self._add("FINDING", cid, detail)

    def blocked(self, cid: str, detail: str) -> None:
        self._add("BLOCKED", cid, detail)


C = Court()


# ------------------------------------------------------------------ helpers
def norm_block(s: str) -> str:
    return "\n".join(line.rstrip() for line in s.strip("\n").split("\n"))


def md_block(md: str, lang: str, which: int = 0, start: int = 0) -> str:
    blocks = re.findall(r"```" + lang + r"\n(.*?)```", md[start:], re.S)
    return blocks[which] if len(blocks) > which else ""


def cells(line: str) -> list[str]:
    return [c.strip() for c in line.strip().strip("|").split("|")]


def ints(cs: list[str]) -> list[int]:
    return [int(re.sub(r"\D", "", c)) for c in cs]


def design_from_generators(k: int, gens: list[str]) -> list[list[int]]:
    """Independent implementation of the fractional design (kernel 0x0432 is the other one)."""
    gen = {}
    for g in gens:
        lhs, rhs = g.replace(" ", "").split("=")
        gen[lhs] = rhs
    letters = [chr(65 + i) for i in range(k)]
    base = [l for l in letters if l not in gen]
    rows = []
    for r in range(1 << len(base)):
        lvl: dict[str, int] = {}

        def val(l: str) -> int:
            if l not in lvl:
                p = 1
                for c in gen[l]:
                    p *= val(c)
                lvl[l] = p
            return lvl[l]

        for t, b in enumerate(base):
            lvl[b] = 1 if (r >> t) & 1 else -1
        rows.append([val(l) for l in letters])
    return rows


def words_of(gens: list[str]) -> list[str]:
    """Defining-relation words = all non-empty products of the generator words (independent impl)."""
    gen = {}
    for g in gens:
        lhs, rhs = g.replace(" ", "").split("=")
        gen[lhs] = rhs
    w0 = [lhs + rhs for lhs, rhs in gen.items()]
    words = set()
    n = len(w0)
    for s in range(1, 1 << n):
        sym: dict[str, int] = {}
        for i in range(n):
            if s >> i & 1:
                for ch in w0[i]:
                    sym[ch] = sym.get(ch, 0) ^ 1
        w = "".join(ch for ch in FACTORS if sym.get(ch))
        if not w:
            return []  # dependent generators
        words.add(w)
    return sorted(words, key=lambda w: (len(w), w))


def rg(pattern: str, root: Path, globs: list[str]) -> tuple[int, str]:
    if shutil.which("rg") is None:
        return 124, "refusing to fake-pass: rg not on PATH"
    args = ["rg", "--no-heading", "--color", "never", "-n", "-m", "3", *globs, "-e", pattern, "."]
    try:
        p = subprocess.run(args, cwd=str(root), capture_output=True, text=True, timeout=120)
        return p.returncode, p.stdout
    except (subprocess.TimeoutExpired, OSError) as e:
        return 124, str(e)


SRC_GLOBS = ["-g", "*.{rs,ex,exs,py,md,toml,json,ttl,mjs,ts,sh}", "-g", "!target", "-g", "!_build*",
             "-g", "!node_modules", "-g", "!deps", "-g", "!.lith", "-g", "!dist", "-g", "!*.jsonl"]


# ------------------------------------------------------------------ main
def git_head(root: Path) -> str:
    try:
        p = subprocess.run(["git", "-C", str(root), "rev-parse", "--short", "HEAD"], capture_output=True, text=True, timeout=30)
        return p.stdout.strip() or "nogit"
    except (OSError, subprocess.TimeoutExpired):
        return "nogit"


def tool_version(argv: list[str]) -> str:
    try:
        p = subprocess.run(argv, capture_output=True, text=True, timeout=60)
        return (p.stdout or p.stderr).strip().splitlines()[-1][:80] if (p.stdout or p.stderr).strip() else "?"
    except (OSError, subprocess.TimeoutExpired):
        return "absent"


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--probe", default="", help="reuse a saved dflss_kernel_probe.mjs JSON instead of re-running")
    ap.add_argument("--report", default="", help="write the machine report here (JSON)")
    ap.add_argument("--skip-probe", action="store_true", help="skip S2 (the kernel section) entirely")
    a = ap.parse_args(argv)

    # Receipt identity block: the receipt law's identity field. sha == HEAD of every tree read.
    import datetime as dt
    import platform
    print(f"Date: {dt.date.today().isoformat()}")
    print(f"Subject: fmam {git_head(FMAM)} | lith {git_head(LITH)} | tai {git_head(TAI)} | "
          f"wafer {(FMAM / 'dist' / 'fmam.wasm').stat().st_size if (FMAM / 'dist' / 'fmam.wasm').exists() else 'absent'} B")
    print(f"Tools: python {platform.python_version()} ({sys.executable}) | elixir {tool_version(['elixir', '--version'])} | "
          f"node {tool_version(['node', '--version'])} | pyshacl {'present' if validate else 'ABSENT'} | "
          f"toml {'tomllib' if 'tomllib' in globals() and tomllib and tomllib.__name__ == 'tomllib' else ('tomli' if tomllib else 'ABSENT')}")
    print("Command: dflss_reticle_court.py" + (f" --probe {a.probe}" if a.probe else "")
          + (f" --report {a.report}" if a.report else "") + (" --skip-probe" if a.skip_probe else ""))

    md13 = (HERE / "13-dflss-exploit-charter.md").read_text()
    md14 = (HERE / "14-dflss-control-artifacts-qfd-dfma-l16.md").read_text()
    md15 = (HERE / "15-dflss-mechanical-lock-and-reticle.md").read_text()
    md16 = (HERE / "16-tai-vsm-governor-j07-exec-brief.md").read_text()
    ttl = (HERE / "dflss-exploit-27-1.ttl").read_text()
    toml_txt = (HERE / "doe_l16_adversarial.toml").read_text()
    hoq = json.loads((HERE / "dflss_hoq_input.json").read_text())

    # ================================================================ S1 projection == source
    print("\n== S1 projection == source")
    C.health("S1.P1 reticle == essay-15 turtle block",
             norm_block(md_block(md15, "turtle")) == norm_block(ttl), "dflss-exploit-27-1.ttl")
    C.health("S1.P2 doe config == essay-15 toml block",
             norm_block(md_block(md15, "toml")) == norm_block(toml_txt), "doe_l16_adversarial.toml")
    essay_rows = []
    for line in md14.splitlines():
        if re.match(r"^\| \*\*[1-6]\. ", line):
            cs = cells(line)
            essay_rows.append((ints([cs[1]])[0], ints(cs[2:8])))
    hoq_ok = ([r[0] for r in essay_rows] == [c["importance"] for c in hoq["customer"]]
              and [r[1] for r in essay_rows] == hoq["relationships"])
    C.health("S1.P3 HoQ input json == essay-14 matrix table", hoq_ok,
             f"{len(essay_rows)} customer rows x {len(hoq['technical'])} CTQs")
    essay_raw = essay_rel = None
    for line in md14.splitlines():
        if line.startswith("| **Raw Technical Score**"):
            cs = cells(line); essay_raw = ints(cs[2:8])
        if line.startswith("| **Relative Priority Weight (%)**"):
            cs = cells(line); essay_rel = [float(re.sub(r"[^\d.]", "", c)) for c in cs[2:8]]
    essay_l16 = []
    for line in md14.splitlines():
        if re.match(r"^\| \*\*\d\d\*\* \| [-+]1 ", line):
            cs = cells(line)
            essay_l16.append((cs[0].strip("*"), cs[1:8]))
    # A None here would make every zip() below empty - and an empty comparison PASSES. The first
    # run printed "all six hold" on a row it had not parsed; unparsed essay values are a BROKEN
    # court, never a pass.
    C.health("S1.P4 essay-14 score rows and +/-1 table parsed",
             len(essay_l16) == 16 and essay_raw is not None and essay_rel is not None
             and len(essay_raw) == 6 and len(essay_rel) == 6,
             f"{len(essay_l16)} runs; essay raw {essay_raw}; essay rel {essay_rel}")
    if essay_raw is None:
        essay_raw = []
    if essay_rel is None:
        essay_rel = []

    # ================================================================ S2 wafer kernel
    print("\n== S2 wafer kernel (fmam dist/fmam.wasm via hosts/js/fmam_host.mjs)")
    kernel = None
    if a.skip_probe:
        C.blocked("S2 kernel", "--skip-probe")
    else:
        try:
            if a.probe:
                kernel = json.loads(Path(a.probe).read_text())
            else:
                p = subprocess.run(["node", str(HERE / "dflss_kernel_probe.mjs")],
                                   capture_output=True, text=True, timeout=600)
                if p.returncode != 0:
                    C.blocked("S2 kernel probe", f"node rc {p.returncode}: {p.stderr.strip()[:200]}")
                else:
                    kernel = json.loads(p.stdout)
        except (OSError, ValueError, subprocess.TimeoutExpired) as e:
            C.blocked("S2 kernel probe", str(e)[:200])
    k_hoq = k_doe = None
    if kernel:
        w = kernel["wafer"]
        C.report["wafer"] = w
        C.health("S2.H0 wafer loaded", True, f"{w['bytes']} B sha256 {w['sha256'][:16]}")
        ho, do = kernel["hoq"], kernel["doe"]
        if not C.health("S2.H1 0x0415 status 0", ho.get("status") == 0, f"{ho.get('statusHex')} receipt {ho.get('receiptBlake3', '')[:16]}"):
            ho = None
        if not C.health("S2.H2 0x0432 status 0", do.get("status") == 0, f"{do.get('statusHex')} receipt {do.get('receiptBlake3', '')[:16]}"):
            do = None
        neg_h, neg_d = kernel["negative"]["hoq_relationship_5"], kernel["negative"]["doe_dependent_generators"]
        C.health("S2.H3 positive control: relationship 5 refused", neg_h.get("status", 0) != 0,
                 f"{neg_h.get('statusHex')} {(neg_h.get('result') or {}).get('detail', neg_h.get('text', ''))[:110]}")
        C.health("S2.H4 positive control: dependent generators refused", neg_d.get("status", 0) != 0,
                 f"{neg_d.get('statusHex')} {(neg_d.get('result') or {}).get('detail', neg_d.get('text', ''))[:110]}")
        k_hoq, k_doe = (ho or {}).get("result"), (do or {}).get("result")

    if k_hoq:
        tech = k_hoq["technical"]
        k_abs = [t["absolute"] for t in tech]
        k_rel = [t["relative"] for t in tech]
        k_rank = [t["rank"] for t in tech]
        imp = [c["importance"] for c in hoq["customer"]]
        p_abs = [sum(imp[i] * hoq["relationships"][i][j] for i in range(len(imp))) for j in range(len(hoq["technical"]))]
        C.claim("S2.K1 kernel absolute == independent recompute", k_abs == p_abs, f"kernel {k_abs} | python {p_abs}")
        tot = k_hoq["total_absolute"]
        C.claim("S2.K2 kernel relative == absolute / total",
                all(abs(r - x / tot) < 1e-12 for r, x in zip(k_rel, k_abs)), f"total {tot:g}")
        exp_rank = [1 + sum(1 for x in k_abs if x > v) for v in k_abs]
        C.claim("S2.K3 kernel ranks are descending-by-absolute", k_rank == exp_rank,
                " ".join(f"{t['name'][:5]}#{t['rank']}" for t in tech))
        C.report["hoq"] = {"absolute": k_abs, "relative": k_rel, "rank": k_rank, "total": tot,
                           "receipt_blake3": kernel["hoq"]["receiptBlake3"]}
        # essay claims vs kernel
        bad = [(i + 1, e, k) for i, (e, k) in enumerate(zip(essay_raw or [], k_abs)) if e != k]
        C.claim("S2.K4 essay-14 raw scores (280/192/368/298/304/310)",
                not bad, f"refuted columns (CTQ, essay, kernel): {bad}" if bad else "all six hold")
        badr = [(i + 1, e, round(100 * k, 2)) for i, (e, k) in enumerate(zip(essay_rel or [], k_rel)) if abs(e - 100 * k) > 0.05 + 1e-9]
        C.claim("S2.K5 essay-14 relative weights (16.0/11.0/21.0/17.0/17.4/17.7 %)",
                not badr, f"refuted (CTQ, essay %, kernel %): {badr}" if badr else "all six hold")
        top2 = sorted(range(6), key=lambda i: -k_abs[i])[:3]
        C.claim("S2.K6 'CTQ-6 is the #2 engineering priority' (reticle comment)",
                k_rank[5] == 2, f"kernel order: " + " > ".join(f"CTQ-{i + 1}" for i in top2))

    if k_doe:
        design = k_doe["design"]
        gens = [g.replace(" ", "") for g in k_doe["generators"]]
        py_design = design_from_generators(7, gens)
        C.claim("S2.K7 kernel 2^(7-3) design == independent recompute", design == py_design, f"{len(design)} runs")
        k_words = sorted(re.sub(r"I = [+-]?", "", w) for w in k_doe["defining_relation"])
        C.claim("S2.K8 resolution IV, 16 runs, 7 words of length 4",
                k_doe["resolution"] == 4 and k_doe["runs"] == 16
                and len(k_words) == 7 and all(len(w) == 4 for w in k_words),
                " ".join(k_doe["defining_relation"]))
        C.claim("S2.K9 defining relation == independent recompute", k_words == words_of(gens),
                f"kernel {k_words} | python {words_of(gens)}")
        chains = {}
        for e in k_doe["alias_table"]:
            if len(e["effect"]) == 2:
                chains[tuple(sorted([e["effect"]] + [x["term"] for x in e["aliases"]]))] = True
        chains = sorted(chains)
        C.report["doe"] = {"defining_relation": k_doe["defining_relation"], "twofi_chains": [list(c) for c in chains],
                           "foldover_defining_relation": k_doe["foldover"]["defining_relation"],
                           "foldover_runs": k_doe["foldover"]["runs"], "receipt_blake3": kernel["doe"]["receiptBlake3"]}
        C.claim("S2.K10 essay-15 '3 aliased 2FI contrast columns'", len(chains) == 3,
                f"kernel: {len(chains)} three-member chains: " + "; ".join(" = ".join(c) for c in chains))
        same = k_doe["foldover"]["defining_relation"] == k_doe["defining_relation"]
        C.claim("S2.K11 essay-15 'a fold-over probe isolates the offending 2FI pair'",
                not same, f"full-reversal foldover ({k_doe['foldover']['runs']} runs, res {k_doe['foldover']['resolution']}) "
                          f"keeps the identical defining relation - every word has even length, so sign reversal de-aliases no 2FI")
        C.claim("S2.K12 essay-14 header defining relation I = ABCD = ABFG = CDEFG",
                sorted(["ABCD", "ABFG", "CDEFG"]) == k_words, f"kernel {k_words}")
        tg, df = kernel["taguchi_l16"], kernel["dfa_no_assembly_time"]
        # The wafer answers a BadInput with 0xE502 in the header; the detail rides a binary
        # RefusalDetail, not JSON (the MCP layer expands it to prose). The status IS the typed result.
        C.health("S2.H5 0x043A on array L16 refuses 0xE502 (the wafer has no L16 array)",
                 tg.get("status") == 0xE502, f"{tg.get('statusHex')} payload {tg.get('payloadBytes')} B")
        C.health("S2.H6 0x0438 dfa without t_assembly refuses 0xE502",
                 df.get("status") == 0xE502, f"{df.get('statusHex')} payload {df.get('payloadBytes')} B")

    # ================================================================ S3 SHACL
    print("\n== S3 SHACL: SprintWorkItemShape")
    if validate is None:
        C.blocked("S3 SHACL", "pyshacl import failed")
    else:
        shapes = Graph().parse(data=ttl, format="turtle")
        C.report["reticle_triples"] = len(shapes)
        pre = "@prefix pplan: <http://purl.org/net/p-plan#> .\n@prefix dflss: <urn:aleph:dflss:exploit-2027#> .\n@prefix ex: <urn:ex#> .\n"
        cases = {
            "conform-1": "ex:p1 a pplan:Step ; dflss:advancesCTQ dflss:CTQ_3_FailClosedAdmission .",
            "conform-2": "ex:p2 a pplan:Step ; dflss:advancesCTQ dflss:CTQ_1_ZeroCopyPointer ; dflss:fastenerCountDelta 0 .",
            "violate-no-ctq": "ex:n1 a pplan:Step .",
            "violate-ctq-outside-sh-in": "ex:n2 a pplan:Step ; dflss:advancesCTQ dflss:CTQ_7_MadeUp .",
            "violate-positive-fastener-delta": "ex:n3 a pplan:Step ; dflss:advancesCTQ dflss:CTQ_2_SeamEfficiency ; dflss:fastenerCountDelta 1 .",
            "violate-both": "ex:n4 a pplan:Step ; dflss:advancesCTQ dflss:CTQ_7_MadeUp ; dflss:fastenerCountDelta 2 .",
            "untyped-work-item": "ex:x1 dflss:advancesCTQ dflss:CTQ_7_MadeUp ; dflss:fastenerCountDelta 9 .",
        }
        expect = {"conform-1": set(), "conform-2": set(), "violate-no-ctq": {"0xE538"},
                  "violate-ctq-outside-sh-in": {"0xE538"}, "violate-positive-fastener-delta": {"0xE539"},
                  "violate-both": {"0xE538", "0xE539"}, "untyped-work-item": set()}
        shacl_out = {}
        healthy = True
        for name, body in cases.items():
            data = Graph().parse(data=pre + body, format="turtle")
            conforms, rg_graph, _ = validate(data_graph=data, shacl_graph=shapes, advanced=True, inference=None)
            codes: set[str] = set()
            # pyshacl types its results sh:ValidationResult with sh:resultSeverity sh:Violation -
            # the first run iterated rdf:type sh:Violation, found nothing, and reported a refusal
            # that happened as "codes=[]": a court that cannot read its own engine is BROKEN.
            for s in rg_graph.subjects(RDF.type, SH.ValidationResult):
                msg = str(rg_graph.value(s, SH.resultMessage) or "")
                codes |= set(re.findall(r"0xE5[0-9A-Fa-f]{2}", msg))
            shacl_out[name] = {"conforms": bool(conforms), "codes": sorted(codes)}
            if name == "untyped-work-item":
                C.finding("S3.F1 a work item that is not rdf:type pplan:Step is never checked",
                          "sh:targetClass scopes the gate to self-declared Steps: " + ("conforms" if conforms else "refused"))
                continue
            good = codes == expect[name]
            if name.startswith("conform"):
                healthy &= C.health(f"S3.H7 {name} conforms", good, f"conforms={conforms} codes={sorted(codes)}")
            else:
                healthy &= C.health(f"S3.H8 {name} is refused with {sorted(expect[name])}", good,
                                    f"conforms={conforms} codes={sorted(codes)}")
        C.report["shacl"] = shacl_out
        # lith's own copy of the reticle (read-only): its shape must refuse the same cases.
        lith_ret = LITH / "ontology" / "dflss-exploit-27-1.ttl"
        if lith_ret.exists():
            lshapes = Graph().parse(str(lith_ret), format="turtle")
            lpre = "@prefix pplan: <http://purl.org/net/p-plan#> .\n@prefix dx: <https://lith.dev/ontology/dflss-exploit#> .\n@prefix ex: <urn:ex#> .\n"
            lc = {
                "lith-conform": "ex:p1 a pplan:Step ; dx:advancesCTQ dx:QFD_3 .",
                "lith-no-ctq": "ex:n1 a pplan:Step .",
                "lith-fastener-delta": "ex:n3 a pplan:Step ; dx:advancesCTQ dx:QFD_2 ; dx:fastenerCountDelta 1 .",
            }
            lout = {}
            for name, body in lc.items():
                data = Graph().parse(data=lpre + body, format="turtle")
                conforms, rg_graph, _ = validate(data_graph=data, shacl_graph=lshapes, advanced=True, inference=None)
                codes = set()
                for s in rg_graph.subjects(RDF.type, SH.ValidationResult):
                    codes |= set(re.findall(r"0xE5[0-9A-Fa-f]{2}", str(rg_graph.value(s, SH.resultMessage) or "")))
                lout[name] = {"conforms": bool(conforms), "codes": sorted(codes)}
            C.report["shacl_lith"] = lout
            C.health("S3.H9 lith reticle shape: conformant conforms / no-CTQ refused / delta refused",
                     lout["lith-conform"]["conforms"] and not lout["lith-no-ctq"]["conforms"]
                     and not lout["lith-fastener-delta"]["conforms"], json.dumps(lout))
            if k_hoq:
                raw = [lshapes.value(DX[f"QFD_{i}"], DX.rawScore) for i in range(1, 7)]
                pct = [lshapes.value(DX[f"QFD_{i}"], DX.truePct) for i in range(1, 7)]
                k_abs = C.report["hoq"]["absolute"]
                k_rel = C.report["hoq"]["relative"]
                m_raw = [int(x) == k_abs[i] for i, x in enumerate(raw)]
                m_pct = [abs(float(x) - round(100 * k_rel[i], 1)) < 1e-9 for i, x in enumerate(pct)]
                C.claim("S3.K13 lith reticle dx:rawScore == kernel 0x0415", all(m_raw), f"lith {[int(x) for x in raw]}")
                C.claim("S3.K14 lith reticle dx:truePct == kernel relative", all(m_pct), f"lith {pct}")
                text = lith_ret.read_text()
                says = re.search(r"ranking unchanged", text)
                if says and k_hoq:
                    C.claim("S3.K15 lith reticle comment 'ranking unchanged'",
                            [t["rank"] for t in k_hoq["technical"]] == [5, 6, 1, 4, 3, 2],
                            "kernel ranks CTQ-1..6 = " + str([t["rank"] for t in k_hoq["technical"]])
                            + " (essay order had CTQ-6 #2, CTQ-5 #3; corrected order swaps them)")
        else:
            C.blocked("S3 lith reticle", f"absent: {lith_ret}")

    # ================================================================ S4 refusal registry
    print("\n== S4 refusal codes vs lith/ontology/refusal.ttl")
    reg_path = LITH / "ontology" / "refusal.ttl"
    if reg_path.exists():
        # One spelling for both sides ("0x" + upper hex). The run before this normalisation keyed
        # the registry "0XE538" and the reticle "0xE538": every lookup missed and the collision
        # check printed PASS over two real collisions. A lookup that cannot miss is not a lookup.
        reg = {"0x" + m.group(3)[2:].upper(): m.group(1) for m in re.finditer(
            r'lr:(\w+)\s+a lr:Code\s*;\s*lr:name "(\w+)"\s*;\s*lr:hex "(0x[0-9A-Fa-f]+)"', reg_path.read_text())}
        if len(reg) < 20:
            C.blocked("S4 registry parsed", f"only {len(reg)} lr:Code rows parsed from {reg_path}")
        def up(c: str) -> str:
            return "0x" + c[2:].upper()

        used = {int(h, 16) for h in reg}
        free = [f"0x{c:04X}" for c in range(0xE530, 0xE53F) if c not in used]
        reticle = {}
        for m in re.finditer(r'dflss:(CTQ_\d)\w*\s+a dflss:ExploitCTQ(?:.|\n)*?dflss:refusalCode "(0x[0-9A-Fa-f]+)"', ttl):
            reticle[m.group(1)] = up(m.group(2))
        lines = []
        for key, val in list(reticle.items())[:6]:
            hit = reg.get(val)
            lines.append(f"{key}->{val}={hit or 'UNREGISTERED'}")
        msg_codes = sorted({up(c) for c in re.findall(r'message "(0xE5[0-9A-Fa-f]{2})', ttl)}
                           | {up(c) for c in re.findall(r'onViolationRefuse "(0xE5[0-9A-Fa-f]{2})', ttl)})
        collide = [f"{c}={reg[c]}" for c in msg_codes if c in reg]
        C.claim("S4.C1 essay reticle: the two shape/ban codes are unambiguous in the registry",
                not collide, f"collisions: {collide}" if collide else "no collision")
        C.finding("S4.F2 essay reticle CTQ refusal codes resolved by lith's registry", "; ".join(lines))
        C.finding("S4.F3 free lith-local codes (0xE530..=0xE53F, per refusal.ttl)", " ".join(free))
        C.report["registry"] = {"collisions": collide, "free_lith_local": free, "ctq_codes": lines}
        if (LITH / "ontology" / "dflss-exploit-27-1.ttl").exists():
            lt = (LITH / "ontology" / "dflss-exploit-27-1.ttl").read_text()
            lmsg = sorted({up(c) for c in re.findall(r'message "(0xE5[0-9A-Fa-f]{2})', lt)}
                          | {up(c) for c in re.findall(r'onViolationRefuse "(0xE5[0-9A-Fa-f]{2})', lt)})
            lcol = [f"{c}={reg[c]}" for c in lmsg if c in reg]
            C.finding("S4.F4 lith reticle shape/ban codes that already name something else in lith's own refusal.ttl",
                      "; ".join(lcol) or "none")
    else:
        C.blocked("S4 registry", f"absent: {reg_path}")

    # ================================================================ S5 DOE config
    print("\n== S5 DOE config")
    if tomllib is None:
        C.blocked("S5 TOML", "no tomllib/tomli on this interpreter")
    else:
        cfg = tomllib.loads(toml_txt)
        doe, runs, resp, fac = cfg["doe"], cfg["matrix"]["runs"], cfg["responses"], cfg["factors"]
        C.claim("S5.T1 16 runs R01..R16, 7 levels each in {0,1}",
                [r["id"] for r in runs] == [f"R{i:02d}" for i in range(1, 17)]
                and all(len(r["levels"]) == 7 and set(r["levels"]) <= {0, 1} for r in runs), f"{len(runs)} runs")
        lv = [[-1 if x == 0 else 1 for x in r["levels"]] for r in runs]
        gens = [g.replace(" ", "").replace("*", "") for g in doe["generators"]]
        C.claim("S5.T2 matrix == generators (independent recompute)", lv == design_from_generators(7, gens), " ".join(gens))
        if k_doe:
            C.claim("S5.T3 matrix == kernel 0x0432 design", lv == k_doe["design"], "16 x 7")
        C.claim("S5.T4 essay-14 +/-1 table == TOML matrix",
                len(essay_l16) == 16 and all([1 if x == "+1" else -1 for x in row] == lv[i] for i, (_, row) in enumerate(essay_l16)),
                "runs 01..16")
        cols = list(zip(*lv))
        bal = [sum(c) for c in cols]
        orth = [sum(x * y for x, y in zip(cols[i], cols[j])) for i in range(7) for j in range(i + 1, 7)]
        C.claim("S5.T5 balance (column sums 0) and pairwise orthogonality (21 dot products 0)",
                bal == [0] * 7 and orth == [0] * 21, f"sums {bal} max|dot| {max(map(abs, orth))}")
        dr = [w.strip() for w in doe["defining_relation"].split("=")][1:]
        C.claim("S5.T6 defining_relation string == independent recompute == kernel",
                sorted(dr) == words_of(gens) and (k_doe is None or sorted(dr) == sorted(
                    re.sub(r"I = [+-]?", "", w) for w in k_doe["defining_relation"])), doe["defining_relation"])
        C.claim("S5.T7 resolution declared 4 == shortest word 4", doe["resolution"] == min(len(w) for w in words_of(gens)), "IV")
        mins = doe["soak_minutes_per_run"]
        C.claim("S5.T8 16 x 270 min == 72.0 h", len(runs) * mins == 4320 and len(runs) * mins / 60 == 72.0,
                f"{len(runs) * mins} min = {len(runs) * mins / 60:g} h")
        lvl_ok = (fac["E_wasm_mem_bytes"]["high"] == 16 * 1048576 and fac["E_wasm_mem_bytes"]["low"] == 8 * 1048576
                  and fac["F_beam_actors"]["high"] == 128 and fac["F_beam_actors"]["low"] == 8
                  and fac["A_cache_rows"]["low"] == 4096 and fac["A_cache_rows"]["high"] == 1048576
                  and fac["B_unaligned_pct"]["high"] == 0.05 and fac["C_shacl_mut_pct"]["high"] == 0.25)
        C.claim("S5.T9 factor levels == the factor definitions in the essay text", lvl_ok,
                "E 8/16 MiB, F 8/128, A 4096/1048576, B 5 %, C 25 %")
        ttl_num = dict(re.findall(r'dflss:(uslRefusalLatencyUs|maxRssDriftRatio|maxTailRatioP999ToP50)\s+"?([\d.]+)', ttl))
        cons = (float(resp["y5_p99_refusal_latency_us"]["defect_above"]) == float(ttl_num["uslRefusalLatencyUs"])
                and float(resp["y4_rss_drift_ratio"]["defect_above"]) == float(ttl_num["maxRssDriftRatio"])
                and float(resp["y7_tail_ratio_p999_p50"]["defect_above"]) == float(ttl_num["maxTailRatioP999ToP50"]))
        C.claim("S5.T10 response thresholds == reticle CTQ bounds (y5/y4/y7)", cons,
                f"y5 {resp['y5_p99_refusal_latency_us']['defect_above']} / y4 {resp['y4_rss_drift_ratio']['defect_above']} / y7 {resp['y7_tail_ratio_p999_p50']['defect_above']}")

    # ================================================================ S6 essay-16 governor
    print("\n== S6 essay-16 governor")
    start = md16.index("defmodule Tai.ViableCliGovernor do")
    gov = md16[md16.rindex("```elixir", 0, start):]  # the OPENING fence, so the block is the governor not the test
    blk = md_block(gov, "elixir")
    C.health("S6.H0 governor source block extracted", "def build_l16_orthogonal_array do" in blk and "def handle_call(:execute_l16_matrix" in blk,
             f"{len(blk.splitlines())} lines")
    s_i, e_i = blk.index("  defmodule RunFactors do"), blk.index("  # --- Public API ---")
    f_i, g_i = blk.index("  def build_l16_orthogonal_array do"), blk.index("  # --- Cell Execution")
    src = "defmodule Essay.L16 do\n  import Bitwise\n\n" + blk[s_i:e_i] + "\n" + blk[f_i:g_i] + "end\n" + '''
rows = Essay.L16.build_l16_orthogonal_array()
keys = [:run_id, :a_cache, :b_align, :c_shacl, :d_replay, :e_wasm, :f_beam, :g_smalt]
IO.puts(Enum.map_join(rows, "\\n", fn r -> Enum.map_join(keys, " ", fn k -> Map.fetch!(r, k) end) end))
for k <- tl(keys) do
  IO.puts(":balance " <> Atom.to_string(k) <> " " <> Integer.to_string(Enum.reduce(rows, 0, fn r, acc -> acc + Map.fetch!(r, k) end)))
end
'''
    elixir = shutil.which("elixir")
    if not elixir:
        C.blocked("S6.G1 essay generator executed", "elixir not on PATH")
    else:
        with tempfile.TemporaryDirectory(prefix="dflss-l16-") as td:
            script = Path(td) / "essay_l16.exs"
            script.write_text(src)
            p = subprocess.run([elixir, str(script)], cwd=td, capture_output=True, text=True, timeout=300)
            out_lines = [l for l in p.stdout.splitlines() if l and not l.startswith(":balance")]
            bal = {l.split()[1]: int(l.split()[2]) for l in p.stdout.splitlines() if l.startswith(":balance")}
            ok_run = p.returncode == 0 and len(out_lines) == 16
            C.health("S6.G1 essay generator executed verbatim on the real toolchain", ok_run,
                     f"{elixir} rc {p.returncode}, {len(out_lines)} rows" + (f" stderr {p.stderr.strip()[:160]}" if p.returncode else ""))
            if ok_run:
                gen = [[int(x) for x in l.split()][1:] for i, l in enumerate(out_lines)]
                ids = [int(l.split()[0]) for l in out_lines]
                C.claim("S6.G2 generator run ids 1..16 and levels in {-1,+1}",
                        ids == list(range(1, 17)) and all(set(r) <= {-1, 1} and len(r) == 7 for r in gen), "")
                C.claim("S6.G3 essay test's balance assertion (every factor sums to 0)", all(v == 0 for v in bal.values()), json.dumps(bal))
                if tomllib is not None:
                    C.claim("S6.G4 generator matrix == DOE TOML matrix", gen == lv, "16 x 7")
                if k_doe:
                    C.claim("S6.G5 generator matrix == kernel 0x0432 design", gen == k_doe["design"], "16 x 7")
    puts = re.findall(r"active_monitors", blk)
    # Only two writes may exist without populating the map: the %{} init and the Map.pop remainder.
    # Three earlier patterns got this wrong (captured "%", kept a trailing "}", stripped the "}" off
    # "%{}" in post-processing), each printing PASS over a detail that said REFUTED.
    def _populates(text: str) -> tuple[bool, list[str]]:
        writes = re.findall(r"active_monitors:\s*(%{}|[A-Za-z_][\w.]*)", text)
        inserts = re.findall(r"Map\.put\([^)]*active_monitors|:active_monitors,\s*Map|active_monitors\s*\|>\s*Map\.put", text)
        return bool(inserts) or any(w not in ("%{}", "remaining_monitors") for w in writes), writes

    populates, writes = _populates(blk)
    C.claim("S6.G6 ':DOWN monitors reclaim System-2 leases on supervised worker exit' is reachable",
            populates, f"active_monitors occurs {len(puts)}x; writes seen = {writes} - only the %{{}} init and the Map.pop "
                       f"remainder exist; dispatch_wave keeps mon_ref in a local, demonitor(mon_ref, [:flush])s it and deletes "
                       f"the lease inline, so handle_info(:DOWN) only ever takes the {{nil, _}} branch")
    shim = blk.replace("mon_ref = Process.monitor(pid)",
                       "mon_ref = Process.monitor(pid)\n      acc_state = %{acc_state | active_monitors: Map.put(acc_state.active_monitors, mon_ref, lease_id)}")
    C.health("S6.H10 the G6 predicate flips on an injected population site (self-court)",
             shim != blk and _populates(shim)[0] and not _populates("defmodule X do end")[0],
             f"dispatched={populates} shim={_populates(shim)[0] if shim != blk else 'NOT-APPLIED'} empty={_populates('defmodule X do end')[0]}")
    C.claim("S6.G7 'Factor F = 128 bursty lanes' dispatches lanes concurrently",
            "Task.Supervisor" in blk or "async_stream" in blk or "|> Task" in blk or "Enum.map_reduce(1..lanes" not in blk,
            "dispatch_wave is Enum.map_reduce with a blocking await_execution per lane: concurrency 1 at every factor level")
    C.claim("S6.G8 governor observes state rather than waiting on a clock (no-sleep law)",
            not re.search(r"after\s+\d+", blk), "receive_pending_downs drains :DOWN on a 25 ms receive timeout - time as a proxy for state")
    # ":rss" alone matched the atom :rss_drift_exceeded - an OS-RSS check must name an OS source.
    os_rss = bool(re.search(r":os_mon\b|getrusage|/proc/", blk))
    C.claim("S6.G9 'Delta RSS <= 0.1 %' is an OS-RSS measurement", os_rss,
            "rss = :erlang.memory(:total) (VM allocator total, not resident set); baseline is the global init value, so drift accumulates across all 16 cells")
    C.claim("S6.G10 responses y7 (tail ratio) and y8 (orphaned PGIDs) are computed by the governor",
            ("p999" in blk or "p99" in blk) and ("pgid" in blk.lower() or "PortReaper" in blk),
            "neither appears: evaluate_wave_invariants gates max per-refusal latency (y5) only; y7/y8 of the hardened config have no reader")
    test_blk = md_block(md16[md16.index("Chicago-School Adversarial Verification"):], "elixir")
    n_tests = len(re.findall(r"^\s*test \"", test_blk, re.M))
    n_neg = len(re.findall(r"fail_closed|algedonic_halt|refute ", test_blk))
    C.claim("S6.G11 soak test carries an adversarial falsifier (a defect must drive {:fail_closed, _})",
            n_neg > 0, f"{n_tests} test(s), {n_neg} negative-control reference(s)")
    mods = {"Tai.ViableCliGovernor": TAI, "Tai.PortReaper": TAI, "StarToml": TAI, "Tai.Ocel2ArrowSink": TAI,
            "Tai.LaneSupervisor": TAI, "Tai.SeamWorker": TAI, "Aleph.ArrowSlab": FMAM, "Aleph.SeamPipeline": FMAM,
            "Aleph.PmuCounter": FMAM}
    found = {}
    for name, root in mods.items():
        rc, _out = rg(r"defmodule\s+" + re.escape(name) + r"\b", root, ["-g", "*.{ex,exs}", "-g", "!deps", "-g", "!_build*"])
        found[name] = rc == 0
    missing = [n for n, ok in found.items() if not ok]
    C.claim("S6.G12 every aliased collaborator exists as a real module", not missing,
            f"missing: {missing}" if missing else "all present")
    rc, mix = rg(r"toml", TAI, ["-g", "mix.exs", "-g", "!deps", "-g", "!_build*"])
    C.finding("S6.F13 tai mix.exs TOML dependency", "declared" if rc == 0 else "none declared - StarToml.decode_file/1 cannot resolve")

    # ================================================================ S7 charter tolerance arithmetic
    print("\n== S7 charter tolerance arithmetic")
    stage = [0.006, 0.340, 0.0184, 31.96, 19.61, 5.33]
    total = sum(stage)
    T_STEP, USL, RATIO = 57.0, 65.0, 2.0
    C.claim("S7.A1 charter stage budget: the six stage figures sum to 57.2644 us",
            abs(total - 57.2644) < 1e-9, f"{total:.4f} us")
    C.finding("S7.F3 the sum exceeds the charter's own T_step <= 57 us target",
              f"by {total - T_STEP:.4f} us ({100 * (total - T_STEP) / T_STEP:.2f} %) - rounding in the essay, "
              f"not a measurement")
    # The first version of this section printed S7.A2 as REFUTED - "the three CTQ-E1 limits are jointly
    # satisfiable only if p50 <= 32.5 us". That was wrong, and the lith owner refuted it (sac-f4,
    # 2026-12-07): p99.9/p50 <= 2.0 is an UPPER bound on a ratio, not a requirement to use it. With
    # p50 = 57 us and p99.9 = 65 us all three limits hold (ratio 1.14). What the arithmetic shows is
    # redundancy, not contradiction: for a given p50 the tail may use min(2 x p50, USL), so the ratio
    # limit is the tighter one only while p50 < USL / 2 = 32.5 us. A witness is computed, not asserted.
    p50_w = min(total, T_STEP)
    p999_w = min(RATIO * p50_w, USL)
    witness_ok = p50_w <= T_STEP and p999_w <= USL and p999_w / p50_w <= RATIO
    C.health("S7.H11 a witness satisfies all three CTQ-E1 limits (computed)",
             witness_ok, f"p50 = {p50_w:.2f} us, p99.9 = {p999_w:.2f} us, ratio {p999_w / p50_w:.3f}")
    ratio_cap = min(RATIO * total, USL) / total
    C.finding("S7.F4 CTQ-E1's three limits are consistent; the p99.9/p50 <= 2.0 limit is dead at the charter's own p50",
              f"at p50 = {total:.2f} us the {USL:.0f} us USL admits p99.9 up to {min(RATIO * total, USL):.2f} us "
              f"(ratio {ratio_cap:.3f}); the 2.0 limit can bind only while p50 < {USL / RATIO:.1f} us (65 / 2)")
    C.finding("S7.F5 sigma budget for Cpk >= 2.0 one-sided at USL 65 us",
              f"sigma <= (65 - {total:.2f}) / 6 = {(USL - total) / 6.0:.3f} us")

    kinds = [k for k, _, _ in C.rows]
    n_pass, n_ref, n_find = kinds.count("PASS"), kinds.count("REFUTED"), kinds.count("FINDING")
    broken = kinds.count("BROKEN") + kinds.count("BLOCKED")
    standing = "BLOCKED" if broken else ("FAIL" if n_ref else "PASS")
    C.report["summary"] = {"pass": n_pass, "refuted": n_ref, "findings": n_find, "broken_or_blocked": broken}
    C.report["standing"] = standing
    print(f"\nStanding: {standing}  (claims pass {n_pass} / refuted {n_ref} / findings {n_find} / broken-or-blocked {broken})")
    # A red gate names its refusal (Cl-Sh-07): exit 1 is "claims refuted", exit 2 is "this court
    # could not run" - two different facts that must not share an unlabelled exit code.
    # 0xE560..=0xE56C is the claims-model gate range registered in fmam docs/refusals.md section 5.
    if standing == "FAIL":
        print(f"REFUSED 0xE56B DFLSS_CLAIM_REFUTED: {n_ref} claim(s) refuted - the court is healthy (0 broken/blocked), "
              f"the artifacts as dispatched do not hold")
    elif standing == "BLOCKED":
        print(f"REFUSED 0xE56C DFLSS_COURT_BLOCKED: {broken} broken/blocked check(s) - nothing above is evidence")
    if a.report:
        C.report["subjects"] = {"fmam": git_head(FMAM), "lith": git_head(LITH), "tai": git_head(TAI), "date": dt.date.today().isoformat()}
        C.report["exit"] = 2 if broken else (1 if n_ref else 0)
        Path(a.report).write_text(json.dumps(C.report, indent=1, sort_keys=True) + "\n")
        print(f"report -> {a.report}")
    return 2 if broken else (1 if n_ref else 0)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
