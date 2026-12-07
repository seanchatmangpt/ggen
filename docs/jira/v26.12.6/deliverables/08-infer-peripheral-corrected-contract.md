# lith-infer-peripheral — Corrected Contract (court-revised draft)

*2026-12-06. Supersedes the first draft, which the adversarial court KILLED 6/6 (fmam `ops/build-physics-lock.toml` O17). Every type below cites a FOUND surface from the 100-lane wave (`/tmp/sub5s-court/infer100/surface.json`) or the implementer's on-disk shapes. Anything without a citation is marked `[ASSUMPTION]`. This is a draft FOR the implementer (avec/lith owners) — nothing here modifies their trees.*

## 0. What the court killed, and the fix each kill forces

| Kill | Defect in draft v1 | Binding fix for v2 |
| --- | --- | --- |
| K1 authority-injection | Draft invented a `resource fuel-lease` + 3rd param `fuel: borrow<fuel-lease>`; the on-disk WIT is **2-param** (`quantize-regime(morsel-view, schema-tag)`) | No lease resource in the component. Fuel is a `u32` value on `propose-subgoal` only, exactly as on disk. |
| K18 unbounded-fuel | Draft's `fuel-cap: func() -> u32` was an inert readout — fuel never spent | Fuel is consumed by the **host** (`speculate_branches`), never by the component; the component cannot read it. Zero-authority is preserved by construction: nothing to bound inside the component because nothing executes inside it. |
| K7 refusal-vocab | `0xE540..0xE545` was in neither fmam `0xE50x` nor lith `0xE530+` | Register `0xE540..0xE545` as a **third lawful allocation** owned by `avec-beam/src/infer_peripheral.rs:49-56`. Do not renumber. |
| K14 vaccine-PII | Draft's `condition-ttl: list<u8>` carrier could pass customer data through the 6-check host gate | Delete the carrier. A vaccine is a **BLAKE3 digest + falsified-invariant id** (both fixed-width), per the on-disk `counterexample-vaccine` record. Structural zero-PII: no variable-width field exists to carry data. |
| K6 type-drift | Draft-internal 3-param WIT vs TTL vs 2-param disk | Single-source: the on-disk WIT (generated from `ontology/infer-peripheral.ttl`). |
| K4 ttl-validity | Syntax clean, line citations wrong | Citations below re-derived. |

## 1. Premise corrections the contract must rest on

- **A deployed Transformer IS a bounded discrete state machine** (skeptic REFUTED the essay's "cannot be a state machine"): finite-precision parameters, bounded compute per pass, bounded context horizon → periodic on a finite state space. The zero-authority law does not depend on denying this; it depends on the machine's state being **too small to represent the open world**, which is exactly why its output is a *candidate*.
- **lith's `<1.5 s` is an unproven design target**, not a pin. The lith spec pins the incremental gate at `< 5,000 ms` (FR-07; CTQ-2 target 1,800 ms). No lith p99.9 court receipt exists.
- **lith's FR-05 comparator has no ExCk/`.beam` logic** (`scripts/fixed_point.py` excludes only `target`, byte-compares everything else). It is ExCk-safe **today only because its input is source trees** (fmam O8/O8-scope).

## 2. FOUND surfaces (the only lawful citations)

| Surface | Location | What it gives the contract |
| --- | --- | --- |
| `InferCandidate` `#[repr(C, align(64))]` 64 B | `avec-beam/src/infer_peripheral.rs:62-71` | The staging record. Bitmask `u64@0`, orrcf_len `u16@8`, op `u16@10`, reserved `u32@12`, orrcf_digest `[u8;32]@16`, schema_tag `[u8;16]@48`. |
| `admit_staging_candidate(bytes, expected_schema_tag) -> Result<InferCandidate, PeripheralRefusal>` | `infer_peripheral.rs:119-139` | The **6-check host gate**: len==64, reserved==0, PASS bit clear, orrcf present, op known, schema tag match. This is the whole admission law today. |
| `speculate_branches(heuristic_entries, {baseline_score, baseline_frame}, expected_schema_tag)` | `avec_ex_infer_peripheral.ex` (BEAM) | The host-side fan-out with a **mandatory deterministic baseline**; refuses per-entry via `exit(:refused)` disposable workers. |
| Western Electric / SPC drift | fmam `ProcessSpcDrift = 0x0403` (`fmam-abi/src/lib.rs:214`) | The page-fault *trigger* exists as a wafer op. The *handler* does not. |
| Rival-lineage cross-audit | `/Users/sac/tai` (two real Elixir implementations) | The S3* falsifier has a real precedent in `tai`; not in avec/lith. |
| Zero-PII hospitality proof | `fmam_otp/statutory_finance.ex:7903` | A real zero-PII verdict function exists — the pattern to copy for vaccine frames. |

## 3. Corrected WIT (aligned to the on-disk 2-param form)

```wit
package lith:infer-peripheral@0.3.0;

interface staged {
  /// Zero-copy read-only 64 KiB Arrow morsel descriptor. [ASSUMPTION: resource has no
  /// Rust/BEAM counterpart in any of 10 repos — grep morsel_slice/make_sub_binary = 0.]
  resource morsel-slice {
    len: func() -> u64;
    epoch: func() -> u64;
  }

  /// 64-byte #[repr(C, align(64))] staging row. Field order/widths = infer_peripheral.rs:62-71.
  record infer-candidate {
    regime-bitmask: u64,
    orrcf-len: u16,
    op-ordinal: u16,
    reserved: u32,          // must be 0 (NonzeroReserved 0xE541)
    orrcf-digest: list<u8>, // exactly 32 bytes (host-checked)
    schema-tag: list<u8>,   // exactly 16 bytes (SchemaTagMismatch 0xE545)
  }

  record subgoal-proposal {
    subgoal-bitmask: u64,
    fuel-cap: u32,          // a VALUE consumed by the host, not a resource the component reads
    orrcf-digest: list<u8>,
  }

  record ontology-delta {
    fault-code: u16,        // the 0xE5xx that faulted (trigger: fmam 0x0403 drift)
    delta-blake3: list<u8>, // digest of the candidate .ttl — the .ttl itself travels out-of-band
    orrcf-digest: list<u8>,
  }

  /// Vaccine = fixed-width only. No list<u8> carrier for TTL text (K14 fix): structural zero-PII.
  record counterexample-vaccine {
    falsified-invariant: u64,  // id of the broken invariant
    vaccine-blake3: list<u8>,  // 32-byte digest of the 1–10 KB negative constraint
    orrcf-digest: list<u8>,
  }

  /// Third lawful refusal allocation (O17 K7). Owner: infer_peripheral.rs:49-56.
  enum peripheral-refusal {
    s3-pass-forbidden,     // 0xE540
    nonzero-reserved,      // 0xE541
    missing-orrcf,         // 0xE542
    unknown-op-ordinal,    // 0xE543
    bad-frame-len,         // 0xE544
    schema-tag-mismatch,   // 0xE545
  }

  /// 2 params, as on disk (K1/K6 fix). Returns a CANDIDATE only — never an effect.
  quantize-regime: func(morsel-view: borrow<morsel-slice>, schema-tag: tuple<u64, u64>) ->
    future<result<infer-candidate, peripheral-refusal>>;

  /// fuel-cap is a value the HOST spends when it fans out; the component only echoes a subgoal.
  propose-subgoal: func(candidate: infer-candidate, fuel-cap: u32) ->
    future<result<subgoal-proposal, peripheral-refusal>>;

  /// Called only on an unmapped 0xE5xx (trigger: fmam ProcessSpcDrift 0x0403). Emits a DIGEST,
  /// never live Turtle — the candidate .ttl is courted by lith before anything is loaded.
  handle-page-fault: func(fault-code: u16, lineage-coord: u64) ->
    future<result<ontology-delta, peripheral-refusal>>;

  /// Sign-inverted: cannot return PASS (VERDICT_PASS_BIT = 1<<63 is cleared by the host gate).
  /// Emits a digest-only vaccine (K14 fix).
  propose-counterexample: func(active-rule-digest: list<u8>, frozen-frame: list<u8>) ->
    future<result<counterexample-vaccine, peripheral-refusal>>;
}

world exploit-peripheral {
  export staged;
}
```

## 4. Enforcement map (what actually enforces each seam today)

| Seam | Enforcement | Where |
| --- | --- | --- |
| Zero PASS verdict | **HARD** — host gate clears `VERDICT_PASS_BIT` | `infer_peripheral.rs:59, :129-131` |
| ORRCF mandatory | **HARD** — `MissingOrrcf 0xE542` | `infer_peripheral.rs:119-139` |
| Reserved-zero | **HARD** — `NonzeroReserved 0xE541` | same |
| Schema-tag isolation | **HARD** — 16-byte match, `SchemaTagMismatch 0xE545` | same |
| Blast radius B=1 | **HARD** — `exit(:refused)` disposable worker | `speculate_branches` (BEAM) |
| Deterministic baseline alongside heuristics | **HARD** — mandatory `baseline_frame` | `speculate_branches` |
| Zero-copy morsel | **ASPIRATIONAL** — `enif_make_sub_binary` has 0 hits in avec/lith (found only as an FFI decl in cgap `aq_slab.rs:429`) | — |
| Async `future<T>` | **CONTRACT ONLY** — WIT parses; 0 implementations in 10 repos; lith's emitter cannot express it | — |
| Page-fault handler | **ASPIRATIONAL** — trigger op exists (fmam 0x0403), handler does not | — |
| Fuel bound | **BY CONSTRUCTION** — the component executes nothing; the host spends fuel | §3 |
| Vaccine zero-PII | **STRUCTURAL** in v2 — no variable-width carrier | §3 |

## 5. Open items for the implementer (each with its falsifier)

1. **Register `0xE540..0xE545`** as the third refusal allocation in whichever crosswalk lith's anchor court pins. *Falsifier:* an anchor-court run must refuse if the enum in `infer_peripheral.rs:49-56` drifts from the registered names.
2. **Reconcile the two fact sources** (avec `ontology/infer-peripheral.ttl` has `future<T>` + `tuple<u64,u64>`; lith's has plain + `tuple<u8,u8>`). Pick one; the other must be deleted, not versioned. *Falsifier:* both `project_infer_peripheral.py --check` and lith's projector must pass on the single surviving source; a diff of the two TTLs after reconciliation must be empty.
3. **Either implement `morsel-slice` or drop the `resource`** — a WIT resource with no runtime counterpart is a claim without a thing. *Falsifier:* a grep for `morsel_slice` returning 0 hits must fail the drift gate.
4. **`enif_make_sub_binary` zero-copy law** (`ip:LawZeroCopySubBinary`, avec TTL :184-186) is declared and NOT-FOUND. *Falsifier:* a BEAM test asserting the sub-binary shares the parent's refc binary (no copy) — or the law is removed from the TTL.
5. **Budget re-derivation** (O18): the rank-k gate's 1,000 ns budget is unreachable (~210 ns/dim measured). The owner either re-derives the budget from measurement or the essay's number is corrected. *Falsifier:* the gate passes at the re-derived budget on a quiet host, and refuses at 50% of it.

## See Also

- `04-exploit-phase-llm-manifold-coprocessor.md` (the essay this corrects)
- fmam `ops/build-physics-lock.toml` — O14 (ground truth shapes), O17 (the 6 kills), O18 (the latency law)
- avec `wit/lith-infer-peripheral.wit` (generated, authoritative), `crates/avec-beam/src/infer_peripheral.rs`
