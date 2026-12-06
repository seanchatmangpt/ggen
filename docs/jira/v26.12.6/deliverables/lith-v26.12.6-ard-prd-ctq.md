# lith v26.12.6 — ARD, PRD, and DfLSS CTQ Matrix

*Materialized 2026-12-06 from operator dispatch (verbatim). H1-matched per markdown law; source content unchanged.*

## PRD — Release `v26.12.6`

- **Document Authority:** `lith.toml` + `ontology/workspace.ttl` | **Toolchain Pin:** Rust `1.98.0` (`#![no_std]` wafer default) | **Fixed-Point Receipt Baseline:** `blake3:b7f6b3c9…` (199 byte-identical files)
- **Product Mission:** Eliminate hand-written cross-runtime glue, string templates, JSON manifests, and synthetic mock testing by projecting bit-identical Rust, Elixir/BEAM, and WebAssembly production substrates directly from W3C RDF/Turtle ontologies — governed by a mechanical self-hosting fixed point and monotone SLOC conservation laws.
- **Target Operators & Buyers:**
  1. Sovereign & Defense Mission Integrators requiring deterministic, air-gapped, CMMC Level 2 / ITAR-ready autonomy guardrails with cryptographic execution receipts.
  2. Regulated Enterprise Platform Teams (Am Law 100, FinTech, Life Sciences) executing cloud migrations (AWS-to-Azure / CMK / HYOK) and zero-copy analytics without schema drift.
  3. Hyperscaler ISVs shipping metered private offers across AWS EDP, Azure MACC (`FMUM` 280B witness), and GCP Marketplace SaaS.

### Functional Requirements (FR) & Non-Goals

| ID | Capability | Mandatory Acceptance Criterion (`v26.12.6` Exit Gate) |
| --- | --- | --- |
| FR-01 | **Fail-Closed Reticle Admission (`lith admit`)** | Pre-parse `lith-langsec` byte/depth bounds followed by `graphlaw` Turtle + SHACL + native SPARQL admission. Unbound cells, missing `ORDER BY` clauses, or cyclic crate ports refuse with typed `LITH-RES-*` / `LITH-PRJ-*` codes. |
| FR-02 | **Self-Checking Meta-Binder (`lw:TypedBinder`)** | Generates `crates/lith-selfhost/src/bindings.rs` from `ontology/bindings.ttl`. Carries its own body BLAKE3 digest; running `lith project` with a stale binary refuses immediately with `LITH-PRJ-007`. |
| FR-03 | **Tri-Substrate Wire Projection** | Single `ontology/abi-morsel.ttl` reticle projects five canonical records (`MorselHeader` 64B, `AffidavitShadowTrailer` 352B, `SealedMorselEnvelope` 448B, `UsageMeterState` 240B, `AodShadow` 352B) simultaneously to `#![no_std]` Rust `repr(C)`, Elixir (`morsel_abi.ex`), and WAT (`morsel_abi.wat`). |
| FR-04 | **Canonical `0xE5xx` Refusal Crosswalk** | `0xE501..0xE507` match upstream `~/fmam/crates/fmam-abi/src/lib.rs:65-84` (`0xE501 = RefusedUnknownOp`) verbatim; `0xE51x` = `planlaw`, `0xE52x` = `affidavit`, `0xE53x` = `lith`-local refusals. |
| FR-05 | **Two-Stage Self-Hosting Fixed Point** | `just self-host-fixed-point` builds Stage-1, projects `.lith/stage1`, compiles Stage-2 in isolated `.lith/target` (verifying 100% member recompilation), projects `.lith/stage2`, proves `diff -ru` exit `0`, and passes Stage-2 `cargo test --workspace --no-fail-fast`. |
| FR-06 | **Monotone Residue Ratchet (`lith seal`)** | Every file under `crates/` is classified in `ontology/residue.ttl` as `Projected`, `Irreducible` (TCB engine/kernel with mechanical falsifier), `Oracle`, or `Pending`. `res:pendingSlocCap` (`<= 6,221` baseline) may only decrease via real `~/` upstream ports or new projections — bulk `Irreducible` sweeps on domain crates are forbidden. |
| FR-07 | **Stage-0 Quarantine & Sub-5,000 ms Gate** | `lith-quarantine` rejects `ggen.toml`, `ea.graph.json`, `skip-ea-admission`, merge markers (`<<<<<<< GENERATED`), JSON configs, and unexempted code literals in `.ttl`. Incremental `frozen-gate` executes in less than 5,000 ms. |

**Explicit Non-Goals:** Supporting legacy hand-written schemas; emitting Tera/Jinja string templates; shipping Python in runtime or loopback artifacts (`smalt`); running probabilistic LLM inference inside admission or hot-path execution; tolerating mock objects or `try/catch` error swallowing.

## ARD — Release `v26.12.6`

### State Conservation & Timing Invariants

Every admitted compilation and runtime state transition across the `lith` foundry and downstream `aleph`/`avec` substrates obeys the Chatman Equation:

$$\Delta S_{\text{admitted}} + \mathbf{\Phi}_{\text{lease}} \equiv \mathbf{R}_{\text{receipt}} \pmod{\mathbf{\Sigma}_{\text{PQC}}}$$

Hot-path cross-product evaluation eliminates serialization, IPC, and lock contention via **TRIZ Separation in Condition and Space** — BEAM/OTP actors (`aleph`) supervise fault boundaries and monotone ETS memory leases ($\mathbf{\Phi}_{\text{lease}}$) on the control plane, while stateless `#![no_std]` Rust SIMD kernels read immutable 64-byte cache-aligned Apache Arrow slices (`avec`) on the data plane:

$$T_{\text{cross-product}} = \max_{i} T_{\text{L1-SIMD}, i} \quad \text{where } T_{\text{serialize}} = 0,\; T_{\text{IPC}} = 0,\; T_{\text{lock}} = 0$$

### Foundry-vs-Wafer Split & Four-Plane Architecture

1. **Plane 0 — Foundry Trusted Computing Base (built via `just build-foundry`):**
   - **`lith-langsec` & `lith-quarantine`:** Pre-parse byte/depth/token admission (`MAX_BYTES = 1 MiB`, `MAX_DEPTH = 32`) and Stage-0 contraband classifier.
   - **`lith-reticle`:** Deterministic W3C Turtle/SHACL/SPARQL admission over `graphlaw::sparql::NativeSparqlEngine`.
   - **`lith-emit-rust`, `lith-emit-beam`, `lith-emit-wasm`:** Typed AST projectors (`proc_macro2` → `syn::parse2` → `prettyplease`) covering `MorselAbi`, `RefusalVocab`, `RefusalEnum`, `ConstTable` (including bit-exact `f64::from_bits` and `Default` constructors), `QuarantineRules`, `WireTable`, `MarketParseTables`, `MarketFsm`, `BeamDecoder`, and `WasmTables`.
   - **`lith-selfhost` & `lith-cli`:** Foundry driver, `kernel.rs` cardinality/completeness primitives, stale-projector guard (`LITH-PRJ-007`), and `lith seal` BLAKE3 ledger verifier. Isolating `cargo build --release -p lith-cli` prevents broken wafer projections from deadlocking compiler regeneration.
2. **Plane 1 — Binary Wire & Cryptographic Receipt Substrate:**
   - **`SealedMorselEnvelope` (448B = 7 × 64B, `align(64)`):** Composes the 64B `MorselHeader` (`magic = 0x4C49_5448_3236_3132` / `"LITH2612"`, `lease_epoch`, `phase_mask`, `row_count`, `refusal_code`, `domain_flags`, 32B `receipt_anchor`), the 352B `AffidavitShadowTrailer` (`payload_digest`, `lease_epoch`, `transition_seq`, 16B `nullifier_tag`, 32B `folded_receipt`, 256B `pqc_seal`), and a mandatory all-zero 32B alignment pad.
   - **Constant-Time & Quarantine Boundary:** Tag and anchor checks execute branchless XOR/OR-fold (`ct_eq_32`). Legacy `FNV-1a32` (`RepopIngress`, 60B span) is strictly quarantined to legacy frame ingress and prohibited from sovereign `lith-receipt` / `lith-court` verification.
3. **Plane 2 — Wafer Domain Kernels & Sibling Capital Integration:**
   - **Process & Schedule Law:** `lith-sched` (Kingman/AIMD utilization clamp `[0.20, 0.92]`), `planlaw-ocel` / `planlaw-powl` integer-only partial-order conformance (retiring `wasm4pm-conform`), and `lith-ks` staged kill-switch turnstiles.
   - **Commercial & Cloud Loopback:** `lith-market` (29-transition GCP entitlement FSM, AWS EDP / Azure MACC private offers, 280B `FMUM` witness, Monday UTC settlement clock) and `lith-smalt` (Python-free Elixir/Erlang Azure SDK/API parity).
4. **Plane 3 — Zero-Mock Chicago & Adversarial Verification Lattice (`lith-court`):**
   - **`shim_court`:** Mutates single RDF facts in temporary repo copies and asserts exact file-blast-radius changes or typed `LITH-PRJ/RES` refusals, followed by byte-exact BLAKE3 restore.
   - **Live Cross-Runtime Oracles:** Pipes Rust `receipt::seal_envelope` bytes directly into live `elixir` (`morsel_abi.ex`) and `wasmi` (`morsel_abi.wat`) processes.
   - **`anchor_court`:** Verifies every `# ANCHOR: ~/repo/file:line :: snippet` in `ontology/*.ttl` against live sibling sources.

## DfLSS VOC-to-CTQ Transfer Function Matrix (`v26.12.6`)

| ID | Voice of the Customer (VOC) | CTQ Metric | Transfer Function $Y = f(X_1, X_2, \dots)$ | Target | USL / LSL (Fail-Closed Spec Limit) | Verification Court (`Justfile` Gate) |
| --- | --- | --- | --- | --- | --- | --- |
| CTQ-1 | "Generated code must never drift from ontologies or depend on compiler build state." | Two-Stage Self-Host Fixed-Point Bit Divergence ($\Delta_{\text{FP}}$) | $\Delta_{\text{FP}} = \text{HD}\big(\text{BLAKE3}(P(T)),\;\text{BLAKE3}(P(P(T)))\big)$ | $0$ bits | USL: $0$ bits (100% crate recompile in `.lith/target`) | `just self-host-fixed-point` (`scripts/fixed_point.py`) |
| CTQ-2 | "Multi-agent coding lanes stall if CI gates take minutes to validate." | Incremental Constitutional Gate Wall-Clock ($T_{\text{gate}}$) | $T_{\text{gate}} = T_{\text{admit}} + T_{\text{quarantine}} + T_{\text{frozen-check}}$ | $1{,}800$ ms | USL: $5{,}000$ ms | `just frozen-gate` (`lith-frozen`) |
| CTQ-3 | "Rust, BEAM, and WASM services silently corrupt state when struct offsets diverge." | Cross-Substrate Wire Offset & Decode Discrepancy ($\Delta_{\text{ABI}}$) | $\Delta_{\text{ABI}} = \sum_{r} \big(\lvert \text{Off}_{\text{Rust}} - \text{Off}_{\text{BEAM}} \rvert + \lvert \text{Off}_{\text{Rust}} - \text{Off}_{\text{WASM}} \rvert\big)$ | $0$ bytes | USL: $0$ bytes across all 5 ABI records | `lith-court` + `lith-emit-beam` (`elixir`) + `lith-emit-wasm` (`wasmi`) |
| CTQ-4 | "Tests that pass when ontologies or operators break are security theater." | Shim & Mutant Non-Vacuity Survival Rate ($S_{\text{vac}}$) | $S_{\text{vac}} = 1 - \frac{N_{\text{killed\_shims}} + N_{\text{killed\_mutants}}}{N_{\text{total\_injected}}}$ | $0.0\%$ | USL: $0.0\%$ (100% shim flip & mutant kill) | `cargo test -p lith-selfhost --test shim_court` |
| CTQ-5 | "Hand-written glue code accumulates technical debt and review risk." | Monotone Pending Residue SLOC ($L_{\text{pending}}$) | $L_{\text{pending}}(t) = \sum_{f \in \text{Pending}} \text{SLOC}(f)$ | $\to 0$ SLOC | USL: $\le L_{\text{pending}}(t-1)$ (`6,221` cap; $0$ empty sweeps) | `lith seal --check` (`LITH-RES-*`) |
| CTQ-6 | "Upstream repo upgrades silently invalidate downstream assumptions." | Broken Upstream Source Anchor Count ($E_{\text{anchor}}$) | $E_{\text{anchor}} = \sum_{a} \mathbb{I}\big(\text{slice}(a) \neq \text{expected}(a)\big)$ | $0$ | USL: $0$ broken anchors across 31+ `.ttl` files | `just anchor-court` (`scripts/anchor_court.py`) |
| CTQ-7 | "Zero-copy hot paths cannot tolerate GC pauses, heap copies, or unaligned loads." | Envelope & Arena Cache-Line Alignment ($A_{\text{mem}}$) | $A_{\text{mem}} = (\text{addr} \bmod 64) + T_{\text{serialize}} + T_{\text{lock}}$ | $0$ | USL: $0$ (`align(64)`, `#![no_std]` clean) | Compile-time `const` asserts + pointer-offset oracle in `lith-abi` |

## See Also

- `02-dow-fy27-sbir-quad-chart.md` (same directory)
- `03-hbr-software-lithography-essay.md` (same directory)
