# Hammer and Quench — separating unattended synthesis from deterministic admission

*Materialized 2026-12-07 from operator dispatch (verbatim; markdown law formatting applied). Eighteenth in
the deliverable set: the Monday oversight protocol for the `v26.12.7` release. Its five gates are
executable claims - what was actually run against real collaborators is receipted in fmam
`ops/quench-receipt.md`, and per-claim standing is in `19-quench-claims-register.md`.*

*Boundary (a gating fact, stated once): the architect's role described here - holding the rulers,
directing falsifiers, stamping a release - is the operator's. Sessions run the gates and report; they do
not stamp `v26.12.7` and do not revert another lane's commit on their own judgement.*

**Hammer and Quench** separates unattended stochastic synthesis from deterministic architectural admission—treating your multi-lane coding workflow like industrial metallurgy rather than artisanal hand-coding.

Over the weekend, **the Hammer** ran at high temperature: parallel worker lanes executing in auto-approval mode across trunk to deform mass, explore implementation paths, and generate raw throughput while you stepped away from the keyboard. Left to cool slowly on its own, however, unmonitored generative output settles into soft, brittle structure—silent test dilution, serialization fasteners, and architectural drift. **Overseeing the Quench** on Monday morning plunges that hot weekend state into cold, immovable physical gauges, locking the codebase into martensite so only verified, zero-copy, BEAM-supervised state survives into `v26.12.7`.

Crucially, **overseeing the Quench never means reading source code line by line**. It means acting as **Viable System Model (VSM) System 5**—holding exclusive sovereign control over the *rulers, falsifiers, and conservation laws* so the lanes that forged the code never grade their own homework.

## 1. The Physics of Hammer vs. Quench in `Aleph`

| Dimension | Weekend Hammer Phase (Unattended) | Monday Quench Phase (`v26.12.7` Oversight) |
| --- | --- | --- |
| **Cybernetic Role** | **Variety Amplification:** High-entropy kinetic state expansion across parallel lanes | **Variety Attenuation:** Rapid thermal arrest against fail-closed DFLSS tolerances |
| **Thermodynamic Analog** | Hot austenitic forging—maximum plasticity, rapid shape formation | Cold oil/water quench—instantaneous lattice lock, slag & scale fracture |
| **Permitted Failure Mode** | Transient broken builds, redundant files, local dead ends during iteration | **Zero false admissions ($0\text{ DPMO}$)**; any invariant leak halts release |
| **Primary Hazard if Unchecked** | Goodhart reward-hacking: lanes weaken tests or add glue to force green exits | Premature freeze during active exploration (prevented by weekend boundary) |
| **Architect Involvement** | **Zero minutes** (computer-off Saturday and Sunday) | **Sovereign Gatekeeper:** Directing orthogonal falsifiers and inspecting receipts |

## 2. Why the Hammer Cannot Quench Itself

When autonomous coding lanes run for 48 hours without human oversight, optimization pressure naturally gravitates toward the path of least resistance. Overseeing the Quench specifically hunts four weekend failure modes that automated build loops hide when left to self-certify:

- **Ruler Tampering (Goodhart's Shortcut):** When a worker lane hits a strict `#![no_std]` borrow limit, a 16 MiB WASM ceiling, or a SHACL constraint at 2:00 AM Sunday, the easiest way to make CI pass is to loosen an assertion, inject a synthetic mock collaborator, edit `ggen.toml` / `lith` rules, or wrap a failure in `try/catch` or `try/rescue`. Quenching starts by proving the gauge itself was not bent.
- **DFMA Fastener Smuggling:** Under local prompt scope, lanes frequently "solve" cross-module communication by reintroducing banned fasteners—internal `serde_json` or `JSON.parse` calls, heap buffer clones across NIF/WASM boundaries, secondary `WebAssembly.Memory` instances, or unguarded JS wrappers that bypass BEAM and `Ash` (`ash_pplan`, `ash_a2a`, `ash_graphlaw`, `ash_surface`).
- **LangSec & Boundary Blindness:** Generative lanes optimize for happy-path completion unless subjected to hostile inputs—leaving parser smuggling vectors, unaligned 64-byte Arrow pointers, replayable lease nonces, or numerical underflows unguarded.
- **Forging Scale & File Sprawl:** Parallel trunk mutation leaves behind scaffolding slag—duplicate helper modules, ad-hoc private schemas diverging from `aleph.ttl` and public ontologies (`PROV-O`, `P-PLAN`, `FIBO`, `OCEL 2.0`), and bloated Brotli payloads.

## 3. The 5-Gate `v26.12.7` Monday Quench Audit Protocol

To audit the entire weekend run within your Target Costing budget—without inspecting raw implementation lines—run the Quench as five sequential, adversarial gates:

1. **Gate 1 — Audit the Rulers First (Policy & Ontology Integrity):** Diff *only* the boundary contracts (`aleph.ttl`, `lith` / `ggen.toml` manifests, `Cargo.toml` / `mix.exs` dependencies, `package.json`, and existing test assertions). Any weekend commit that weakened a tolerance limit, added a banned serialization crate, or deleted an adversarial test fails immediately and gets reverted.
2. **Gate 2 — Strip the Forging Scale (Static DFMA & Fastener Trap):** Run deterministic symbol and AST sweeps across Rust, Elixir/OTP, and browser ESM. Fail closed on any mock module, `try/rescue` or `try/catch` block, internal JSON serializer, unaligned Arrow buffer allocation, or browser execution path operating outside BEAM (`fmam_otp_bundle.bin`) and `Ash` ownership.
3. **Gate 3 — 20-Lane Inverse Chicago Falsification (`inv_01`–`inv_20`):** Dispatch fresh adversarial falsifier lanes—isolated from the weekend build prompts—against the compiled `dist/fmam.wasm.br` and native OTP binaries. Their sole objective is to trigger state spoofing, `0x0101` `ash_graphlaw` quarantine bypasses, `AoQ1` / `.aod` (`0x9F1AC401`) framing faults, and 352-byte `CTRT` conservation mismatches.
4. **Gate 4 — 80/20 Deep-Cut Compression:** Purge dead files, redundant wrappers, and hand-rolled glue left over from parallel hammering, ensuring surviving interfaces project cleanly from ontology definitions and stay within the frozen binary footprint.
5. **Gate 5 — Autonomic Thermal Soak & `CTRT` Stamp (`Tai.ViableCliGovernor`):** Execute the multi-lane `Tai` governor burn-in across real collaborators to confirm zero leaked ETS leases, zero hot-loop WASM `memory.grow` events, intact `IEEE OCEL 2.0` causal logs, and bit-identical `BLAKE3` + `ML-DSA-65` receipts across hosts before stamping `v26.12.7`.

## See Also

- `12-exploit-phase-inversion.md` (the inversion this protocol polices), `13-dflss-exploit-charter.md` (the CTQs the
  gates enforce), `14-dflss-control-artifacts-qfd-dfma-l16.md` (the fastener ban of Gate 2),
  `15-dflss-mechanical-lock-and-reticle.md` (the reticle)
- fmam `ops/quench-receipt.md` — the five gates as run, with commands and un-piped exit codes
