# lith ERRC gap list — Raise/Create lanes for sac-f4's lock

Standing: PASS

*Fold, don't run (2026-12-06): the read-only run `wf_75c64838-89b` yielded the shared 429 budget at 28/205 (14 dead).
Eliminate/Reduce overlap sac-f4's 80 explorers and are NOT sent. These 99 lanes are the lens their
`errc-lock` lacks: **gates-as-compositions and law-application**. They execute under their run's lock +
skeptic + court tail as a follow-on wave — same contract as register skeleton `b856ba2e6`
(`10-lith-errc-register.md`): every finding carries cited `file:line`, a proposed-but-unapplied diff,
a falsifier, effort/risk; `[IN-FLIGHT]` rows discounted, never re-skepticed.*

**Fallback:** if the fold wave dies before these are scoped, `wf_75c64838-89b` resumes from cache
(`resumeFromRunId`), gated on the lock-owner's run state, not the clock.

Lane count is exact by construction: 50 Raise + 49 Create, extracted line-by-line with a parse-or-throw
contract (a first regex pass silently dropped 4 lanes whose task text contained an apostrophe — a gap
list that omits lanes is the no-silent-caps failure; caught by counting entry lines against the JSON).

Each lane: READ-ONLY on `/Users/sac/lith`; re-derive from disk; a claim not re-derivable is UNVERIFIED.

## Raise (50 lanes)

fmam O-series laws the Raise wave applies to lith (ops/build-physics-lock.toml): O8 ExCk comparator · O11 clock-before-lock · O18 unreachable budget · O22 coverage-scope · O23 no pooled p99 · O54 subset≠complete · O58 loud-skip

| # | lane | task |
|---|---|---|
| 1 | `gate without refusal` | Justfile recipes named gate/court/check that cannot fail (no exit path with !=0) - vacuous gates |
| 2 | `court without mutation` | courts (tests) that never mutate a fact and assert refusal (non-vacuity law: every court needs a positive control) |
| 3 | `anchor pins stale` | # ANCHOR pins not covered by anchor_court (the court exists - which pins escape it?) |
| 4 | `sha-less receipts` | receipts lacking sha==HEAD or command or un-piped exit code (receipt law) |
| 5 | `standing vocab` | receipt standing values outside ALIVE/PARTIAL_ALIVE/PASS/BLOCKED/UNVERIFIED/PARTIAL |
| 6 | `clock-in-lock` | any gate that starts its stopwatch AFTER a lock/flock acquisition (O11 law) - rg Instant::now / perf_counter placement |
| 7 | `pooled p99` | any p99/latency stat computed across heterogeneous modes without per-cohort breakdown (O23 law) |
| 8 | `batch-mean tail` | p99 derived from batch means (W08:186) |
| 9 | `budget unreachable` | any budget/SLA constant the measured value can never meet (O18 rank-k style) or always trivially meets (vacuous) |
| 10 | `missing mutant court` | a court with only positive assertions (no paired falsifier) - the NC-06 law |
| 11 | `weak assert` | asserts that pass on the wrong failure (Ok(_)\|Trap(_) patterns; assert!(x.is_ok()) without the shape) |
| 12 | `sleep in test` | Process.sleep / thread::sleep / std::thread::sleep in tests outside an audited poll (no-sleep law) |
| 13 | `unwrap in prod` | .unwrap()/.expect()/panic! on external input in src (no-overclaiming-rust law) |
| 14 | `mock in test` | mockall/Mock/*/mock_* in tests (Chicago law: mocks banned by default) |
| 15 | `skip in test` | #[ignore]/@tag :skip/test.skip in tests (vacuity law) |
| 16 | `todo in prod` | todo!/unimplemented! in non-test src |
| 17 | `hedge comment` | comments admitting incomplete work (ANTI-LLM-HEDGE) |
| 18 | `dead alt` | _v2/_alt/_fixed/_working identifiers (dead-alternative law) |
| 19 | `victory word` | "done\|complete\|production-ready\|fully" in code/docs without a receipt (ANTI-LLM-VICTORY) |
| 20 | `sha hardcoded` | hardcoded BLAKE3/SHA digests in src that should be computed (receipt-cheat law) |
| 21 | `count hardcoded` | hardcoded counts (N courts, M tests) in src/docs instead of derived (rot-by-construction - the lith corpus court defect sac-f4 just fixed) |
| 22 | `env unvalidated` | env::var reads with unwrap_or_default() hiding a meaningful failure |
| 23 | `result swallowed` | .ok() / let _ = on a meaningful Result in src |
| 24 | `partial compare` | == comparisons on f64 without tolerance in tests (flaky) |
| 25 | `time dependent` | tests depending on wall-clock now() without injection (flaky under load) |
| 26 | `order dependent` | tests depending on map/iteration order |
| 27 | `shared state` | tests sharing ETS/global state without async:false (the F8 flake class) |
| 28 | `port hardcoded` | tests binding fixed ports (collision class) |
| 29 | `tmp not cleaned` | tests writing outside tmpdir / not deleting scratch (lease law) |
| 30 | `path hardcoded` | absolute /Users/sac paths in src or tests (the ring0/1 topology law) |
| 31 | `secret in tree` | keys/tokens/.env in tree or history (report only; never print the value) |
| 32 | `gitignore gap` | generated dirs (_build*, target-*, __pycache__, .lith/stage*) not gitignored |
| 33 | `dep unpinned` | dependencies without =version where the law pins (frozen-duckdb =2.0.2 class) |
| 34 | `lockfile drift` | Cargo.lock vs Cargo.toml version skew (the verify-sku class) |
| 35 | `toolchain drift` | rust-toolchain vs CI\'s toolchain |
| 36 | `feature unification` | dev-deps enabling features that invalidate cached artifacts (the cargo trap #3) |
| 37 | `rerun-if-changed gap` | build.rs without cargo:rerun-if-changed for every input it reads |
| 38 | `mtime rewrite` | projectors/generators that rewrite files whose bytes did not change (the unconditional-overwrite trap #5) |
| 39 | `subprocess in test` | cargo/elixir/mix spawned inside tests (cold-boot cost) |
| 40 | `max_cases unset` | ExUnit max_cases left at default (the O10 saturation class) |
| 41 | `consolidated? no` | >3 integration test binaries per crate (the link-time class) |
| 42 | `refusal untested` | a refusal code emitted in src with no test asserting it |
| 43 | `ledger untested` | residue/seal ledger invariants (monotone cap, every file classified) with no failing test when violated |
| 44 | `fixed point scope` | fixed-point comparator excludes dirs it should not (or includes .beam artifacts - O8) |
| 45 | `one-kernel drift` | two fact sources for one contract (lith vs avec infer-peripheral TTLs; wit vs ttl types) |
| 46 | `gate not in CI` | Justfile gates that exist but no .github/workflows job runs |
| 47 | `hook not executable` | git hooks present but not +x (fmam\'s pre-commit was ignored for exactly this) |
| 48 | `unchecked exit` | scripts reading $? after a pipe (rc of the pipe, not the command) |
| 49 | `missing negative control` | SHACL/SPARQL gates with no known-bad input that must be refused |
| 50 | `warn not deny` | clippy lints at warn that the law says -D (rust-code rule) |

## Create (49 lanes)

composition-first (operator law: invent only on a falsifier) — each Create names the EXISTING fmam/lith primitive it composes; never a new mechanism where one lives

| # | lane | task |
|---|---|---|
| 1 | `composition-first` | for each top-10 finding from waves 1-3 you can see (git log the repo), name the EXISTING primitive that composes to fix it (operator law: invent only on a falsifier) |
| 2 | `claims graph reuse` | the fmam claims.ttl + SHACL pattern (O-series) - what lith claim set should be modeled the same way (its receipts register, its gates register) |
| 3 | `refusal crosswalk gate` | a court refusing 0xE5xx drift between lith refusal.ttl, fmam-abi lib.rs:62-85, and avec 0xE540 - the crosswalk exists in fmam docs; lith needs the court |
| 4 | `exck comparator` | a semantic-chunk BEAM comparator (O8) as a lith court test design |
| 5 | `projection gate` | fibo_projection_gate.py pattern generalized: any SHACL sh:in that is a copy of a source of truth needs a drift gate |
| 6 | `snapshot freshness` | the freshness-gate pattern generalized to every pinned upstream artifact (pins rot) |
| 7 | `coverage scope line` | every gate that verifies a subset should print its coverage (the O22/54 law) - which lith gates need it |
| 8 | `loud-skip convention` | which lith gates need an offline/environment exit-3 path (the O58 law) |
| 9 | `work-order ttl` | model waves 1-3 findings as RDF work orders (sj:WorkOrder / lith:ResidueRow) for the ledger - propose the shape |
| 10 | `errc register` | an ERRC register ontology (Eliminate/Reduce/Raise/Create as classes) so findings are queryable, not markdown |
| 11 | `anchor court additions` | new # ANCHOR pins this audit establishes (exact file:line) - propose them |
| 12 | `claims-court additions` | new SHACL rules for lith claims (which laws from this audit are shape-expressible) |
| 13 | `mutation court gen` | a generator that derives one mutant per projected fact (the shim_court law) - does lith have it; propose the gap |
| 14 | `cohort gate` | a just p999-cohorts gate for lith (fmam has the pattern) - the four cohorts, per-mode |
| 15 | `receipt-of-receipts` | an index of every receipt lith gates rely on (path/command/standing) - propose |
| 16 | `dead-code gate` | a just eliminate-gate that fails on any dead fn/dep/feature this audit found (so Eliminate findings cannot regress) |
| 17 | `residue falsifier gate` | fail on Irreducible rows lacking a mechanical falsifier |
| 18 | `pending-cap ratchet test` | a test that pendingSlocCap only decreases (is it already there? verify) |
| 19 | `one-kernel test` | a test asserting lith and avec project the SAME contract from their own facts (byte-identical WIT) |
| 20 | `clock-law lint` | a lint (rg-based gate) refusing Instant::now after a lock acquisition in gate scripts |
| 21 | `pooled-p99 lint` | a lint refusing p99 across modes without a cohort split |
| 22 | `hardcoded-digest lint` | a lint refusing 32/64-hex literals in src (receipt-cheat) |
| 23 | `hardcoded-count lint` | a lint refusing count literals that a build step can derive |
| 24 | `path-topology lint` | extend the ring0/1 turnstile to tests/ and scripts/ (does it cover them?) |
| 25 | `gitignore-drift gate` | a gate refusing untracked artifacts that match generated patterns |
| 26 | `lockfile-skew gate` | the verify-sku class for lith (Cargo.lock vs manifest versions across members) |
| 27 | `hook executable gate` | a gate refusing non-executable hooks |
| 28 | `pipe-rc lint` | a shell lint refusing `$?` after a pipe in scripts/*.sh |
| 29 | `coverage of anchors` | anchor_court covers which .ttl? list uncovered files |
| 30 | `ci gap closure` | propose the workflow job for each Justfile gate not in CI |
| 31 | `receipt schema` | does lith validate receipts against a schema (fmam has receipt.schema.json)? propose |
| 32 | `standing lint` | a receipt-standing lint for lith (the closed vocab law) |
| 33 | `work-order → branch` | how a lith:WorkOrder becomes a lane brief automatically (compose with the fan-out doctrine) |
| 34 | `errc→composition ranking` | rank this audit\'s Creates by (ALIVE gain)/cost using the DfCM method - which 5 first |
| 35 | `dead-allow removal` | a codemod (propose, not run) removing dead #[allow]s with the lint-list proof |
| 36 | `test-hub consolidation` | the exact tests/court.rs hub per over-split crate (list files to merge) |
| 37 | `dep decoupling` | for the >30-dep crates: which deps are only used in one fn (move behind a feature) |
| 38 | `threshold centralization` | propose metadata/build_budget.toml for lith with every scattered threshold |
| 39 | `ontology constant projection` | the list of hardcoded IRIs/paths that ontology already names - project them |
| 40 | `shared read-only target` | the E19 base-target lease design for lith lanes (the CoW-converges problem) |
| 41 | `slot rotation` | bounded N slot rotation for /tmp courts (the disk ratchet) |
| 42 | `claims→PRD feed` | NEXT-PRD-CORRECTIONS pattern for lith: which essay numbers lith\'s PRD cites unreceipted (use lith\'s register) |
| 43 | `refusal detail record` | a unified RefusalDetail (fmam has one) for lith 0xE530+ - propose the wire layout |
| 44 | `anchor to upstream` | anchors pinning fmam-abi lib.rs:62-85 names (already) - plus 0xE540 range + INFER_OFF layout |
| 45 | `residue oracle class` | Oracle rows: which files read upstream siblings (../) - propose pinning their source SHA in the ledger |
| 46 | `xcomp rank-k budget` | the rank-k gate budget re-derivation (O18) - propose the formula from ~210 ns/dim |
| 47 | `cross-kernel oracle` | the fmam cross-kernel pattern (wafer witness != PQC-authenticated) - does lith need the same for its ABI records |
| 48 | `claims court in constitution` | lith has claims-court wired; which O-series laws are NOT yet shape rules there |
| 49 | `receipt of this audit` | the exact receipt file this audit should write (path, fields, standing) |

## See Also

- `10-lith-errc-register.md` (contract) · fmam `ops/build-physics-lock.toml` (O-series) · lith `errc-lock.toml` (destination)
