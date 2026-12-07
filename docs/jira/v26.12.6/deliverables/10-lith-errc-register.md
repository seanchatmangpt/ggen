# lith ERRC Register — read-only audit, findings as work orders

Standing: PASS

*Operator dispatch 2026-12-06: "restart by ultracode fan out launching 200 agents to ERRC improve ~/lith".
Run `wf_75c64838-89b`: 205 read-only lanes (Eliminate 54 · Reduce 52 · Raise 50 · Create 49) + 2 adversarial
skeptic votes per finding. Subject: `/Users/sac/lith` @ `ea9ad41` (sac-f4's checkout; a third session's
wave live in it). **Zero writes to the tree** — Eliminate/Reduce/Raise/Create are all writes, and the
checkout is not mine; every finding below is a work order the owner lands.*

## Integration contract (agreed with sac-f4, recorded in lith `c3540a9`)

- This register is **input** to lith's own ERRC run (`wf_bbed4f67-2bb`), not a second audit:
  Eliminate/Reduce → `errc-lock` as input to the X-lanes; Raise/Create → the gates queue behind the
  with-encoder alignment slice. Neither session launches further.
- **IN-FLIGHT rule:** a finding whose cited file is in `git status` at audit time is tagged
  `[IN-FLIGHT]`, **discounted** at integration, and re-verified after the third session's wave drains —
  never re-skepticed. Expected for residue/ledger/shim-court rows; not a defect.
- Timing: lanes read the tree AFTER sac-f4's `f6ec9f6` (dup `SCHED_CONSTS` removed, 22:01:36 PST;
  launch ~22:05) — no finding is an artifact of the broken snapshot.

## Verification law for every row

| column | meaning |
|---|---|
| `votes` | 2 adversarial skeptics re-derived the evidence read-only. `2/2` CONFIRMED · `1/2` SPLIT (one refuter) · `0/2` REFUTED (dropped, listed in §Refuted) |
| `evidence` | the `file:line` or `commit:file:line` the finding rests on |
| `proposedDiff` | the exact change — a sketch, NOT applied |
| `falsifier` | the command/court that proves the finding wrong OR proves the fix worked |
| `effort / risk` | S/M/L · low/med/high; `high` = the change could remove a used capability (conservation check failed or split) |

## Summary — resolved by fold (2026-12-06)

The read-only run was **folded, not run**: it yielded the shared 429 budget at 28/205 (14 lanes dead to the
wall) to the lith owner's own ERRC run, which has the apply-and-court tail. Resolution chain:
`wf_75c64838-89b` stopped → gap list `11-lith-errc-gap-list.md` (99 lanes: 50 Raise + 49 Create, exact by
parse-or-throw, independently re-counted by the owner from the table rows) → materialized by sac-f4 as a
**parked follow-on wave** (lith `2bf36e2`, `/tmp/lith-100/errc-gaps.js`: 99 Explore lanes + 25 skeptic
verifiers + a gap synthesizer writing `docs/errc-gaps-census.md`), launching only when their main run drains —
one fleet at a time on the budget. Eliminate/Reduce (overlapping their 80 explorers) were not sent.

The owner strengthened the Create lens: each proposal must NAME the existing primitive with its `file:line`
— **an invention where a primitive lives is a lane defect.** That constraint is now the contract.

The phase sections below stay empty by design: findings land in lith's `docs/errc-gaps-census.md` under
the owner's lock, not here. This run remains the cache fallback if the gap wave dies before launching.

## Eliminate

_(harvest)_

## Reduce

_(harvest)_

## Raise

_(harvest)_

## Create

_(harvest)_

## Refuted (killed by skeptics — do not re-propose without new evidence)

_(harvest)_

## See Also

- fmam `ops/build-physics-lock.toml` — the O-series laws the Raise wave applies to lith (O8, O11, O22, O23, O54, O58)
- lith `docs/errc-census.md` + `errc-lock.toml` — sac-f4's lock, where Eliminate/Reduce merge
