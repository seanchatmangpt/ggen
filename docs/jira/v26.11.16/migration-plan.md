# ggen (teleport) migration plan v26.11.16

Standing: UNVERIFIED

## Identity
- Path: /Users/sac/teleport/ggen
- Remote: https://github.com/seanchatmangpt/ggen.git
- Branch: master@f7b2144 tracking origin/master ; last commit 2025-11-15 ; 570 commits ; 53 MB
- Languages/build: Rust / cargo (Cargo.toml, crates/, benches/)
- Nested repos: none

## Observed state
- Dirty 88: all deletions under .claude/agents/** (agent prompt files removed from tree)
- Untracked 0; ahead 0 / behind 0; stash 0; unpushed branches 0
- No target/ present; no submodules

## What it is
An older checkout of ggen, the RDF/ontology-driven code generator. The canonical ggen
checkout lives elsewhere (this one is under teleport/ and a year stale).

## Classification
DORMANT (census agrees). Likely a duplicate of the primary ggen repo.

## Migration risk
LOW. Everything committed is on origin/master; the 88 dirty entries are deletions of
.claude/agents files, not new work.

## Recommended action
DELETE-AFTER-VERIFY
1. `cd /Users/sac/teleport/ggen && git status --porcelain | grep -v '^ D' ` — confirm only
   deletions are pending.
2. DECISION: confirm the primary ggen checkout (e.g. /Users/sac/ggen) is ahead of f7b2144.
3. `rm -rf /Users/sac/teleport/ggen`; re-clone https://github.com/seanchatmangpt/ggen.git if needed.

## First commands on the new machine
`cargo check --workspace` (only if re-cloned).

## See Also
- /Users/sac/docs/jira/v26.11.16/README.md (master index)
