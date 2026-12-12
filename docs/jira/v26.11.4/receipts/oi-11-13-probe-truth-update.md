# Receipt: OI-11..OI-13 probe truth-update

Standing: ALIVE
Date: 2026-11-21T23:55Z
Source: shell probe 731140 (`Probe OI-11–13 evidence paths`)
Register: `/Users/sac/ggen/docs/jira/v26.11.4/closure/open-items-register.md`

## Verdict

OI-11, OI-12, OI-13 flipped OPEN → ALIVE on live disk re-read.
No other lane had already truth-updated these rows (still OPEN at read).
S-13..S-15 seeds left as dispatch seeds (no status column). No commit.

## Probe → evidence

| id | was | now | disk proof |
|---|---|---|---|
| OI-11 | OPEN | ALIVE | fnox+plan `whitelist.prefixes` contain `http://www.w3.org/ns/shacl-ui/`; pack `gates/000_forbid_private_namespaces.rq` PREFIX-admits `shui:`; truex `PUBLIC-ONTOLOGY-COVER.md` documents CCS/`shui:` |
| OI-12 | OPEN | ALIVE | `/Users/sac/ggen-marketplace/packs/mobile-ui-layout-pack/ontology.ttl` has Sight Glass / HCB + `shui:` / `sh:group`/`sh:order` |
| OI-13 | OPEN | ALIVE | `brand/fourth-watch.brand.toml` (dtcg=2025.10); SELECT fail-closed gates `010_bottom_nav_*` + `020_dense_ungrouped_*` |

## Not touched

OI-14..OI-17 remain OPEN (out of probe scope).
next-wave-seeds.md S-13..S-19 left unchanged (seed text, not status register).
