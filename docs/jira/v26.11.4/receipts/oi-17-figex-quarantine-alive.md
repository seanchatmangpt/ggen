# Receipt: OI-17 figex LLM CSS DO quarantine

Standing: ALIVE
Date: 2026-11-21T24:00Z (approx local 15:59 PST)
Source: agent d6da93f5 proven + spot-check re-read
Register: `/Users/sac/ggen/docs/jira/v26.11.4/closure/open-items-register.md`

## Verdict

OI-17 quarantine is ALIVE on disk. Register row already CLOSED
(residual repair 1ca78bf8; vocab CLOSED/PARTIAL/OPEN — leave as-is;
do not regress CLOSED → ALIVE). No commit.

## Disk proof (spot-check)

| path | proof |
|---|---|
| `/Users/sac/dis/figex/src/lib/llm-tsx-actuation-gate.mjs` | `assertLlmTsxActuationAllowed`; `err.code = 'FIGEX_LLM_TSX_REFUSED'` |
| `src/commands/ai/ai-codegen.mjs:64` | `assertLlmTsxActuationAllowed('figex ai-codegen')` |
| `src/commands/ai/ai-genetic-codegen.mjs:77` | `assertLlmTsxActuationAllowed('figex ai-genetic-codegen')` |
| also wired | `ai-kgc-agents.mjs`, `genetic-codegen-agent.mjs`, `test-genetic-codegen.mjs` |
| `tests/lib/llm-tsx-actuation-gate.test.mjs` | agent d6da93f5: vitest 9 passed / 0 failed |

## Register

Was already CLOSED at read — no edit.
Falsifier still discharged: default-refuse quarantine on LLM DO `.tsx` path.
