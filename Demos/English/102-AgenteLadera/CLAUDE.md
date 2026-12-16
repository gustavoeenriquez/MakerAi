# CLAUDE.md

Demo 102 (English copy of `Demos/102-AgenteLadera`): the first agent. Basis of episode 12 of the series. A `TLLMNode` handles a customer's complaint with a skill and two tools, and a second `TLLMNode` reviews the reply.

## What it shows

| Piece | What it does |
|---|---|
| `TLLMNode` "Support" | `complaint-response` skill from the English demo 101 (`TAiSkill.FromFolder`; the node frees it) + its own `SystemPrompt`. It checks the order, schedules the exchange and writes the reply |
| `TAiToolRegistry` | The demo's own (`Registry`), filled with `RegisterFromTAiFunctions`: the same functions as a chat (`check_order`, `schedule_exchange`) |
| `TLLMNode` "Reviewer" | No tools (`UseAllTools := False`). Checks the rules and answers APPROVED or CORRECTED |
| `TAIAgentManager` | Fluent API: `AddNode(node)`, `AddEdge`, `SetEntryPoint`, `SetFinishPoint`. The output of a node is the input of the next one. `OnEnterNode` and `OnExitNode` show the path and the output of each node when it finishes |

## Usage

```bash
AgenteLadera.exe    # requires OPENAI_API_KEY
```

The `.exe` looks for `101-SkillsLadera\skills\complaint-response` going up from its folder, so it finds `Demos\English\101-SkillsLadera` (the English skills).

Expected run: Support calls `check_order` and `schedule_exchange` and replies with tracking number LAD-55821 and Friday delivery, before the Saturday the customer needs; the reviewer approves it.

## Notes

- The graph runs asynchronously and the program waits with `CheckSynchronize` (like 098): `OnEnterNode`/`OnExitNode` are synchronized with the main thread.
- Fictitious company, customers, orders and prices.

## Navigation

> See [../../CLAUDE.md](../../CLAUDE.md) for demos overview and [../../../CLAUDE.md](../../../CLAUDE.md) for project overview.
