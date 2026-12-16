# CLAUDE.md

Demo 103 (English copy of `Demos/103-AprobacionLadera`): human in the loop, with checkpoints. A large order is not dispatched until the shift manager approves it; the graph stops, saves its state to disk and the program ends. Base of episode 14 of the series.

## The graph

```
Quote (code) -> Approve (TAiWaitApprovalTool) -> Decide (code) -> Write (TLLMNode)
```

| Piece | What it does |
|---|---|
| `TAiWaitApprovalTool` | On the `Approve` node: suspends the graph and fires `OnSuspend` with the question (`SuspendReason`) and the quote from the blackboard (`ContextKey = 'quote'`). On resume, the human answer becomes the `Output` |
| `TAiFileCheckpointer` | Saves the suspended thread in `checkpoints\` next to the `.exe`. When the graph finishes, the checkpoint is deleted |
| `GetActiveThreads` + `ResumeThread` | The second run finds the pending thread and resumes it with the shift manager's answer |
| `TLLMNode` "Write" | Writes the message to the customer with the quote and the shift manager's answer |

## Usage

```bash
AprobacionLadera.exe                                              # quotes and waits for approval
AprobacionLadera.exe --respond "Yes, approved. Ship it on Monday."  # the graph continues
```

Requires `OPENAI_API_KEY` (the Writer). The graph is built the same way in both runs: the checkpoint saves the state, not the code. 25 kg of Sierra Nevada Organic at 92,000 COP/kg with 15 % off = 1,955,000 COP, above the 1,500,000 COP limit, so it needs approval.

Build: `msbuild AprobacionLadera.dproj /p:Config=Release /p:Platform=Win64` (Delphi 13).

## Notes

- Checkpoints left by the Spanish demo are not compatible (different node names); each copy has its own `checkpoints\` folder.
- Fictitious company, customers and prices.

## Navigation

> Spanish original: [../../103-AprobacionLadera/CLAUDE.md](../../103-AprobacionLadera/CLAUDE.md). Project overview: [../../../CLAUDE.md](../../../CLAUDE.md).
