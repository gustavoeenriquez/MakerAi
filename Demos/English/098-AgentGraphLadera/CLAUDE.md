# CLAUDE.md

Demo 098 (English copy of `Demos/098-AgentGraphLadera`): a Café La Ladera order goes through an agent graph built with the fluent API of `TAIAgentManager`. It covers fanout, join, expressions with a default path, a conditional, the blackboard and a `TLLMNode` at the end. Base of episode 13 of the series (orchestration).

## The graph

```
Receive --+--> Inventory --+
          +--> Quote ------+--> Consolidate (jmAll)
          +--> Shipping ---+        |
                                    | AddExpressionEdge 'missing > 0' --> Notify
                                    | AddFallbackEdge                 --> Dispatch
                                                                            |
                                        AddConditionalEdge (next_route): local    --> Courier
                                                                         national --> Carrier
Notify / Courier / Carrier --> Writer (TLLMNode, jmAny) = end
```

| Piece | How it is built |
|---|---|
| Fanout | Three `AddEdge` from `Receive`: one link with three targets that run in parallel |
| Join | `SetJoinMode('Consolidate', jmAll)`: waits for the three branches |
| Blackboard | The branches leave `missing`, `out_of_stock`, `subtotal`, `shipping`; `Consolidate` computes `total` |
| Expression | `AddExpressionEdge('Consolidate', 'Notify', 'missing > 0')` is evaluated against the blackboard; `AddFallbackEdge` (NextNo) is the path when it does not hold |
| Conditional | `Dispatch` writes `next_route` (the default `ConditionalKey`) and `AddConditionalEdge` picks `Courier` or `Carrier` |
| TLLMNode | `Graph.AddNode(Writer)` with an already created node. It writes the WhatsApp message from the order status |
| Clean run | `Graph.Run(Text, nil)` resets blackboard and state for each order |

Three sample orders, one per path:
- **Pitalito:** local, goes by courier (123,000 COP).
- **Bogotá:** national, goes by carrier (117,000 COP).
- **Order with Sierra Nevada Organic:** out of stock, so it goes to `Notify`.

## Usage

```bash
AgentGraphLadera.exe            # Writer = TLLMNode with OpenAI (@OPENAI_API_KEY)
AgentGraphLadera.exe --no-llm   # Writer in code; same graph
AgentGraphLadera.exe --otel     # also exports traces (OTLP/HTTP) to localhost:4318
```

Build: `msbuild AgentGraphLadera.dproj /p:Config=Release /p:Platform=Win64` (Delphi 13).

## Notes

- Expressions accept one comparison (`>`, `<`, `>=`, `<=`, `=`, `<>`) against a blackboard key, no `AND`. For two conditions, chain nodes.
- The branches run on pool threads, so the console uses a lock and `WaitFor` pumps `CheckSynchronize`.
- Prices are shown with the English thousands separator (`38,000 COP`).
- The `Dispatch` node's handler is `DispatchOrder` (a method named `Dispatch` would hide `TObject.Dispatch`).
- Fictitious company, products and prices.

## Navigation

> Spanish original: [../../098-AgentGraphLadera/CLAUDE.md](../../098-AgentGraphLadera/CLAUDE.md). Project overview: [../../../CLAUDE.md](../../../CLAUDE.md).
