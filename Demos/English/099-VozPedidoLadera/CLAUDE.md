# CLAUDE.md

Demo 099 (English copy), the summit of the series: a customer orders coffee by speaking and the voice delegates to a federated graph. Base of episode 18. The Spanish original is `../../099-VozPedidoLadera`.

## The chain

```
voice (TAiOpenAiLiveChat, GPT-Live)
  -> DelegateChat: TAiChatConnection with the 'ladera_orders' tool
       -> TAiA2AAgentTool --A2A--> ORDERS AGENT (TAiA2AServer :8302)
            Receive -> [Inventory || Quote] -> Consolidate (jmAll)
                         |
                         +-- federated node: TAiA2ARemoteAgentTool --A2A--> WAREHOUSE AGENT (:8301)
            Consolidate -> 'shortages > 0' ? Notify : Confirm -> Respond
  <- the answer comes back along the same chain and the voice speaks it
```

| Piece | What it does |
|---|---|
| `TAiOpenAiLiveChat` + `DelegateChat` | The voice talks and, for an order, delegates to a normal chat. Lucía is told to always speak English. |
| `TAiA2AAgentTool` | The chat sees the Orders agent as a tool. Its description asks for the format `quantity product, ... \| city`. |
| `TAiA2AServer` (two) | Publish the Orders and Warehouse graphs as A2A 1.0 agents. |
| `TAiA2ARemoteAgentTool` | The Orders `Inventory` node is run by another agent: federation. |
| Orders graph | Fanout, `jmAll`, expression with a default path: the same as demo 098. |

Everything runs in one process (it does not depend on demos 093 or 098). In real life, Warehouse and Orders would be on other servers and only the URL would change.

## Usage

```bash
VozPedidoLadera.exe                       # microphone and speakers (use headphones); Enter to quit
VozPedidoLadera.exe --audio order.pcm     # voice from a PCM16 24 kHz mono file (or .wav with a 44-byte header)
VozPedidoLadera.exe --audio order.pcm --output call.pcm   # also saves both voices to a PCM16 24 kHz mono file
VozPedidoLadera.exe --text "I want 2 bags of Huila Reserve for Pitalito"   # no voice
```

`--audio` feeds `SendAudioChunk` in real time, like the microphone, and plays no audio. The input must be an **English** recording of the customer (the Spanish PCM files of the original demo are not copied). `--output` saves both voices (customer and Lucía) aligned with the run's clock; each voice keeps its own position in the mix. `--text` calls the delegated chat directly, to see the A2A chain without voice.

Requires `OPENAI_API_KEY`. The two A2A agents use ports 8301 and 8302.

Expected results (same figures as the Spanish demo): 2 Huila Reserve + 1 Nariño Altura for Pitalito -> AVAILABLE, total 123,000 COP, delivery today by courier; Sierra Nevada Organic for Medellín -> OUT OF STOCK, Lucía offers the alternatives.

## Notes

- In a console, the voice, the capture and the player deliver their events with `TThread.Queue`, so the main thread pumps `CheckSynchronize` all the time. That is why Enter is read on another thread.
- `Consolidate` reads the Warehouse answer from `FindNode('Inventory').Output`. The federated node does not write to the local graph's blackboard.
- Blackboard keys: `items`, `city`, `shipping`, `subtotal`, `shortages`, `out_of_stock`, `total`.
- Fictional company, products and prices.
