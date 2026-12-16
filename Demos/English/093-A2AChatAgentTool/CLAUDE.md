# CLAUDE.md

Demo 093 (English copy): a chat that asks an A2A agent as a tool (`TAiA2AAgentTool`). The Spanish original is `../../093-A2AChatAgentTool`.

## What it shows

1. **Agent:** a two-node `TAIAgentManager` graph (`Search` -> `Sign`) with the Café La Ladera catalog (prices, tasting notes, stock). Deterministic, no LLM. Published as an A2A 1.0 agent with `TAiA2AServer` ("Café La Ladera Catalog Agent"), with one skill (`catalog`) in the Agent Card.
2. **Tool:** `TAiA2AAgentTool` with `AgentUrl`, `ToolName := 'coffee_catalog'` and `Functions := Funcs` (assigning it registers the function with a single `query` parameter). `DiscoverFromCard` appends the description the agent publishes about itself.
3. **Chat:** `TAiChatConnection` with `AiFunctions := Funcs` and `Tool_Active := True`. The model decides when to ask the agent and how many times.

Sibling of `TAiA2ARemoteAgentTool` (demos 072 and 074): that one federates a **graph node**; this one, a **conversation**. If the agent is down or asks for data (`input-required`), the tool tells the model as text instead of breaking the turn.

## Usage

```bash
A2AChatAgentTool.exe                               # OpenAI (@OPENAI_API_KEY)
A2AChatAgentTool.exe --driver Claude               # any registered driver (@CLAUDE_API_KEY)
A2AChatAgentTool.exe --driver Ollama --model gemma4
A2AChatAgentTool.exe --no-llm                      # calls the tool directly
A2AChatAgentTool.exe "Do you have a decaf coffee?"
A2AChatAgentTool.exe --port 8293                   # port of the A2A agent
```

Without the driver's key variable it falls back to `--no-llm`.

## Discovering the agent in a PPM registry

```bash
A2AChatAgentTool.exe --agent-only [--seconds N]    # only the agent on 8293
ppm publish --desde-url http://127.0.0.1:8293       # (another console) builds the package from its card and publishes it
A2AChatAgentTool.exe --ppm [url]                    # the chat does NOT know the URL: AutoMCP finds and installs it
```

- `--ppm` uses `AutoMCPConfig` (`RegistryUrl` = the given URL, `REGISTRY_LADERA` or `http://127.0.0.1:8766`; `Allowed` = `cafe-la-ladera-catalog-agent`; `OnAutoMCPRequest` and a guardrail that show each step). The model calls `ppm_search`, `ppm_install` (for an `agent` package it takes the card and registers a `TAiA2AAgentTool`) and `call_agent`.
- **The English agent must be published first:** the registry package of the Spanish demo is `agente-de-catalogo-de-cafe-la-ladera` (card in Spanish). The English card is named "Café La Ladera Catalog Agent", so `ppm publish --desde-url` should produce `cafe-la-ladera-catalog-agent`; if your ppm names it differently, change `AGENT_PACKAGE` in the `.dpr`.

## Notes

- Expected answers: chocolate notes -> Sierra Nevada Organic is out of stock, Smooth Decaf (smooth cacao) as the alternative; 2 bags of Nariño Altura = 84,000 COP.
- `SAMPLE_QUESTIONS`, not `QUESTIONS`: Delphi is case-insensitive and it would clash with the `Questions` variable.
- The `Search` node runs on an A2A server thread: the console is locked (`Log`).
- The prompt asks for plain text without Markdown (the answer is shown in a console) and in English.
- Fictional company, products and prices.
