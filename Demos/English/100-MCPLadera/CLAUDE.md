# CLAUDE.md

Demo 100 (English copy): the Café La Ladera warehouse functions published with MCP. Base of episode 10 of the series. The same `.exe` is both server and client. The Spanish original is `../../100-MCPLadera`.

## What it shows

| Piece | What it does |
|---|---|
| `TAiMCPStdioServer` | `--server`: publishes a `TAiFunctions` (`inventory`, `wholesale_price`) over stdio. Ends when the client closes stdin (`WaitForInputClosed`). |
| `TAiFunctions.MCPClients` | The chat launches this same `.exe` with `--server` as a child process (`tpStdIo`, `Command`/`Arguments`). The server's tools reach the model prefixed with the client name (e.g. `ladera_..._inventory`), together with the local ones. |
| MCP client `OnLog` | The demo filters the JSON-RPC traffic (`CLIENT -> SERVER`/`SERVER -> CLIENT`) and shows every `tools/call` and its result. With `--traffic`, every full message. |
| `TAiMCPHttpServer` | `--http`: the same functions over HTTP at `http://127.0.0.1:8390/mcp` and the chat connects with `tpHttp` and `Params.Values['URL']`. In the demo the server runs in the same process; on a network only the URL changes. |

Tools: `inventory(coffee)` and `wholesale_price(coffee, kilos)` (10 % discount from 10 kg, 15 % from 25 kg). Coffees: Huila Reserve, Nariño Altura, Sierra Nevada Organic, Smooth Decaf (out of stock, next roast Tuesday).

## Usage

```bash
MCPLadera.exe                 # client chat: 3 questions with the OpenAI driver default
MCPLadera.exe --server        # MCP server over stdio (for Claude Desktop or Claude Code)
MCPLadera.exe --traffic       # the chat showing each JSON-RPC message on one line (no _meta, cut at 160)
MCPLadera.exe --http [--traffic] [--port 8390]   # the same over HTTP
MCPLadera.exe --server-http [--port 8390]        # only the HTTP server; Enter to quit
MCPLadera.exe --protocol stdio                   # same as --server (how InstallMCPFromPPM starts it)
```

The client needs `OPENAI_API_KEY`; the server does not call any model.

Claude Desktop (`%APPDATA%\Claude\claude_desktop_config.json`):

```json
{
  "mcpServers": {
    "ladera": {
      "command": "E:\\path\\English\\100-MCPLadera\\Win64\\Release\\MCPLadera.exe",
      "args": ["--server"]
    }
  }
}
```

Claude Code: `claude mcp add ladera -- E:\path\MCPLadera.exe --server`.

Expected answers (same figures as the Spanish demo): Nariño Altura 6 kg; 12 kg of Huila Reserve available (18 kg) for 1,058,400 COP with 10 %; Smooth Decaf out of stock, 440,000 COP.

## Notes

- In server mode stdout is the JSON-RPC channel: no `Writeln`; messages go to `ErrOutput`.
- `NormalizeName` removes accents (the model may write "Narino"); `FindCoffee` matches by substring, so "Decaf" finds "Smooth Decaf".
- Prices in COP with the English thousands separator (`TFormatSettings.Invariant`).
- The PPM package `mcp-bodega-ladera` (book chapter 33) carries the Spanish `.exe`, not this one.
- Fictional company, products, stock and prices.
