# CLAUDE.md

Demo 097 (English copy of `Demos/097-ChatMemoryLadera`): persistent memory in the chat. Marta comes back another day, with a new chat and no history, and Lucía remembers her. Basis of episode 9 of the Café La Ladera series; demo 076 shows `TAiMemory` on its own and this one connects it to a chat.

## What it shows

| Piece | What it does |
|---|---|
| `Messages` | History of one conversation. Lost when the chat closes. |
| `TAiMemory` | Memories in SQLite (`ladera_memory.db`), with one `Namespace` per customer (`customer-marta`). With `Embedder` the search is hybrid: words plus meaning. |
| `PersistentMemory` + `MemoryTokenBudget` | On every turn the chat looks up what is relevant to the question in the memory and injects it before the prompt. The block does not stay in the history. |
| `Analyzer` | A cheap model (`gpt-6-luna`) reads the conversation and decides what to remember. The demo calls `AnalyzeNow` when the session closes; with `AnalysisInterval = N` it runs by itself every N turns. |

The flow:
1. **Session 1, three turns.** Marta says she uses a French press, drinks it without sugar, likes fruity coffees and found the Nariño too acidic.
2. **Close.** The analyzer saves the memories and the demo lists them.
3. **Session 2, a new chat with 0 messages.** The demo first shows the block the memory injects. Then she asks which coffee suits her and how to brew it.

## Usage

```bash
ChatMemoryLadera.exe              # session 1 + session 2, with a new database
ChatMemoryLadera.exe --session2   # only session 2, with what was already saved
```

Requires `OPENAI_API_KEY` (chat, analyzer and embeddings).

## Notes

- The `Analyzer` must be synchronous. Asynchronous, `AddMessageAndRun` returns empty and nothing is saved.
- A console app has to link FireDAC by hand, same as demo 076.
- Fictitious company, customers, products and prices.

## Navigation

> See [../../CLAUDE.md](../../CLAUDE.md) for demos overview and [../../../CLAUDE.md](../../../CLAUDE.md) for project overview.
