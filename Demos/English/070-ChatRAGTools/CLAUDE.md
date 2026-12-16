# CLAUDE.md

Demo 070 (English copy): FMX form that combines MakerAI's core pieces. English version of `Demos/070-ChatRAGTools` (used for episode 8 of the Café La Ladera series, RAG).

## What it shows

- **Multi-provider chat** (`TAiChatConnection`) with **provider** and **model** combos, streaming into a `TMemo`. System prompt: answer in English, brief, plain text (the memo would show Markdown `**` as is).
- **Local RAG with SQLite** (`TAiRAGVector` + `TAiRAGVectorSQLiteDriver` + `TFDConnection`): vector search in pure Delphi (no `vec0` extension), OpenAI embeddings. The database `rag_demo.db` is created next to the exe and accumulates between runs (delete it for a clean recording).
- **TAiFunctions** with two tools the AI can call:
  - `GetDateTime` returns the current date/time (ISO 8601).
  - `PlotSeries` takes `{title, points:[{date, value}]}` and draws the series in TeeChart (tab **Chart**).
- **TabControl**: Web (Edge, `TWebBrowser`), Chart (TeeChart, X axis as `mm/dd`), Log (tokens, tool calls, RAG).
- **Code-first**: every component is created and wired in `FormCreate` (`uMain.pas`); the `.fmx` is minimal.

## Requirements

- `OPENAI_API_KEY` (RAG embeddings and OpenAI chat). Other providers use their own key with the `@VAR` convention.
- WebView2 Runtime (Edge) for the Web tab.

## Usage

Pick provider and model, type a prompt and press **Send**. Try "What's the date and time?" (calls `GetDateTime`) or "Plot the temperature: today 20, tomorrow 22, the day after 19" (calls `PlotSeries`). For RAG, paste text in the prompt and press **Load text/file into RAG...** (or pick a `.txt`), then check **Use RAG (local context)** and ask.

## Automatic test and video recording

```bash
ChatRAGTools.exe --driver OpenAi --model gpt-6-sol --test --typing --pause 4000 --size 1280x720 \
  "How much is shipping to Medellín and how many days does it take?" "@rag C:\path\ladera_shop.txt" \
  "How much is shipping to Medellín and how many days does it take?"
```

An entry `"@rag file.txt"` pastes the file's text into the prompt, indexes it like the button and checks **Use RAG** for the following questions. `ladera_shop.txt` is the fictional shop manual. `--typing` types each question letter by letter, `--pause` waits after each answer, `--size` fixes the client area and `--marks file` logs (UTC ms) `qN`, `sendN`, `endN` and `ragN`. The window closes at the end of the list.

Build: `msbuild ChatRAGTools.dproj /p:Config=Release /p:Platform=Win64` (Delphi 13).
