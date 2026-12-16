# CLAUDE.md

Demo 094 (English copy): streaming, system prompt and history, in a console. English version of `Demos/094-ChatStreaming` (Café La Ladera series, episode 3).

## What it shows

1. **System prompt.** `SystemPrompt` defines Lucía, the virtual barista: the shop's menu and her rules (brief answers, only coffee, no made-up prices). The guided chat asks for help with math homework to show the rule holds.
2. **Streaming.** With `Params.Values['Asynchronous'] := 'True'`, `AddMessageAndRun` returns right away. Chunks arrive through `OnReceiveData` and the end through `OnReceiveDataEnd`. The console measures the time to the first chunk. With `--no-streaming` the same chat blocks until the complete answer.
3. **History.** "And how much are two bags of that one?" only makes sense because `Messages` keeps the previous turns. Then the demo saves with `Messages.SaveToFile` (`ladera_history.json`), forgets with `NewChat` and restores with `Messages.LoadFromFile`.

## Usage

```bash
ChatStreaming.exe                          # OpenAI (@OPENAI_API_KEY)
ChatStreaming.exe --driver Claude          # any registered driver
ChatStreaming.exe --driver Ollama --model gemma4
ChatStreaming.exe --no-streaming
ChatStreaming.exe --interactive            # /new /save /load /history /exit
```

Build: `msbuild ChatStreaming.dproj /p:Config=Release /p:Platform=Win64` (Delphi 13).

## Notes

- Events are `of object`, so they live in the `TListener` class.
- The OpenAI driver calls `OnReceiveData` from the HTTP thread, so the console is locked. Other drivers queue with `TThread.Queue`, and the main thread serves them with `CheckSynchronize` while it waits.
- `NewChat` clears the messages but not the `SystemPrompt`: the barista is still Lucía.
- Fictional company, products and prices.
