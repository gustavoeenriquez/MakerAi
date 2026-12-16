# CLAUDE.md

Demo 095 (English copy): FMX chat with `TAIChatView` and `TAIChatInput`, with images, PDF and voice. The barista is Lucía, from Café La Ladera. English version of `Demos/095-ChatViewLadera` (series episodes 4 and 5).

## What it shows

- **Streaming in bubbles.** `BeginAssistantMessage`, then `AppendToken`, and `FinishMessage` at the end. Events come from the HTTP thread, so the UI is touched with `TThread.Queue`.
- **Steps and footer.** While the model reasons, `OnReceiveThinking` shows a "Thinking" step (`AddStep`/`FinishStep`). At the end, `SetMessageFooter` shows tokens and seconds (input = `Prompt_tokens` + cached tokens).
- **Images and PDF.** For OpenAI, `ModelCaps := [cap_Image, cap_Pdf, cap_Reasoning]` (`gpt-6-sol` reads both through the Responses API).
- **Voice.** `TAIVoiceMonitor` records and `TAIChatInput` delivers the WAV in `OnSendEvent`. The model does not listen to audio, so the session asks for `cap_Audio` (`SessionCaps := ModelCaps + [cap_Audio]`) and the framework transcribes it first with `ChatTools.SpeechTool` (`TAiOpenAiSpeechTool`, `gpt-transcribe`). The user's bubble shows what was understood (`GetMediaTranscription`).
- **Provider.** The combo switches between OpenAI, Claude, Gemini and Ollama. Changing `DriverName` recreates the chat (history starts over).
- **Save and Open.** Two different things: what is shown (`ChatView1.SaveToStream`, `screen.json`) and what the model remembers (`Messages.SaveToFile`, `history.json`), in `Documents\CafeLaLadera`.
- **Closing mid-turn.** `FormCloseQuery` disconnects the events, aborts and waits for the task (`FTask.Wait` + `CheckSynchronize`).

## Language

This copy starts in **English** (the Spanish original uses the system language). The right combo still switches `TAiLocale.Language` between Spanish, English and Portuguese, or use `--language es|en|pt`. The demo registers its own texts (`demo095.*`) with `TAiLocale.RegisterTable` in `RegisterTexts`. Lucía answers in the language the customer writes in.

## Automatic test

```bash
ChatViewLadera.exe --test "question" "@C:\path\bag.png|Which coffee is this?" "@C:\path\note.wav|" --capture out.png
```

Sends each question as if the user typed it (`@path|text` attaches a file), saves a screenshot of the chat with `MakeScreenshot` and closes. It does not move the desktop mouse or keyboard.

For video recording: `--typing` types the question letter by letter, `--pause ms` waits after each answer and before closing, `--size 1440x1000` fixes the client area, and `--marks file` logs (UTC ms) `qN`, `sendN` and `endN` for each turn.

## Gotchas

- **`uses` order.** `AIChat.Types` also declares a `TAIChatMessage`; it goes before `uMakerAi.Chat.Messages` so the framework's one wins.
- **Attachments.** `TAIChatInput` frees `aMediaFiles` and `aAudioStream` when `OnSendEvent` returns: `ToMediaFileArray` returns copies and the audio is copied into a `TAiMediaFile`.
- **Separate thread.** `AddMessageAndRun` runs in a `TTask` because the audio bridge is synchronous.

Build: `msbuild ChatViewLadera.dproj /p:Config=Release /p:Platform=Win64` (Delphi 13). Requires `OPENAI_API_KEY` (or the key of the selected driver).
