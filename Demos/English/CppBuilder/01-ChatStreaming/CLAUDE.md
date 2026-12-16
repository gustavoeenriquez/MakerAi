# CLAUDE.md

C++ demo 01 (English copy): `Demos/CppBuilder/01-ChatStreaming` translated to English (texts, prompt, comments and switches), with its own `..\Common\Ladera.h` in English. It is the C++Builder version of `Demos/English/094-ChatStreaming`: system prompt (Lucía, Café La Ladera), streaming through `OnReceiveData`/`OnReceiveDataEnd`, history, `SaveToFile`/`NewChat`/`LoadFromFile` (`ladera_history.json`).

Usage: `ChatStreaming.exe [--driver Claude] [--model X] [--no-streaming] [--interactive]` (`/new /save /load /history /exit`).

Build: `msbuild ChatStreaming.cbproj /t:Build /p:Config=Release /p:Platform=Win64x` (RAD Studio 13.2). To run Win64x from a console, put `$(BDSCOMMONDIR)\Bpl\Win64x` on the `PATH`.

Tested (Dec 16 2026): Win64x with OpenAI `gpt-6.2-sol`, full guided chat (first chunk ~1 s, declines the math homework, remembers "that one", forgets after `NewChat`, remembers after `LoadFromFile`). It is the run shown in the 4.2 chapter of the English video.
