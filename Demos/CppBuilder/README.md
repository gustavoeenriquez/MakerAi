# MakerAI demos for C++Builder

Five console demos that use MakerAI from C++Builder. They are C++ versions of Delphi demos from the Café La Ladera series (a fictional coffee shop), so you can compare both languages line by line.

| Folder | What it shows | Delphi original |
|---|---|---|
| `01-ChatStreaming` | System prompt, streaming through `OnReceiveData`, conversation history, `SaveToFile`/`LoadFromFile`. `--sin-streaming`, `--interactivo` | `Demos/094-ChatStreaming` |
| `02-Funciones` | Function calling: `TAiFunctions` with two functions written in C++ (`OnAction`), the same questions with and without tools | `Demos/Libro/cap11-herramientas` (`FuncionesLadera`) |
| `03-Conocimiento` | RAG: embeddings and cosine similarity, `TAiRAGVector` with metadata, search, VQL with a metadata filter, the answer with and without context. With `TYPESAFE_API_KEY`, Jev reranks the passages and drops a prompt injection | `Demos/Libro/cap13-conocimiento` (`ConocimientoLadera`) |
| `04-MCP` | The same `.exe` is an MCP server (`--servidor`, stdio; `--servidor-http`) and a chat that starts it as a child process and uses its tools. Works with Claude Desktop and Claude Code | `Demos/100-MCPLadera` |
| `05-GrafoAgentes` | Agent graph with the fluent API: fan-out, `jmAll` join, expression and fallback edges, a conditional edge and a `TLLMNode` that writes the message. `--sin-llm` runs without a key | `Demos/098-AgentGraphLadera` |

Open `MakerAiCppDemos.groupproj`. Every project targets **Win32, Win64 (classic Clang) and Win64x (modern Clang)**. Tested with RAD Studio 13.2 (Florence) on the three platforms.

## Requirements

1. **RAD Studio 13.2** with C++Builder, with the Windows SDK headers installed (`include\windows\sdk\windows.h`).
2. **The MakerAI packages compiled for each platform you use** (`Source/Packages/MakerAiGrp.groupproj`, see the main README). Compiling a package also writes the C++ files: headers to `$(BDSCOMMONDIR)\hpp\<platform>`, and `MakerAI.bpi`/`.lib` (or `.a` on Win64) to `$(BDSCOMMONDIR)\Dcp\<platform>`. The projects take them from there.
3. API keys in environment variables: `OPENAI_API_KEY` (default driver), or `--driver Claude` with `CLAUDE_API_KEY`, and so on. `03-Conocimiento` always needs `OPENAI_API_KEY` (embeddings).
4. To run the 64-bit demos from a console, `$(BDSCOMMONDIR)\Bpl\Win64x` (or `Bpl\Win64`) must be on the `PATH`: they load `MakerAI.bpl`. The IDE adds it for you.

## What a C++ project needs to use MakerAI

The `.cbproj` files are ready to copy. If you start your own project:

- **Packages.** `rtl;bindengine;bindcomp;RESTComponents;inet;IndySystem;IndyProtocols;IndyCore;xmlrtl;dbrtl;MakerAI` in *Runtime packages*, with *Link with runtime packages* on.
- **Register the drivers.** Include `uMakerAi.Chat.Initializations.hpp` and add `#pragma link "uMakerAi.Chat.Initializations"`. Without the pragma the linker leaves the unit out, no driver is registered and `TAiChatConnection` fails with an empty driver list.
- **Win32: link MakerAI statically.** Linking through `MakerAI.bpi` fails in `ilink32` with `Error detected (LIB266)`. The Win32 configuration takes MakerAI out of the package list and links `MakerAI.lib` instead (`LinkPackageStatics`), keeping the RTL as packages. The static library asks for `uMakerAiResources.res`, which is in `Source/Resources`: add that folder to the Win32 library path.
- **Events are closures.** MakerAI events are `of object` in Delphi and `__closure` in C++: assign a `__fastcall` method of a class, as the demos do.
- **Consoles and threads.** Some drivers deliver events with `TThread::Queue`. While a console waits, call `CheckSynchronize()` in a loop (see `01-ChatStreaming` and `05-GrafoAgentes`).

## Things that may bite you

- **`SetPort` and `windows.h`.** `windows.h` defines `SetPort` as `SetPortA`. If it is included before the MakerAI headers, the `Port` property of the MCP servers links against a `SetPortA` that does not exist (`undefined symbol ... SetPortA`). `Common/Ladera.h` does `#undef SetPort`.
- **`Format` is ambiguous** once some MakerAI namespaces are opened with `using namespace` (MCP, agents). Write `System::Sysutils::Format`.
- **`double` inside `Format` on Win32** is ambiguous for `TVarRec`. Format the number first with `FormatFloat`.
- **Delphi generics.** `TDictionary<string, string>` is `System::Generics::Collections::TDictionary__2<String, String>`. Pass a non-zero capacity to its constructor: `0` is also a null pointer and the call becomes ambiguous.
- **MCP over stdio.** In server mode `stdout` is the JSON-RPC channel: do not print to it. `04-MCP` writes its messages to `stderr`.

## Claude Desktop / Claude Code

```json
{
  "mcpServers": {
    "ladera": { "command": "C:\\path\\04-MCP\\Win64x\\Release\\MCP.exe", "args": ["--servidor"] }
  }
}
```

`claude mcp add ladera -- C:\path\04-MCP\Win64x\Release\MCP.exe --servidor`

The company, products, stock and prices are fictional.
