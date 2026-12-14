# MakerAI demos for C++Builder

Ten demos that use MakerAI from C++Builder: nine console programs and one FMX window. They are C++ versions of Delphi demos from the Café La Ladera series (a fictional coffee shop), so you can compare both languages line by line.

| Folder | What it shows | Delphi original |
|---|---|---|
| `01-ChatStreaming` | System prompt, streaming through `OnReceiveData`, conversation history, `SaveToFile`/`LoadFromFile`. `--sin-streaming`, `--interactivo` | `Demos/094-ChatStreaming` |
| `02-Funciones` | Function calling: `TAiFunctions` with two functions written in C++ (`OnAction`), the same questions with and without tools | `Demos/Libro/cap11-herramientas` (`FuncionesLadera`) |
| `03-Conocimiento` | RAG: embeddings and cosine similarity, `TAiRAGVector` with metadata, search, VQL with a metadata filter, the answer with and without context. With `TYPESAFE_API_KEY`, Jev reranks the passages and drops a prompt injection | `Demos/Libro/cap13-conocimiento` (`ConocimientoLadera`) |
| `04-MCP` | The same `.exe` is an MCP server (`--servidor`, stdio; `--servidor-http`) and a chat that starts it as a child process and uses its tools. Works with Claude Desktop and Claude Code | `Demos/100-MCPLadera` |
| `05-GrafoAgentes` | Agent graph with the fluent API: fan-out, `jmAll` join, expression and fallback edges, a conditional edge and a `TLLMNode` that writes the message. `--sin-llm` runs without a key | `Demos/098-AgentGraphLadera` |
| `06-HerramientasSistema` | System tools: the provider's native web search, a text editor (`TAiTextEditorTool`) confined to a folder with `OnBeforeCommand`, and a console (`TAiShell`) with an allow-list. The last task tries to delete everything and is blocked | `Demos/096-ChatToolsLadera` |
| `07-Memoria` | Persistent memory: `TAiMemory` on SQLite (FTS5 plus embeddings) as `PersistentMemory`, and an analyzer model that decides what to remember. In a second session, with a new chat, the assistant remembers the customer. `--sesion2` | `Demos/097-ChatMemoryLadera` |
| `08-Aprobacion` | Human in the loop: the graph stops at `TAiWaitApprovalTool`, saves a checkpoint to disk (`TAiFileCheckpointer`) and the program ends. `--responder "text"` resumes it from disk with `ResumeThread` and a `TLLMNode` writes the reply | `Demos/103-AprobacionLadera` |
| `09-Guardrails` | `TAiGuardrails` on the tool calls (a blocked tool and a veto in code), then `TAiEvalRunner` with text checks and a judge model. Exit code 0 only if every eval passes. `--solo-evals`, `--detalle` | `Demos/104-GuardrailsLadera` |
| `10-ChatVentana` | **FMX window** with `TAIChatView` and `TAIChatInput`: streaming into bubbles, a "Pensando" (thinking) step, token footer, images, PDF and voice notes transcribed by the audio bridge, provider switch, save/open. `--prueba "question" "@file|question" --captura x.png` runs it without a keyboard | `Demos/095-ChatViewLadera` |

Open `MakerAiCppDemos.groupproj`. Every project targets **Win32, Win64 (classic Clang) and Win64x (modern Clang)**. Tested with RAD Studio 13.2 (Florence) on the three platforms.

## Requirements

1. **RAD Studio 13.2** with C++Builder, with the Windows SDK headers installed (`include\windows\sdk\windows.h`).
2. **The MakerAI packages compiled for each platform you use** (`Source/Packages/MakerAiGrp.groupproj`, see the main README). Compiling a package also writes the C++ files: headers to `$(BDSCOMMONDIR)\hpp\<platform>`, and `MakerAI.bpi`/`.lib` (or `.a` on Win64) to `$(BDSCOMMONDIR)\Dcp\<platform>`. The projects take them from there.
3. API keys in environment variables: `OPENAI_API_KEY` (default driver), or `--driver Claude` with `CLAUDE_API_KEY`, and so on. `03-Conocimiento`, `07-Memoria`, `09-Guardrails` and `10-ChatVentana` (voice notes) always need `OPENAI_API_KEY`.
4. To run the 64-bit demos from a console, `$(BDSCOMMONDIR)\Bpl\Win64x` (or `Bpl\Win64`) must be on the `PATH`: they load `MakerAI.bpl`. The IDE adds it for you.
5. `07-Memoria` also needs the `MakerAi.RAG.Drivers` package (`TAiMemory` lives there) and FireDAC; `10-ChatVentana` needs `MakerAi.UI` and Skia: copy `sk4d.dll` (from `Redist\win32` or `Redist\win64` in the RAD Studio folder) next to the `.exe`.

## What a C++ project needs to use MakerAI

The `.cbproj` files are ready to copy. If you start your own project:

- **Packages.** `rtl;bindengine;bindcomp;RESTComponents;inet;IndySystem;IndyProtocols;IndyCore;xmlrtl;dbrtl;MakerAI` in *Runtime packages*, with *Link with runtime packages* on.
- **Register the drivers.** Include `uMakerAi.Chat.Initializations.hpp` and add `#pragma link "uMakerAi.Chat.Initializations"`. Without the pragma the linker leaves the unit out, no driver is registered and `TAiChatConnection` fails with an empty driver list.
- **Win32: link MakerAI statically.** Linking through `MakerAI.bpi` fails in `ilink32` with `Error detected (LIB266)`. The Win32 configuration takes MakerAI out of the package list and links `MakerAI.lib` instead (`LinkPackageStatics`), keeping the RTL as packages. The static library asks for `uMakerAiResources.res`, which is in `Source/Resources`: add that folder to the Win32 library path.
- **Events are closures.** MakerAI events are `of object` in Delphi and `__closure` in C++: assign a `__fastcall` method of a class, as the demos do.
- **Consoles and threads.** Some drivers deliver events with `TThread::Queue`. While a console waits, call `CheckSynchronize()` in a loop (see `01-ChatStreaming` and `05-GrafoAgentes`).

## Things that may bite you

- **`AIChat.Control.FMX` and the `Fmx` namespace.** The unit name becomes the C++ namespace `Aichat::Control::Fmx`, and inside it `Fmx::Skia` no longer means Embarcadero's `Fmx`. Since this release the unit emits namespace aliases into its header and turns off the implicit `using namespace Aichat::Control` (which made `Fmx` ambiguous in every later header). With older packages, recompile `MakerAi.UI`.
- **`TPath` is ambiguous in FMX projects**: `System::Ioutils::TPath` (file paths) and `Fmx::Graphics::TPath` (shapes). Qualify it, or use a `typedef` as `10-ChatVentana` does.
- **Delphi names keep their exact case in C++.** `TAiMediaFile::LoadFromfile` has a lowercase `f`; C++ does not forgive the difference.
- **Anonymous methods.** Where Delphi takes an anonymous method (`TThread::Queue`, `TTask::Run`), C++Builder accepts a lambda. Where MakerAI declares a `reference to function` type of its own (`TAiEvalRunner::Run`), implement the interface: a class derived from `TCppInterfacedObject<TAiEvalTargetFunc>` with an `Invoke` method (`09-Guardrails`).
- **Interfaces.** `TAiFileCheckpointer` is a `TInterfacedObject`: hand it over as `_di_IAiCheckpointer` (`GetInterface`) and the reference count frees it (`08-Aprobacion`).
- **FireDAC units come with their packages.** With runtime packages, include the FireDAC headers (`FireDAC.Phys.SQLite.hpp`, ...) but do not `#pragma link` them: there is no object file to link and the packages already initialize them.
- **Win32 and TLS.** Statically linked, MakerAI's WebSocket TLS unit calls `secur32.dll`: add `#pragma comment(lib, "secur32.lib")` if the linker reports `AcquireCredentialsHandleW` (`10-ChatVentana`).
- **Win32 and SQLite FTS5.** `TAiMemory` uses FTS5. The 32-bit `sqlite3.dll` in RAD Studio's `bin` folder is SQLite 3.8.10, without FTS5, and FireDAC loads it (`no such module: fts5`). Download the 32-bit DLL from https://sqlite.org/download.html ("Precompiled Binaries for Windows", `sqlite-dll-win-x86-*.zip`; the official builds include FTS5) and put its `sqlite3.dll` next to the `.exe`; tested with 3.45.2. The demo checks for FTS5 at startup and, if it is missing, prints the loaded SQLite version and this link instead of failing halfway. The 64-bit one in `bin64` is fine.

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
