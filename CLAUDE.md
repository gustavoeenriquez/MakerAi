# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

MakerAI is an AI orchestration framework for Delphi developers (v4.2.0, dic 14 2026; `MAKERAI_API_LEVEL = 42`). It provides components for integrating multiple LLM providers (OpenAI, Claude, Gemini, Ollama, Groq, DeepSeek, Kimi, GLM/Z.ai, Qwen/Alibaba, MiniMax, Grok, Mistral, Cohere, LM Studio, GenericLLM), RAG systems (vector and graph-based), MCP servers/clients, A2A agent interoperability, autonomous agents, observability, guardrails and native ChatTools into Delphi applications. Supports Delphi 10.4 Sydney through 13 Florence (limited: 10.4 Sydney; full support: 11 Alexandria+).

**v4.2.0 (dic 14 2026):** soporte de **C++Builder** (RAD Studio 13.2, Win32/Win64/Win64x): diez demos en `Demos/CppBuilder` (nueve de consola y uno FMX) y dos fixes que lo permitieron (el `.obj` Win32 de `uMakerAi.Chat.Initializations` y el `.hpp` de `AIChat.Control.FMX`). **Cambio que rompe:** `uMakerAi.Utils.System` pasa a llamarse `uMakerAi.Utils.Process` (en C++ chocaba con el namespace `System`).

**v4.1.2 (dic 13 2026):** solo un fix: los paquetes vuelven a compilar en Delphi 11 (tres literales de más de 255 caracteres en las tablas de textos, E2056). `MakerAi.UI` necesita Skia, que Delphi 11 no trae (Skia4Delphi). Antes de un release, compilar también con D11 y D12, no solo con D13.

**v4.1.1 (dic 12 2026):** defaults nuevos (`gpt-6.2-sol` en OpenAI; `claude-haiku-5-5` en Claude, con `Max_Tokens = 16000` en `TAiClaudeChat`); revisión de modelos de dic 2026 contra los APIs vivos (GPT-6.2/6.3, Gemini 4 carbon/neon/hydrogen solo con la doc, Grok 4.7, GLM-5.4 sin visión, Mistral Large 4; retirados como alias) y fixes de effort (Mistral, OpenAI, GLM) y `FastMode` en Opus 4.8; **VQL revisado** (fases 1-5): resultados correctos, `$parámetros`, `NOT`, `EXPLAIN` con el `WHERE`, memoria = PostgreSQL = SQLite (pruebas 071/072; MSSQL sigue con la semántica vieja), guía `Source/RAG/MakerVQL_SystemPrompt.md`; MakerGQL probado contra PostgreSQL (prueba 070, `LoadFromDriver`); fuga en cada búsqueda vectorial y `DeleteNode` corregidos. **Cambios de comportamiento:** defaults de modelos; VQL ya no cambia el componente; filtros en memoria como SQL (`=`/`IN`/`LIKE` distinguen mayúsculas, texto numérico como número); comillas dobladas y `\` literal en VQL. Suite 202 casos.

**v4.1 highlights (nov 23 2026):** **MakerGQL completo** (lenguaje del grafo, `TAiRagGraph.ExecuteMakerGQL`): parámetros `$x` (el valor no pasa por el parser; los demos del libro ya los usan), `BETWEEN`, `STARTS/ENDS WITH`, `NOT`, `XOR`, aritmética y 39 funciones, `RETURN` con columnas, agregados, `ORDER BY`/`SKIP`/`LIMIT`/`DISTINCT` y `WITH` (tabla Markdown), `[:A|B]`, longitud variable, caminos `p = ...`, `OPTIONAL MATCH`, patrones en el `WHERE` y `EXISTS { }`, `SHOW SCHEMA`/`SHOW PROPERTIES`, comunidades, vecinos, `EXPLAIN`, búsqueda semántica `SIMILAR TO`/`similarity()` y escritura (`CREATE`, `MERGE`, `SET`, `REMOVE`, `DELETE`) detrás de `TAiRagGraph.AllowWrite` (apagada por defecto); guía para system prompts en `Source/RAG/MakerGQL_SystemPrompt.md` y detalle en `Source/RAG/CLAUDE.md`. Claude: `ThinkingDisplay` (`summarized` por defecto; el razonamiento ya no llega vacío). **Cambios de comportamiento (4):** un `RETURN` de MakerGQL con columnas/agregados/`ORDER BY`/`LIMIT`/`WITH` devuelve tabla en vez del texto de contexto; dos textos numéricos se comparan como números; `LIKE` solo usa `%` y `_` y las cadenas aceptan escapes con `\`; Claude pide `display: "summarized"`. Suite 184 casos.

**v4.0 highlights (nov 20 2026):** revisión de modelos de oct 2026 (y `claude-fable-5-2` en nov) contra los APIs vivos (`claude-haiku-5-5`, `gpt-6.1-sol`/`terra`, `gemini-4-argon`, `gemini-nano-banana-2.1`, Kimi K3.1, GLM-5.3 Flash; los retirados quedan como alias de su sucesor) con fixes de thinking/effort por proveedor; driver **MiniMax** (`TAiMiniMaxChat`, sin prueba runtime); **API fluida de agentes completa** (`AddEdge` agrega destinos, `AddNode`/`AddToolNode`/`AddExpressionEdge`/`AddFallbackEdge`/`SetJoinMode`, `EAiGraphError`); **agentes A2A como paquetes PPM** (tipo `agent`, `call_agent` en AutoMCP, solo en registries privados); `TAIChatView` con footer, botones de acción y pasos; Computer Use ejecuta en orden las acciones de un lote; una traza OTel por turno (`TAiTelemetry.ContextEnter`/`ContextLeave`); fixes de producción (puentes, `TAiShell`, filtro de prompts, MCP SSE, `ws://`). **Limpieza de la 4.0:** demos viejos en `DeprecatedDemos/`, consolas de prueba en `Tests/Integration/`, `TChatList`/`TChatBubble`/`TChatInput` obsoletos (ningún demo los usa), novedades 3.4-3.9 movidas del README a `Docs/WHATS-NEW-3.x.md`. Cambios de comportamiento: ver README.

**v3.9 highlights (oct 2026):** **OpenAI GPT-Live** (`TAiOpenAiLiveChat`, voz full-duplex que escucha mientras habla y delega el razonamiento a un modelo Responses o a cualquier `TAiChatConnection`; demo 092 con RAG por MCP); **Jev con modelos locales de Ollama** (`/v1/systemone`: nimble, Clef con imágenes; `Url` en los adaptadores, precio 0 fuera de TypeSafe); **3 fugas de memoria** corregidas (servidor MCP en cada `tools/list`, cliente MCP en `Initialize`, `TAiRealtimeFactory`); `TAiMCPServer.BindAddress`; íconos de paleta para los 108 componentes; demo 037 sobre PostgreSQL. **Cambios de comportamiento (3):** audio de OpenAI por defecto `gpt-transcribe`/`gpt-4o-mini-tts` (whisper-1 y tts-1 se apagan), `IAiMCPTool.GetInputSchema` devuelve un objeto del que llama (afecta tools MCP propias que devolvían un campo guardado) y el driver Responses ahora respeta `Max_Tokens`. Deprecados de OpenAI marcados con fecha de apagado. `MAKERAI_API_LEVEL = 39`.

**v3.8 highlights (sep 2026):** **Jev** (TypeSafe AI) para decisiones calibradas sin pasar por un LLM (enrutar agentes, SmartDispatch, guardrails de tools y de entrada, evals, rerank RAG con filtro de inyecciones, etiquetado masivo, enrutador de modelos, medición de consumo); driver **Qwen** (Alibaba) completo; **skills en formato SKILL.md** (`TAiSkills` con `use_skill` bajo demanda para cualquier chat, `TAiSkill`/`TLLMNode` arreglados, parser y cliente PPM comunes); **Computer Use en Linux**. **Cambios de comportamiento (6):** TLS verificado en POSIX (rompe endpoints autofirmados sin `InsecureSkipVerify`), `IAiMemoryStorage` exige el namespace (issue #127, rompe storages propios), Gemini ya ejecuta funciones de usuario, `Model` vacío usa los parámetros del modelo por defecto `TLLMNode.DriverName` vacío por defecto y `tool_choice` forzado solo en la primera llamada (antes loop sin fin). Defaults revisados: Gemini `gemini-3.8-flash`, OpenAI `gpt-6-sol`, Claude sigue en `claude-haiku-4-5`. `MAKERAI_BREAKING_CHANGE = True`.

**Estado vigente heredado de versiones anteriores:** cada driver se auto-registra al importar su unidad (para cargarlos todos, `uMakerAi.Chat.Initializations` en el `uses`; `TAiChatConnection` no fuerza la carga); capacidades por `ModelCaps`/`SessionCaps` en el canal tipado `ModelConfig`; Computer Use de Claude con `computer_toolset_20260801` y de OpenAI con el tool `computer`. Historial de v3.4–v3.9: `Docs/WHATS-NEW-3.x.md`; lista por versión en el *Changelog* del `README.md`.

**Official Website:** https://makerai.cimamaker.com

**Language note:** Code comments, variable names, and some documentation are in **Spanish**. When writing new code or comments, follow the existing style of the file being edited (Spanish if the file uses Spanish, English otherwise).

**Git workflow:** `master` is the main/release branch. `dev` is the active development branch. PRs target `master`.

**Testing:** `Tests/RegressionSuite/` es la suite de regresión del framework (in-process, sin API keys, ~5 s). Construida sobre `TAiEvalRunner`; cubre MCP dual-era + MRTR, agentes, A2A 1.0 + federación, guardrails, serialización de tool results y el propio runner de evals. Ejecutar antes de cada release:

```bash
msbuild Tests/RegressionSuite/MakerAiRegressionSuite.dproj /p:Config=Release /p:Platform=Win64
Tests/RegressionSuite/Win64/Release/MakerAiRegressionSuite.exe        # exit 0 = verde
Tests/RegressionSuite/Win64/Release/MakerAiRegressionSuite.exe --json report.json   # para CI
```

Antes de cada release, además, los textos traducibles (`Tests/Localization/`, ver `Source/Core/CLAUDE.md` › Localización):

```bash
python Tests/Localization/hardcoded_strings.py --check-keys   # cada AiStr/AiFmt tiene su clave en la tabla base
python Tests/Localization/hardcoded_strings.py --strict       # exit 1 si quedó un texto escrito a mano
```

Además, `Tests/Integration/` (`IntegrationTests.groupproj`) junta consolas con asserts contra APIs reales (gastan, salvo la 069) y `Tests/Interop/` valida el cable A2A contra el SDK oficial. No hay pipeline CI/CD configurado. Los subsistemas visuales y los proveedores LLM reales se siguen verificando manualmente con los demos de `Demos/` (índice en `Demos/CLAUDE.md`).

## Building and Installation

### Package Compilation Order
Compile and install packages in this exact order:
1. `Source/Packages/MakerAI.dpk` - Runtime core
2. `Source/Packages/MakerAi.RAG.Drivers.dpk` - Database connectors (PostgreSQL)
3. `Source/Packages/MakerAi.UI.dpk` - FMX visual components
4. `Source/Packages/MakerAiDsg.dpk` - Design-time editors (requires VCL, DesignIDE)

Group project: `Source/Packages/MakerAiGrp.groupproj`

### Required Library Paths
Add these folders to Delphi Library Path (Tools > Options > Language > Delphi > Library):
- `Source/Agents`
- `Source/Chat`
- `Source/ChatUI`
- `Source/Core`
- `Source/Design`
- `Source/Embeddings`
- `Source/MCPClient`
- `Source/MCPServer`
- `Source/Memory`
- `Source/Packages`
- `Source/RAG`
- `Source/Realtime`
- `Source/Resources`
- `Source/Tools`
- `Source/Utils`
- `Source/WebSocket`

### Running Demos
Open `Demos/DemosVersion31.groupproj` in Delphi IDE to access all demo projects. `DeprecatedDemos/` holds demos from earlier versions, kept only for reference (not maintained, not in the group).

### Testing MCP Servers
```bash
# Run demo server
AiMCPServerDemo.exe --protocol sse --port 8080

# Test via curl
curl -X POST http://localhost:8080/mcp \
  -H "Content-Type: application/json" \
  -d '{"jsonrpc":"2.0","method":"tools/list","id":1}'
```

### Known Issues
- MCP SSE Server is experimental (intermittent connectivity)
- Linux compilation requires manual path adjustments
- macOS support is incomplete (`MAKERAI_SUPPORT_MACOS = False` in version.inc)

### Incomplete Features (code TODOs)
- **Android screen capture**: Not implemented (`uMakerAi.Utils.ScreenCapture.pas`)
- **Whisper streaming mode**: Not yet implemented
- **Async transcription**: OpenAI async transcription mode pending
- **OpenAI Audio streaming events**: `speech.audio.delta` and `transcript.text.delta` parsing not implemented
- **Mistral OCR annotations**: Feature stub present but unimplemented
- **Claude Citations (RAG nativo)**: Implementación parcial disponible; soporte completo pendiente
- **Gemini Speech cost estimation**: Token/cost tracking not yet implemented
- **Gemini Realtime STT**: `uMakerAi.Realtime.Gemini.pas` — stub implementado, conexión y envío de audio pendientes

## Architecture

### Overview Diagram

```text
┌─────────────────────────────────────────────────────────────┐
│  Application / Demos                                        │
└──────┬──────────────────┬──────────────────┬────────────────┘
       │                  │                  │
┌──────v──────┐  ┌────────v────────┐  ┌──────v──────────────┐
│  ChatUI     │  │  Agents         │  │  Design-Time (Dsg)  │
│ TAIChatView │  │  TAIAgentManager│  │  Property editors   │
│ TAIChatInput│  │  TAIBlackboard  │  │  VCL + DesignIDE    │
└──────┬──────┘  └────────┬────────┘  └──────┬──────────────┘
       │                  │                  │
┌──────v──────────────────v──────────────────v────────────────┐
│  Chat Drivers                                               │
│  OpenAI│Claude│Gemini│Ollama│Groq│Mistral│DeepSeek│Kimi│...│
│  TAiChatConnection (universal connector via DriverName)     │
└──────────────────────────┬──────────────────────────────────┘
                           │
┌──────────────────────────v──────────────────────────────────┐
│  Core Layer                                                 │
│  TAiChat (abstract) │ TAiMediaFile │ TAiChatMessages        │
└──────┬───────────────────┬──────────────────┬───────────────┘
       │                   │                  │
┌──────v──────┐  ┌─────────v────────┐  ┌──────v──────────────┐
│  Tools      │  │  RAG             │  │  MCP                │
│  Functions  │  │  Vectors + Graph │  │  Client + Server    │
│  Shell      │  │  VQL + GQL       │  │  StdIO/HTTP/SSE     │
└─────────────┘  └──────────────────┘  └─────────────────────┘
```

### Core Layers

**Core (`Source/Core/`)**: Foundation classes
- `uMakerAi.Core.pas` - Base types: `TAiMediaFile`, `TAiFileCategory`, `TAiChatMediaSupport`, `TAiCapability`, `TAiCapabilities`, chat states
- `uMakerAi.Chat.pas` - Abstract `TAiChat` base class; incluye `ModelCaps`, `SessionCaps`, `EnsureNewSystemConfig`; orquestador interno `RunNew` (privado — no llamar directamente; usar `AddMessageAndRun` o `Run`)
- `uMakerAi.Chat.Messages.pas` - Message handling (`TAiChatMessage`, `TAiChatMessages`)
- `Source/Embeddings/uMakerAi.Embeddings.pas` (outside Core; one unit per provider alongside it) - Embedding generation

**Chat Drivers (`Source/Chat/`)**: LLM-specific implementations
- `uMakerAi.Chat.AiConnection.pas` - `TAiChatConnection` universal connector (switch providers via `DriverName` property)
- Provider-specific drivers: `TAiOpenChat`, `TAiClaudeChat`, `TAiGeminiChat`, `TAiOllamaChat`, `TAiGroqChat`, `TAiDeepSeekChat`, `TAiKimiChat`, `TAiGrokChat`, `TAiMistralChat`, `TAiQwenChat`, `TAiGLMChat`, `TAiMiniMaxChat`, `TCohereChat`, `TAiLMStudioChat`, `TAiGenericChat`
- `uMakerAi.Chat.Initializations.pas` - Driver registration and default model parameters via `TAiChatFactory`

**Agents (`Source/Agents/`)**: Autonomous agent framework
- `uMakerAi.Agents.pas` - Graph-based agent orchestration with `TAIAgentManager`, `TAIAgentsNode`, `TAIAgentsLink`
- `TAIBlackboard` - Shared state between agent nodes
- Link modes: `lmFanout`, `lmConditional`, `lmManual`, `lmExpression`

**RAG (`Source/RAG/`)**: Retrieval-Augmented Generation
- `uMakerAi.RAG.Vectors.pas` - Vector-based RAG with reranking
- `uMakerAi.RAG.Graph.Core.pas` - Knowledge graph RAG engine
- `uMakerAi.RAG.Graph.GQL.pas` - Graph query language
- `uMakerAi.RAG.Vectors.VQL.pas` - Vector query language

**MCP (`Source/MCPClient/`, `Source/MCPServer/`)**: Model Context Protocol
- `uMakerAi.MCPClient.Core.pas` - MCP client for consuming external servers
- Server implementations: StdIO, HTTP, SSE, Direct

**Tools (`Source/Tools/`)**: Capabilities framework
- `uMakerAi.Tools.Functions.pas` - Function calling system (`TAiFunctions`, `TAiToolsFunction`)
- Provider tools: OpenAI speech (`gpt-transcribe`, `gpt-4o-mini-tts`), Whisper (local server), `gpt-image`, Gemini Nano Banana, Veo (video via Gemini), Grok Imagine (Sora fue apagado por OpenAI; su clase queda solo por compatibilidad)
- Agent tools: `TAiShell`, `TAiTextEditorTool`, `TAiComputerUseTool`
- Tool interfaces: `IAiPdfTool`, `IAiVisionTool`, `IAiSpeechTool`, `IAiWebSearchTool`

**WebSocket (`Source/WebSocket/`)**: Standalone RFC 6455 WebSocket client (used by Realtime module)
- `uMakerAi.WebSocket.Client.pas` - `TAiWSClient` — pure-Pascal RFC 6455 + HTTP Upgrade + reader thread; uses `ITlsTransport` interface
- `uMakerAi.WebSocket.SChannel.pas` - `TSChannelTransport` — TLS via `secur32.dll` (Windows native, zero extra DLLs; tested ✅)
- `uMakerAi.WebSocket.OpenSSL.pas` - `TOpenSSLTransport` — TLS via `dlopen(libssl.so)` (Linux/macOS; Linux64 tested on real hardware, see `Source/WebSocket/CLAUDE.md`; macOS not yet tested)
- `uMakerAi.WebSocket.Android.pas` - `TAndroidSSLTransport` — TLS via `javax.net.ssl.SSLSocketFactory` (JNI; compiles, not yet tested on real hardware)
- `uMakerAi.WebSocket.Plain.pas` - `TPlainTransport` — TCP sin cifrado para `ws://` (Windows ws2_32 / POSIX). Antes `ws://` abría TLS igual y contra un servidor HTTP plano el handshake quedaba colgado sin error

**Realtime (`Source/Realtime/`)**: Real-time audio streaming (STT via WebSocket)
- `uMakerAi.Realtime.pas` - Abstract base `TAiRealtimeBase` + `TAiRealtimeFactory`; resampler PCM16, VAD modes, thread-safe events
- `uMakerAi.Realtime.AiConnection.pas` - `TAiRealtimeConnection` universal connector (same pattern as `TAiChatConnection`)
- `uMakerAi.Realtime.OpenAI.pas` - `TAiOpenAiRealtimeSTT` — WebSocket to `wss://api.openai.com/v1/realtime`, 24 kHz PCM16; full implementation
- `uMakerAi.Realtime.OpenAI.Live.pas` - `TAiOpenAiLiveChat` — OpenAI GPT-Live (`gpt-live-1`), voz full-duplex; delega el razonamiento a un modelo Responses (default) o a cualquier `TAiChatConnection` (`DelegateChat`); probado runtime
- `uMakerAi.Realtime.Gemini.pas` - `TAiGeminiRealtimeSTT` — 16 kHz PCM16; **stub, pendiente implementación**
- `uMakerAi.Realtime.Grok.pas` - `TAiGrokRealtimeChat` — xAI Grok Voice speech-to-speech, `wss://api.x.ai/v1/realtime`, protocolo compatible OpenAI Realtime, 24 kHz PCM16; probado runtime (ver `Source/Realtime/CLAUDE.md`)
- `uMakerAi.Realtime.WebSocket.pas` - compatibility shim; re-exports `TAiRealtimeWSClient` → `TAiWSClient` (Source/WebSocket/)

**ChatUI (`Source/ChatUI/`)**: FMX visual components
- `TAIChatView` - Skia-native virtualized chat renderer (Markdown, code blocks, attachments, footer, action buttons, task steps)
- `TAIChatInput` - Text/voice/attachment input bar with voice-call button
- `TChatList` / `TChatBubble` / `TChatInput` - **deprecated** since 4.0, kept only so old apps compile (see [Source/ChatUI/CLAUDE.md](Source/ChatUI/CLAUDE.md))

### Key Design Patterns

**Universal Connector Pattern**: `TAiChatConnection` abstracts provider differences. Set `DriverName` property to switch between providers without code changes.

**Media File Abstraction**: `TAiMediaFile` handles images, PDFs, audio across all providers. Use `TAiFileCategory` to identify file types.

**Chat State Machine**: All chats follow states defined in `TAiChatState` (acsIdle -> acsConnecting -> acsWriting -> acsToolCalling -> acsReasoning -> acsFinished/acsError). Additional states: `acsWaitingForInput` for interactive flows.

**Driver Registration**: each driver unit registers its class in its own `initialization` (`TAiChatFactory.Instance.RegisterDriver(TAiXxxChat)`); `uMakerAi.Chat.Initializations.pas` imports every driver unit and registers per-model params with `TAiChatFactory.Instance.RegisterUserParam()`. Custom drivers inherit from `TAiChat`.

**Model Capabilities Configuration (v3.3)**: Model capabilities are configured per-provider and per-model in `uMakerAi.Chat.Initializations.pas` usando el nuevo sistema unificado:
- `ModelCaps` (`TAiCapabilities`) — capacidades nativas del modelo vía completions (e.g., `[cap_Image, cap_Reasoning]`)
- `SessionCaps` (`TAiCapabilities`) — capacidades deseadas en la sesión; **Gap = SessionCaps − ModelCaps** activa bridges automáticamente
- `ThinkingLevel` — nivel de razonamiento (`tlLow`, `tlMedium`, `tlHigh`)
- `Tool_Active` — habilita function calling

**API eliminada (no usar en `RegisterUserParam`):** `NativeInputFiles`, `NativeOutputFiles`, `ChatMediaSupports`, `EnabledFeatures` fueron eliminados de la API pública. Existen internamente en el engine (calculados automáticamente desde `ModelCaps`/`SessionCaps` vía `SetModelCaps`/`EnsureNewSystemConfig`), pero NO deben usarse directamente.

### Agent Graph Execution Model

Agents use a directed graph with nodes (`TAIAgentsNode`) and links (`TAIAgentsLink`):
- **Link modes**: `lmFanout` (parallel), `lmConditional` (if/else), `lmManual`, `lmExpression` (binding expressions)
- **Join modes**: `jmAny` (first arrival wins), `jmAll` (wait for all inputs)
- **Execution status**: `esRunning`, `esCompleted`, `esError`, `esTimeout`, `esAborted`
- Nodes communicate via `TAIBlackboard` shared state dictionary

## Key Files Reference

| Task | Primary File |
|------|-------------|
| Add new LLM provider | `Source/Chat/uMakerAi.Chat.*.pas` (inherit from `TAiChat`) |
| Configure model capabilities | `Source/Chat/uMakerAi.Chat.Initializations.pas` |
| Modify capability orchestration | `Source/Core/uMakerAi.Chat.pas` (`RunNew` privado, `EnsureNewSystemConfig`) |
| Add TAiCapability value | `Source/Core/uMakerAi.Core.pas` (`TAiCapability` enum) |
| Modify function calling | `Source/Tools/uMakerAi.Tools.Functions.pas` |
| RAG vector operations | `Source/RAG/uMakerAi.RAG.Vectors.pas` |
| RAG graph operations | `Source/RAG/uMakerAi.RAG.Graph.Core.pas` |
| Agent orchestration | `Source/Agents/uMakerAi.Agents.pas` |
| MCP server creation | `Source/MCPServer/uMakerAi.MCPServer.Core.pas` |
| Add Realtime STT provider | `Source/Realtime/uMakerAi.Realtime.pas` (inherit `TAiRealtimeBase`) |
| Realtime universal connector | `Source/Realtime/uMakerAi.Realtime.AiConnection.pas` |
| Version/feature flags | `Source/Core/uMakerAi.Version.inc` |
| Textos traducibles (`AiStr`/`AiFmt`, tablas por idioma) | `Source/Core/uMakerAi.Localization.pas`, `uMakerAi.Lang.En.pas` (base), `uMakerAi.Lang.Es.pas`, `uMakerAi.Lang.Pt.pas` — ver `Source/Core/CLAUDE.md` › Localización |

## Naming Conventions

- Unit prefix: `uMakerAi.` (e.g., `uMakerAi.Chat.OpenAi.pas`)
- Class prefix: `TAi` or `TAI` (e.g., `TAiChat`, `TAIAgentManager`)
- Interface prefix: `IAi` (e.g., `IAiPdfTool`, `IAiVisionTool`)
- Driver naming: `TAi[Provider]Chat` (e.g., `TAiOpenChat`, `TAiClaudeChat`, `TAiGeminiChat`). Exception: `TCohereChat` does not follow this convention.

## Delphi Version Compatibility

### Compiler Version Reference

| CompilerVersion | Delphi Version | Support Level |
|-----------------|----------------|---------------|
| 34.0 | Delphi 10.4 Sydney | Limited (minimum supported) |
| 35.0 | Delphi 11 Alexandria | **Full support** |
| 36.0 | Delphi 12 Athens | **Full support** (primary conditional split) |
| 37.0 | Delphi 13 Florence | Full support (latest tested) |

### Key Conditional Split: CompilerVersion 36

The codebase has 79 conditional compilation directives. The primary split is at CompilerVersion 36 (Delphi 12):

- **< 35**: Uses `uJSONHelper.pas` for missing TJSONObject helper methods
- **>= 35**: Uses native `System.JSON` helpers, `TRESTClient.SynchronizeEvents := False`
- **< 35**: `TMultipartFormData.AddStream` without `AShareOwnership` parameter (Delphi 10.4 only)
- **>= 35**: `TMultipartFormData.AddStream` with `AShareOwnership: Boolean` parameter (Delphi 11+)
- **>= 36**: `TThread.ForceQueue` available (Delphi 12+); use `TThread.Queue` as fallback for D11

```pascal
{$IF CompilerVersion >= 34}  // Delphi 10.4 Sydney+
  Client.SynchronizeEvents := False;
{$IFEND}

{$IF CompilerVersion < 35}
uses uJSONHelper;  // JSON helper for older Delphi versions
{$ENDIF}
```

### Feature Flags (uMakerAi.Version.inc)

All `MAKERAI_HAS_*` feature flags are `True` by default (OpenAI, Whisper, Embeddings, Tool Calling, RAG Vector/Graph, MCP, Chat Connection, UI Components, Agents). Platform flags: Windows, Linux, Mobile are `True`; **macOS is `False`** (incomplete). `MAKERAI_API_LEVEL = 42`.

## Thread Safety Notes

### Critical Sections (TCriticalSection)

| Lock | Class | Protects |
|------|-------|----------|
| `FLock` | `TAiChatMessage` | Media file list operations |
| `FLock` | `TAIBlackboard` | Shared state dictionary |
| `FJoinLock` | `TAIAgentsLink` | Join counter for multi-input nodes |
| `FActiveTasksLock` | `TAIAgentManager` | Active task count tracking |
| `FOutputLock` | `TAiMCPStdioServer` | Stdout writes from multiple threads |
| `FSessionsLock` | `TAiMCPSSEHttpServer` | SSE session list |
| `FCS` | `TAiVoiceMonitor` | Audio capture state |

### Thread Queuing

- `TThread.Queue(nil, proc)` -- used by all Chat drivers and UI components for non-blocking main-thread updates (40+ call sites)
- `TThread.Synchronize(nil, proc)` -- used by Agents (node callbacks) and Gemini live streaming for blocking synchronization
- `TThreadedQueue<TJSONObject>` -- async message buffering in MCP Client
- `TThreadedQueue<string>` -- SSE outbox in MCP Server

### Thread Pools

- `TAIAgentManager.FThreadPool: TThreadPool` -- executes agent node callbacks on worker threads
- Agent `OnExecute` handlers run on pool threads; use `TThread.Synchronize` to access UI

### Gemini Live Streaming

`TMonitor.Enter/Exit(FPendingScreenshots)` protects a shared screenshot list during Gemini's real-time video streaming.

## Adding a New LLM Provider

1. Create `Source/Chat/uMakerAi.Chat.[ProviderName].pas` inheriting from `TAiChat`
2. Implement required abstract methods for API communication
3. Register the class in the unit's `initialization` (`TAiChatFactory.Instance.RegisterDriver(TAiProviderNameChat)`), add the unit to the `uses` of `uMakerAi.Chat.Initializations.pas`, and register its params there (inside `InitChatModels`):
   ```pascal
   TAiChatFactory.Instance.RegisterUserParam('ProviderName', 'Max_Tokens',  '16000');
   TAiChatFactory.Instance.RegisterUserParam('ProviderName', 'Tool_Active', 'True');
   TAiChatFactory.Instance.RegisterUserParam('ProviderName', 'ModelCaps',   '[cap_Image]');
   TAiChatFactory.Instance.RegisterUserParam('ProviderName', 'SessionCaps', '[cap_Image]');
   // Modelo con reasoning:
   TAiChatFactory.Instance.RegisterUserParam('ProviderName', 'my-model', 'ModelCaps',    '[cap_Image, cap_Reasoning]');
   TAiChatFactory.Instance.RegisterUserParam('ProviderName', 'my-model', 'ThinkingLevel', 'tlMedium');
   ```
4. Add the unit to `MakerAI.dpk` package

## Dependencies

All packages require standard Delphi RTL, RESTComponents, LiveBindings, and Indy. Additional notable dependencies:

- **MakerAi.RAG.Drivers.dpk**: FireDAC (PostgreSQL database access)
- **MakerAi.UI.dpk**: FMX (FireMonkey visual framework)
- **MakerAiDsg.dpk**: VCL + `designide` (design-time IDE integration only)

### Package Dependency Chain

```text
MakerAI.dpk (standalone - no internal deps)
   ^
   |--- MakerAi.RAG.Drivers.dpk (requires MakerAI + FireDAC)
   |--- MakerAi.UI.dpk (requires MakerAI + FMX)
   |--- MakerAiDsg.dpk (requires MakerAI + VCL + DesignIDE)
```

## Environment Variables

API keys use the `@VAR_NAME` convention. When a key property starts with `@`, the framework resolves it via `GetEnvironmentVariable()` at runtime (handled in `TAiChat.ApiKey` getter and `TParamsRegistry`).

**Convention:** Each provider uses `[PROVIDER]_API_KEY` (e.g., `OPENAI_API_KEY`, `CLAUDE_API_KEY`, `GEMINI_API_KEY`, `GROQ_API_KEY`, `DEEPSEEK_API_KEY`, `KIMI_API_KEY`, `GROK_API_KEY`, `MISTRAL_API_KEY`, `COHERE_API_KEY`). `OLLAMA_API_KEY` is usually empty for local setups.

```pascal
AiConnection.Params.Values['ApiKey'] := '@OPENAI_API_KEY';  // TAiChatConnection: no tiene propiedad ApiKey
AiOpenChat1.ApiKey := '@OPENAI_API_KEY';                   // drivers directos (TAiChat.ApiKey)
AiOpenChat1.ApiKey := 'sk-...';                            // Literal key
```

## Error Handling

### Custom Exception Classes

| Exception | Module | When Raised |
|-----------|--------|-------------|
| `EVGQLParserError` | RAG/VQL | Invalid VQL syntax (lexer/parser errors) |
| `EVGQLTranslationError` | RAG/VQL | VQL-to-SQL compilation failures |
| `EMCPClientException` | MCPClient | MCP transport or protocol errors |
| `EPythonArchitectureError` | Utils | Python architecture mismatch (x86 vs x64) |

### Error Patterns

- **Chat state machine**: Errors transition to `acsError` state; handle via `OnStateChange` event
- **Agent graph**: Invalid graph structure (missing nodes, circular deps) raises `Exception` during `Validate()`
- **API errors**: HTTP errors from providers are caught in `try/except` and surfaced via `OnError` events
- Most validation uses `Exception.Create(msg)` or `Exception.CreateFmt(msg, [args])` -- catch with `on E: Exception do`

## Component Selection Guide

### TAiChat vs TAiChatConnection

| Component | Use When | Avoid When |
|-----------|----------|------------|
| `TAiChatConnection` | Provider-agnostic code, switching providers at runtime via `DriverName` | You need provider-specific API features |
| `TAi[Provider]Chat` | Direct access to provider-specific features, fine-grained control | You want portable/switchable code |

### RAG: Vector vs Graph

| Approach | Use When | Avoid When |
|----------|----------|------------|
| `TAiRAGVector` (Vector RAG) | Document Q&A, similarity search, semantic retrieval | Relationship-heavy data, traversal queries |
| RAG Graph (`uMakerAi.RAG.Graph.Core`) | Knowledge graphs, entity relationships, traversal queries | Simple document similarity search |

### MCP Server Transports

| Transport | Use When | Protocol |
|-----------|----------|----------|
| StdIO | IDE integration, Claude Desktop, local tools | stdin/stdout |
| HTTP | REST API integration, request/response pattern | HTTP POST |
| SSE | Streaming responses, real-time updates (experimental) | Server-Sent Events |
| Direct | In-process usage, no IPC overhead | Direct method calls |

## Troubleshooting

**Package installation fails with BPL version conflict**

1. Close all Delphi instances
2. Delete existing BPL files from Delphi's BPL output directory
3. Recompile packages in the correct order (MakerAI -> RAG.Drivers -> UI -> Dsg)

**"Unit not found" compilation errors**

Verify all 16 library paths are added to Delphi Library Path (see [Required Library Paths](#required-library-paths)).

**API key not resolving**

Ensure the environment variable is set system-wide (not just in the current terminal). The `@VAR_NAME` syntax requires `GetEnvironmentVariable()` to find the value at runtime.

**JSON parsing errors on older Delphi versions**

Delphi < 11 (CompilerVersion < 35) requires `uJSONHelper.pas` in the uses clause. This is handled automatically via conditional compilation, but verify the unit is accessible in the library path.

**MCP SSE Server intermittent connectivity**

The SSE transport is experimental. For production use, prefer StdIO or HTTP transport.

## External Documentation

Detailed documentation is available in `Docs/Version 3/`:

| Document | Description |
|----------|-------------|
| `Manual Instalacion.docx` | Installation guide |
| `uMakerAi-ChatConnection.docx` | Complete TAiChatConnection guide with examples |
| `uMakerAi.Chat.docx` | Core chat system reference |
| `TAiChatClaude-Guia de Uso.docx` | Claude provider-specific guide |
| `TAiChatGemini-Guia de Uso.docx` | Gemini provider-specific guide |
| `uMakerAi-RAG.docx` | RAG system documentation |
| `uMakerAI-RAGGraph.docx` | Graph RAG documentation |
| `uMakerAi.ToolFuncions.docx` | Function calling / Tools documentation |
| `TAiAgentes-FLUENT GRAPH BUILDER.docx` | Agent graph builder guide |
| `uMakerAi-MCP.Server.EN.pdf` | MCP Server guide (English) |
| `uMakerAi-MCP.Server.ES.pdf` | MCP Server guide (Spanish) |
| `uMakerAi-Agents.ES.pdf` | Agents documentation (Spanish) |
| `uMakerAi-RAG.ES.pdf` | RAG documentation (Spanish) |
| `uMakerAi-AudioBridge.md` | Audio bridge for real-time call translation: loopback/mic capture, playback to selectable device, VB-CABLE setup & distribution licensing (Spanish) |
| `uMakerAi-Skills.md` / `.EN.md` | Skills en formato SKILL.md: `TAiSkills` (bajo demanda con `use_skill`/`read_skill_file`), `TAiSkill` + `TLLMNode`, `TAiPrompts.ApplySkill`, registry PPM y seguridad |

## Navigation

**This project uses a tiered CLAUDE.md system.** Each `Source/` subdirectory and each demo has its own `CLAUDE.md` with module-specific guidance. Read the relevant sub-CLAUDE.md before working on a specific module.

### Source Modules

| Directory | Documentation |
|-----------|---------------|
| [Source/](Source/CLAUDE.md) | Top-level source overview |
| [Source/Core/](Source/Core/CLAUDE.md) | Foundation classes, TAiChat, TAiMediaFile |
| [Source/Chat/](Source/Chat/CLAUDE.md) | LLM provider drivers |
| [Source/Agents/](Source/Agents/CLAUDE.md) | Agent orchestration framework |
| [Source/RAG/](Source/RAG/CLAUDE.md) | Retrieval-Augmented Generation |
| [Source/MCPServer/](Source/MCPServer/CLAUDE.md) | MCP server implementations |
| [Source/MCPClient/](Source/MCPClient/CLAUDE.md) | MCP client connector |
| [Source/Tools/](Source/Tools/CLAUDE.md) | Function calling, Shell, ComputerUse |
| [Source/ChatUI/](Source/ChatUI/CLAUDE.md) | FMX visual components |
| [Source/Realtime/](Source/Realtime/CLAUDE.md) | Real-time STT drivers (OpenAI WebSocket, Gemini stub) |
| [Source/WebSocket/](Source/WebSocket/CLAUDE.md) | RFC 6455 WebSocket client + TLS transports (SChannel/OpenSSL) |
| [Source/Utils/](Source/Utils/CLAUDE.md) | Voice monitor, diff updater |
| [Source/Design/](Source/Design/CLAUDE.md) | Design-time property editors |
| [Source/Resources/](Source/Resources/CLAUDE.md) | Embedded resources |

### Demos & Docs

| Directory | Documentation |
|-----------|---------------|
| [Demos/](Demos/CLAUDE.md) | Demo projects overview |
| [Tests/RegressionSuite/](Tests/RegressionSuite/CLAUDE.md) | Suite de regresión (MCP, agentes, A2A, guardrails, evals) |
| [Tests/Integration/](Tests/Integration/CLAUDE.md) | Pruebas de integración contra APIs reales (antes demos 014, 068 y 069) |
| [Demos/CppBuilder/](Demos/CppBuilder/CLAUDE.md) | Demos en C++Builder: nueve de consola (chat, funciones, RAG, MCP, agentes, herramientas, memoria, aprobación, guardrails) y uno FMX con `TAIChatView` |
| [Docs/](Docs/CLAUDE.md) | Documentation index |
