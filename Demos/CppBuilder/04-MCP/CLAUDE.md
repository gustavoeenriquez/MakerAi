# CLAUDE.md

Demo C++ 04: el `100-MCPLadera` de Delphi en C++Builder. Funciones C++ publicadas por MCP; el mismo `.exe` es servidor y cliente.

## Qué muestra

| Pieza | Qué hace |
|---|---|
| `TAiMCPStdioServer` | `--servidor` (o `--protocol stdio`): publica un `TAiFunctions` (`inventario`, `precio_mayorista`) por stdio y termina cuando el cliente cierra stdin (`WaitForInputClosed`). En este modo no se llama a `InitConsole` ni se escribe en stdout: los avisos van a stderr. |
| `TAiFunctions::MCPClients` | El chat lanza este `.exe` con `--servidor` (`tpStdIo`, `Command`/`Arguments`) y el modelo recibe sus herramientas. |
| `OnLog` del cliente MCP | `TTrafico::McpLog` muestra cada `tools/call` y su resultado (con `TMonitor`, porque por HTTP llegan en paralelo). El JSON se lee con `GetValue(nombre)` + `dynamic_cast`: los `GetValue<T>` genéricos de Delphi no existen en C++. |
| `TAiMCPHttpServer` | `--http`: las mismas funciones en `http://127.0.0.1:8390/mcp` y el chat con `tpHttp`; `--servidor-http` solo el servidor. |

Lo que NO trae del Delphi: el modo `--trafico` (cada mensaje JSON-RPC).

## Uso

```bash
MCP.exe                     # chat por stdio (OPENAI_API_KEY, o --driver Claude)
MCP.exe --servidor          # servidor para Claude Desktop / Claude Code
MCP.exe --http [--port N]
MCP.exe --servidor-http [--port N]
```

## Probado (dic 13 2026)

- Chat por stdio con `--driver Claude`: Win64x y Win32. Las respuestas son las mismas del demo Delphi: 6 kg; 18 kg y 1.058.400 COP con el 10 %; agotado y 440.000 COP.
- `--http` en Win64x.
- Servidor solo, alimentado con JSON-RPC por stdin (`initialize` 2025-03-26 + `tools/call`): Win32, Win64 y Win64x. `narino` normaliza a Nariño Altura.
- El `SetPort` de `windows.h` rompía el enlace de `TAiMCPHttpServer::Port` (`undefined symbol SetPortA`): `Ladera.h` hace `#undef SetPort`.
