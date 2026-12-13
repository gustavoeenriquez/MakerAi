# CLAUDE.md

Demos de MakerAI en **C++Builder** (desde dic 13 2026). Son la versión C++ de cinco demos Delphi de la serie Café La Ladera; el `README.md` (en inglés, para usuarios) explica requisitos y trampas. Cada demo tiene su `CLAUDE.md` con lo probado.

| Carpeta | Origen Delphi | Qué muestra |
|---|---|---|
| `01-ChatStreaming` | `094-ChatStreaming` | Prompt de sistema, streaming por eventos, historial, guardar/abrir |
| `02-Funciones` | `Libro/cap11-herramientas` (`FuncionesLadera`) | `TAiFunctions` con funciones en C++ |
| `03-Conocimiento` | `Libro/cap13-conocimiento` (`ConocimientoLadera`) | Embeddings, `TAiRAGVector`, VQL; Jev opcional |
| `04-MCP` | `100-MCPLadera` | Servidor MCP (stdio y HTTP) y chat cliente en el mismo `.exe` |
| `05-GrafoAgentes` | `098-AgentGraphLadera` | Grafo con la API fluida y un `TLLMNode` |

## Compilar

```bash
msbuild Demos/CppBuilder/MakerAiCppDemos.groupproj /t:Build /p:Config=Release /p:Platform=Win64x   # o Win32, Win64
```

Los `.cbproj` toman las cabeceras de `$(BDSCOMMONDIR)\hpp\$(Platform)` y las bibliotecas de `$(BDSCOMMONDIR)\Dcp\$(Platform)` (Win32: `Dcp`), donde las deja la compilación de los paquetes de MakerAI. **Hay que recompilar los paquetes de MakerAI para cada plataforma** antes (Win64x incluida), o las cabeceras quedan viejas.

Para correr Win64/Win64x desde una consola, `$(BDSCOMMONDIR)\Bpl\Win64` o `Bpl\Win64x` en el `PATH` (cargan `MakerAI.bpl`). Win32 enlaza MakerAI estático y usa los `.bpl` del RTL de `bin`. Ojo: con `bin` de RAD Studio en el `PATH`, `grep` es el de Embarcadero (Turbo Grep, imprime `STDIN` y no filtra bien UTF-8).

## Reglas al escribir o portar un demo C++

- `#include "..\Common\Ladera.h"` primero: consola UTF-8 sin buffer, `InitArgs()` (usa `ParamStr`, no `argv`: sin `_UNICODE` `_TCHAR` es `char`), `Log`/`Write` con candado, `LogErr` (stderr), `ApiKeyFor`, `FaltaClave`, `Pesos`, `UnaLinea`, `BuscarCarpeta`, `ReadLine` (UTF-16 en consola real, UTF-8 por pipe). Además quita la macro `SetPort` de `windows.h`.
- `#pragma link "uMakerAi.Chat.Initializations"` en todo demo que use drivers.
- Eventos: métodos `__fastcall` de una clase que herede de `TObject`.
- `Format` puede ser ambiguo con `using namespace` de MakerAI (MCP, agentes): `System::Sysutils::Format`. En Win32 un `double` en `ARRAYOFCONST` es ambiguo: `FormatFloat` antes.
- Genéricos de Delphi: `TDictionary__2<String, String>(16)` (con `0` el constructor es ambiguo). Los métodos genéricos (`GetValue<T>` del JSON) no existen en C++: `GetValue(nombre)` y `dynamic_cast`.
- `TEvent` lleva 5 argumentos (`..., L"", false`); `TWaitResult` está en `System::Types`.
- Fuentes en UTF-8 con BOM y CRLF; textos con tilde como `L"..."`.
- Los `.cbproj` y el `.groupproj` los genera un script (`gen_cbproj.py`, fuera del repo): Win32 quita `MakerAI` de `PackageImports`/`LinkPackageImports`, pone `LinkPackageStatics=MakerAI.lib` y agrega `..\..\..\Source\Resources` (el `.lib` pide `uMakerAiResources.res`).

## Probado (dic 13 2026, RAD Studio 13.2)

Los cinco compilan en Win32, Win64 y Win64x con el grupo. Corridos contra los APIs reales (Claude Haiku 5.5 y OpenAI) en las tres plataformas; el detalle, en el `CLAUDE.md` de cada demo.
