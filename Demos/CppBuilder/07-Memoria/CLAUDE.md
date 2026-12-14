# CLAUDE.md

Demo C++ 07: el `097-ChatMemoryLadera` de Delphi en C++Builder. Marta cuenta sus gustos, el analizador los guarda y en otra sesión, con un chat nuevo, Lucía los recuerda.

## Qué muestra

- `TAiMemory` (paquete `MakerAi.RAG.Drivers`) sobre SQLite con FTS5 y embeddings de OpenAI, `Namespace` por cliente.
- `PersistentMemory` + `MemoryTokenBudget` en el chat, `Analyzer` (`gpt-6-luna`) con `AnalyzeNow` al cerrar la sesión, `Recall` y `BuildContext`.
- FireDAC en consola: los `#include` del driver de SQLite y las factories, sin `#pragma link` (vienen en los paquetes de FireDAC). El `.cbproj` suma `FireDAC;FireDACCommonDriver;FireDACCommon;FireDACSqliteDriver;MakerAi.RAG.Drivers`.

## SQLite con FTS5

`TAiMemory` necesita FTS5. Al arrancar, el demo abre una base `:memory:`, lee `sqlite_version()` y crea una tabla `fts5`; si falla, avisa con la versión cargada y el enlace de descarga (https://sqlite.org/download.html, `sqlite-dll-win-x86-*.zip` en Win32) y sale con código 1, antes de gastar llamadas.
El `sqlite3.dll` de 32 bits de `bin` de RAD Studio es la 3.8.10, sin FTS5; el de `bin64` (3.45.3) sí lo trae. No se incluye la DLL en el repo: binario sin firma que habría que actualizar a mano.

## Uso

```bash
Memoria.exe            # sesión 1 + sesión 2 (base nueva)
Memoria.exe --sesion2  # solo la sesión 2, con lo guardado
```

## Probado (dic 13 2026)

Win64x y Win64: 2 memorias guardadas (prensa francesa sin azúcar; frutales, pero el Nariño le pareció ácido) y en la sesión 2 Lucía las usa. Win32 (dic 13): igual, con un `sqlite3.dll` 3.45.2 de 32 bits junto al `.exe`. Dic 14: sin esa DLL sale el aviso (`SQLite 3.8.10.2 no trae FTS5`, código 1); con ella, la sesión 2 en Win32 y Win64x sigue igual.
