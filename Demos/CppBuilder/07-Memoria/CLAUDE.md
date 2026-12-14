# CLAUDE.md

Demo C++ 07: el `097-ChatMemoryLadera` de Delphi en C++Builder. Marta cuenta sus gustos, el analizador los guarda y en otra sesión, con un chat nuevo, Lucía los recuerda.

## Qué muestra

- `TAiMemory` (paquete `MakerAi.RAG.Drivers`) sobre SQLite con FTS5 y embeddings de OpenAI, `Namespace` por cliente.
- `PersistentMemory` + `MemoryTokenBudget` en el chat, `Analyzer` (`gpt-6-luna`) con `AnalyzeNow` al cerrar la sesión, `Recall` y `BuildContext`.
- FireDAC en consola: los `#include` del driver de SQLite y las factories, sin `#pragma link` (vienen en los paquetes de FireDAC). El `.cbproj` suma `FireDAC;FireDACCommonDriver;FireDACCommon;FireDACSqliteDriver;MakerAi.RAG.Drivers`.

## Uso

```bash
Memoria.exe            # sesión 1 + sesión 2 (base nueva)
Memoria.exe --sesion2  # solo la sesión 2, con lo guardado
```

## Probado (dic 13 2026)

Win64x y Win64: 2 memorias guardadas (prensa francesa sin azúcar; frutales, pero el Nariño le pareció ácido) y en la sesión 2 Lucía las usa. Win32 (dic 13): igual, con un `sqlite3.dll` 3.45.2 de 32 bits junto al `.exe`. El de 32 bits de `bin` de RAD Studio es la 3.8.10, sin FTS5, y con él falla (`no such module: fts5`).
