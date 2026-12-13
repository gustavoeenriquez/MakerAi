# CLAUDE.md

Demo C++ 01: el `094-ChatStreaming` de Delphi en C++Builder. Lucía, la barista virtual, con prompt de sistema, streaming e historial.

## Qué muestra

- `SystemPrompt` con la carta y las reglas (no sale del tema).
- Streaming: `Asynchronous=True`, `OnReceiveData` escribe cada pedazo y `OnReceiveDataEnd` avisa el final; el hilo principal espera con `CheckSynchronize(50)`. Mide el tiempo al primer pedazo.
- Historial: `Messages`, `NewChat`, `Messages->SaveToFile`/`LoadFromFile` (`historial_ladera.json` en la carpeta de trabajo).
- `TOyente` hereda de `TObject` y sus métodos `__fastcall` son los `__closure` de los eventos.

## Uso

```bash
ChatStreaming.exe                       # OpenAI (OPENAI_API_KEY)
ChatStreaming.exe --driver Claude       # cualquier driver registrado
ChatStreaming.exe --sin-streaming
ChatStreaming.exe --interactivo         # /nuevo /guardar /cargar /historial /salir
```

## Probado (dic 13 2026)

Con `--driver Claude` (`claude-haiku-5-5`): charla guiada completa en Win64x (primer pedazo a ~600 ms, rechaza la tarea de matemáticas, recuerda "ese" café, olvida tras `NewChat` y recuerda tras `LoadFromFile`); `--interactivo` con entrada por pipe en Win32 y Win64.
