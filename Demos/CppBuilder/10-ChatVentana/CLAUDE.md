# CLAUDE.md

Demo C++ 10: el `095-ChatViewLadera` de Delphi en C++Builder, **app FMX**. Lucía con ventana: burbujas, imágenes, PDF y voz.

## Qué muestra

- Formulario en `uChatVentana.fmx` + `.h` (`__published`) + `.cpp`; `main.cpp` con `FMXmain` y `USEFORM`.
- Streaming en burbujas (`BeginAssistantMessage`/`AppendToken`/`FinishMessage`), paso "Pensando" (`AddStep`/`FinishStep`), pie con tokens (suma del caché, como el Delphi).
- Los eventos de la conexión llegan desde otro hilo: `TThread::Queue(NULL, [this, aText]() {...})` con lambda; el turno corre en `TTask::Run` con lambda.
- Imagen y PDF nativos (`ModelCaps` de OpenAI), nota de voz por el puente de `cap_Audio` con `TAiOpenAiSpeechTool` (`gpt-transcribe`), transcripción en la burbuja del usuario.
- Combo de proveedor, Nueva/Guardar/Abrir, cierre seguro a mitad de turno (`FormCloseQuery`).

Lo que NO trae del Delphi: el combo de idioma y las opciones de video (`--tecleo`, `--pausa`, `--tamano`, `--marcas`).

## Uso

```bash
ChatVentana.exe
ChatVentana.exe --prueba "pregunta" "@C:\ruta\bolsa.png|¿Qué café es este?" "@C:\ruta\nota.wav|" --captura x.png
```

`sk4d.dll` (Skia) junto al `.exe`: está en `Redist\win32` / `Redist\win64` de RAD Studio. Win32 enlaza `secur32.lib` (`#pragma comment`): MakerAI estático trae la unidad TLS de WebSocket.

## Probado (dic 13 2026)

Con OpenAI (`gpt-6.2-sol`) y `--prueba`, con las fotos y la nota de `Demos/Libro/cap09-sentidos/media`: Win64x (texto, foto de la bolsa y nota de voz transcrita), Win64 (foto) y Win32 (nota de voz). Este demo hizo falta para arreglar la cabecera de `AIChat.Control.FMX` (`{$HPPEMIT}` con alias de `Fmx`).
