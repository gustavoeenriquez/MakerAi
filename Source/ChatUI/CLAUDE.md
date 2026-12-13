# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

ChatUI is a Delphi FMX visual components library providing chat interface components for AI applications. Part of the MakerAI framework. All components are registered in the 'MakerAI UI' component palette.

> **Componentes actuales: `TAIChatView` (`AIChat.Control.FMX`) y `TAIChatInput` (`AIChat.Input`)**, descritos al final de este archivo. `TChatList`, `TChatBubble`, `TChatInput` y `uMakerAi.Utils.ScreenCapture` (abajo) están marcados `deprecated`. Desde nov 2026 ningún demo de `Demos/` usa los componentes de chat viejos (012 y 041 fueron los últimos) y el 066 pasó a `AIChat.ScreenCapture`; solo los capítulos 35 y 36 del libro (`Demos/Libro`) siguen con `uMakerAi.Utils.ScreenCapture` (usan su `SaveToFile`, que el nuevo no tiene). Al migrar: `AddBubble(..., AInbound)` existe por compatibilidad, pero en la vista nueva `AInbound = True` es el **usuario**; no hay `ActiveMediaFile`, `RecalcSize`, `OnBeforeAddBubble`, `AddStatus` ni `GetAttachments`, y `OnMediaFileDblClick` se declara pero nunca se dispara (usar `OnAttachmentOpen`).

## Components

### TChatList (`uMakerAi.UI.ChatList.pas`)
Scrollable chat message container managing bubble layout and persistence.
- Wraps TVertScrollBox with internal TFlowLayout (`FContentLayout`)
- Handles message grouping (consecutive same-user messages via `GroupConsecutiveMessages`)
- JSON-based serialization: `SaveToStream()` / `LoadFromStream()` with version control
- Properties: `InboundColor`, `OutboundColor`, `MaxBubbleWidthPercent` (0.1-1.0), `AutoScroll`
- Events forwarded from bubbles: `OnBubbleAvatarClick`, `OnBubbleMoreOptionsClick`, `OnMediaFileDblClick`
- Attachment context menu: Assign `AttachmentPopupMenu` property, access `ActiveMediaFile` in menu handlers

### TChatBubble (`uMakerAi.UI.ChatBubble.pas`)
Individual message bubble with rich content support.
- Custom-painted control with tail styles: `tsSimple`, `tsOrganic`, `tsComic`, `tsSharp`
- Content via `FContentLayout`: TMemo (text), TImage (images), TLayout (documents)
- `AddContent(Text, MediaFiles)` - Clears and rebuilds content (media first, text last)
- `AppendText(Fragment)` - For streaming responses; creates TMemo if needed, calls `OnRecalculateRequired`
- Header section: Avatar (via `Images`/`ImageIndex` or direct `Avatar` bitmap), Title, Timestamp
- `TailPosition`: `tpLeft` (inbound) / `tpRight` (outbound)
- Serialization: `ToJsonObject()` / `LoadFromJsonObject()` with Base64-encoded media

### TChatInput (`uMakerAi.UI.ChatInput.pas`)
Multi-modal input control with text, media attachments, and voice.
- Regions: Image carousel (top, visible when attachments exist), TMemo (center), Button bar (bottom)
- Attachment handling: File dialog, clipboard paste, drag-drop (files + URLs), screenshot
- `ValidExtensions` property: Comma-separated list (e.g., 'jpg,jpeg,png,pdf,mp3')
- Voice integration via `VoiceMonitor: TAIVoiceMonitor` property
- Main event: `OnSendEvent(Sender, Prompt, MediaFiles, AudioStream)`
- `OnCancel` event triggered when user clicks send button during busy state
- `Busy` property: When True, shows cancel icon and disables input
- Call `ChatInput.Busy := False` after processing to re-enable input

### TScreenCapture (`uMakerAi.Utils.ScreenCapture.pas`)
Screen region selection and capture utility (Windows/macOS).
- `TScreenCapture.SelectArea(out Rect)`: Shows overlay form for region selection, returns True if selected
- `TScreenCapture.CaptureArea(Rect)`: Captures specified screen region as TBitmap
- Supports multi-monitor setups via virtual screen metrics

## Architecture Patterns

**Event Forwarding**: Bubble events propagate through TChatList to consumers.

**Content Layout**: Both TChatBubble and TChatInput use TLayout containers for flexible child positioning.

**Media Abstraction**: Uses `TAiMediaFile` from Core layer for uniform image/document/audio handling.

**State Management**: TChatInput `Busy` property controls UI state (send vs cancel button).

**Size Calculation**: `RecalculateSize(MaxWidth)` measures TMemo content, adds header/padding/icons, constrains to bounds.

**Resource Loading**: Icons loaded from embedded `UIResources.res` via `LoadImageFromResource()`. Document type icons (pdf, doc, audio, video, image, unknown) stored in `FDocIcons` dictionary.

## Thread Safety

- UI updates during streaming must use `TThread.Queue` or `TThread.Synchronize`
- `TChatInput.DoSendEvent` sets `Busy := True` synchronously before firing event
- `TChatList.ScrollToBottom` uses `TThread.ForceQueue` to ensure layout is complete

## Serialization Format

Chat history is persisted as JSON with structure:
```json
{
  "version": 1,
  "bubbles": [
    {
      "username": "User",
      "title": "User",
      "timestamp": "14:30",
      "tailPosition": 0,
      "bubbleColor": 4294967295,
      "imageIndex": -1,
      "text": "Hello",
      "mediaFiles": [...]
    }
  ]
}
```

## Integration

```delphi
// Display messages with attachments
ChatList.AddBubble('Hello', 'User', nil, True);  // Inbound (left tail)
ChatList.AddBubble('Response', 'Assistant', MediaFiles, False);  // Outbound (right tail)

// Handle input
procedure TForm1.ChatInput1SendEvent(Sender: TObject; const Prompt: string;
  MediaFiles: TAiMediaFiles; AudioStream: TMemoryStream);
begin
  ChatList.AddBubble(Prompt, 'You', MediaFiles, True);
  // Process with TAiChat driver, then:
  ChatList.AddBubble(Response, 'Assistant', nil, False);
  ChatInput.Busy := False;  // Re-enable input
end;

// Streaming response
Bubble := ChatList.AddBubble('', 'Assistant', nil, False);
// In OnReceiveData callback:
TThread.Queue(nil, procedure begin
  Bubble.AppendText(Fragment);  // Progressive rendering
end);

// Save/restore chat
ChatList.SaveToStream(FileStream);
ChatList.LoadFromStream(FileStream);

// Handle attachment double-click
procedure TForm1.ChatList1MediaFileDblClick(Sender: TObject;
  const ABubble: TChatBubble; const AMediaFile: TAiMediaFile);
begin
  ShellExecute(0, 'open', PChar(AMediaFile.FullFileName), nil, nil, SW_SHOW);
end;
```

## Key Constants

```delphi
// TChatBubble layout
HEADER_HEIGHT = 30;
AVATAR_SIZE = 24;
ICON_SIZE = 16;
CONTENT_PADDING = 8;

// TChatInput
IMAGE_WIDTH = 50;    // Attachment thumbnail size
MAX_MEMO_HEIGHT = 200;
MIN_FRAME_HEIGHT = 60;
```

## TAIChatView (`AIChat.Control.FMX.pas`, Skia): pie y acciones por mensaje (2026-10-15)

`TAIChatView` es el chat actual (lista virtual `AIChat.VirtualList`, pintor
`AIChat.Bubble`, modelo `AIChat.Types`); `TChatList`/`TChatBubble` de arriba
son los componentes antiguos. Cada `TAIChatMessage` tiene, ademas de texto y
adjuntos:

- **`Footer: string`** — linea pequeña y gris bajo la burbuja, a continuacion
  de la hora (`hh:nn  ·  footer`); puede ocupar varias lineas. Para lo que
  paso en el turno (tokens, duracion, herramientas) o el resultado de una
  pregunta. `TAIChatView.SetMessageFooter(idx, texto)`.
- **`Actions: TAIChatActions`** — botones DENTRO de la burbuja, bajo el
  contenido: `TAIChatAction.Make(id, caption, asDefault|asPrimary|asDanger)`;
  se envuelven en filas si no caben. Clic → `OnMessageAction(Sender, Msg,
  MsgIndex, ActionId)`; el host decide que significa (aprobar/rechazar una
  tool, continuar, abrir...). `SetMessageActions(idx, [...])` los pone,
  `SetMessageActions(idx, [])` los quita, `DisableMessageActions(idx)` los deja
  en gris sin clic (`ActionsEnabled`), que es lo que se hace cuando la pregunta
  ya se contesto: la burbuja queda como registro.
- **`Steps: TAIChatSteps`** — lo que hizo mientras producia el mensaje (una
  tool, una subtarea): `AddStep(idx, id, caption)` al empezar y
  `FinishStep(idx, id, ok, ms, detail)` al acabar (id '' = el ultimo en
  marcha). Bloque bajo el contenido, encima de las acciones: mientras algo
  corre, "⟳ caption (2 de 3)"; con un solo paso, "✓ caption" y su duracion a
  la derecha; con varios, "▸ N pasos · total" que se pliega/despliega al clic
  (`StepsExpanded`, hit `hkSteps`) a una fila por paso con icono (✓ ✗ ⟳),
  caption — detail y duracion. `FormatMs`: ms por debajo del segundo, "x,x s"
  hasta el minuto, "m min s s" despues. Filas de una linea con elipsis
  (`MakeLineParagraph`: `MaxLines=1`, `Ellipsis`).
- Persisten en el JSON del mensaje (`footer`, `actions[{id,caption,style}]`,
  `actions_enabled`, `steps[{id,caption,detail,status,ms}]`,
  `steps_expanded`), asi que una conversacion recargada muestra que se
  ofrecio, que se hizo y como quedo (un paso guardado "running" se carga
  como done: ya paso).

**Mensajes seguidos del mismo rol se unen** (`TAIChatView.MergeConsecutive`,
default True): `AddMessage`/`AddUserMessage`/`BeginAssistantMessage` de
usuario o asistente justo detras de otro del mismo rol lo añaden a esa
burbuja separado por un parrafo (borra su pie y actualiza la hora). No se une
a una burbuja con `Actions`, a una sellada con `SealLastMessage` (p. ej. antes
de una peticion de permiso), ni a mensajes de sistema; un mensaje de usuario
con adjuntos va siempre aparte. Los indices siguen valiendo
(`MessageCount - 1` = la burbuja unida) y `SetMessageText` sobre ella cambia
solo el ultimo tramo: `TAIChatMessage.MergeBase` guarda el texto anterior
(no se serializa). `LoadFromJSON` no une nada.

**Adjuntos en mensajes del asistente** (oct 25/2026): `AddAssistantMessage(AText,
AMediaFiles)` muestra una imagen generada, un audio o un archivo producido por
una herramienta en una burbuja propia del asistente (misma mecanica que
`AddUserMessage`: `TAIChatAttachment` por archivo, bytes precargados, y nunca se
une a la burbuja anterior). `AddBubble(..., AInbound = False)` con adjuntos
antes los ignoraba; ahora pasa por el mismo camino. Encontrado con la app del
capitulo 31 del libro (`crear_imagen` / `crear_video`).

**Llamada de voz en `TAIChatInput`**: `CallVisible` pinta un telefono a la
izquierda del microfono (o de enviar). Clic → `OnCallToggle(Sender,
AActivate)` y el estado pasa a `csConnecting` (colgar = `csOff` al
instante). El host lo enlaza con el realtime con `NotifyCallConnecting`,
`NotifyCallConnected` (OnSessionReady), `NotifyCallEnded` (OnDisconnected /
error / colgar), `NotifyCallUserSpeaking(bool)` y `NotifyCallAITalking(bool)`;
en llamada el boton es rojo con el auricular girado y un aro de estado
(naranja conectando, verde hablas tu, azul habla la IA). Durante la llamada
el microfono NO dicta: silencia (`OnCallMute(Sender, AMuted)`, `CallMuted`;
verde = escucha, rojo tachado = silenciado; `NotifyCallEnded` lo reinicia).

Como esta hecho: `TAIChatBubbleLayout` lleva `ActionRects` (doc coords),
`StepsRect` y `FooterH`; `ComputeLayout` suma el bloque de pasos
(`StepsBlockHeight` + `STEP_T_GAP`) y `ACT_T_GAP` + filas de `ACT_H` al alto
de la burbuja y mide el pie con `MeasurePlainH`; los bloques van DEBAJO del
contenido a proposito: asi `RendererY` (seleccion de texto, copiar codigo) no
cambia; `Paint` pinta los botones
(colores segun claro/oscuro por `MD.BgColor`, hover por `AHovAction`) y
registra un `hkAction` por boton en `HitAreas` (`URL` = id, `ActionIndex`);
el control resuelve el clic en `MouseDown` y el hover/cursor en `MouseMove`
(`TAIChatVirtualList.SetHoverAction`). Regla de la unidad: cualquier variable
Skia (`ISkPaint`, `ISkParagraph`) va en la seccion `var` externa de `Paint`.

## C++Builder (dic 13 2026)

`AIChat.Control.FMX` da en C++ el namespace `Aichat::Control::Fmx`: dentro de él, `Fmx::Skia` del `.hpp` generado apuntaba a la propia unidad y no compilaba, y el `using namespace Aichat::Control` implícito volvía ambiguo `Fmx` en las cabeceras siguientes (`AIChat.Input.hpp`, `AIChat.ScreenCapture.hpp`). La unidad emite con `{$HPPEMIT}` alias de `Fmx::Skia`/`Types`/`Menus` dentro de su namespace y `#define NO_USING_NAMESPACE_AICHAT_CONTROL`. Si se agrega a la interfaz otro `Fmx::Xxx` (otra unidad FMX en el `uses`), sumar su alias. Las líneas con llaves van como `(*$HPPEMIT '...'*)`: una `}` dentro de `{$...}` cierra la directiva. Lo usa `Demos/CppBuilder/10-ChatVentana`.

## Textos traducibles (nov 09/2026)

Todo texto visible de `TAIChatView`/`TAIChatInput` sale de `AiStr`/`AiFmt` (`uMakerAi.Localization`, claves `chatui.*` en `Source/Core/uMakerAi.Lang.En.pas` y `.Es.pas`): menú contextual, prefijos de rol de "Copiar conversación", botones dibujados por el renderer (Copiar/Copiado en bloques de código, Abrir/Copiar/Guardar en la tarjeta de medio), "N pasos", menú de adjuntos (`MENU_KEYS`) y filtro del diálogo de archivos. El menú contextual se rehace en cada apertura (`ApplyMenuTexts`) y lo dibujado se pide al pintar, así que un cambio de `TAiLocale.Language` en ejecución se ve sin recrear el control. El botón Copiar del bloque de código pasó de 52 a 64 px de ancho para que quepa "✓ Copiado". Los componentes obsoletos (`TChatList`, `TChatBubble`, `TChatInput`) no se traducen. Al agregar un texto: clave en las dos tablas y `python Tests/Localization/hardcoded_strings.py --check-keys`.

## Navigation

> See [../CLAUDE.md](../CLAUDE.md) for source directory overview and [../../CLAUDE.md](../../CLAUDE.md) for project overview.
