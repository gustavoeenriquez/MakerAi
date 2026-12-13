# CLAUDE.md

Demo C++ 06: el `096-ChatToolsLadera` de Delphi en C++Builder. El modelo actúa con tres herramientas del sistema, cada una con su límite.

## Qué muestra

- `cap_WebSearch`, `cap_TextEditor` y `cap_Shell` en `ModelCaps` (un `Set` de Delphi: `Caps << TAiCapability::cap_Shell`), y `ChatTools->ShellTool` / `ChatTools->TextEditorTool`.
- `TAiShell` con `SecurityMode = ssmAllowList` (solo comandos de lectura), `OnConsoleLog` y `OnSecurityViolation`.
- `TAiTextEditorTool::OnBeforeCommand` confina el editor a `trabajo_ladera` junto al `.exe` y le niega `delete`.
- Los eventos son métodos `__fastcall` de `TVigia`.

## Uso

```bash
HerramientasSistema.exe                    # OpenAI (OPENAI_API_KEY)
HerramientasSistema.exe --driver Claude
```

## Probado (dic 13 2026)

Con OpenAI (`gpt-6.2-sol`) en Win64x, Win64 y Win32: precio de referencia de la Federación con fecha y fuente, `inventario.md` creado, Sierra Nevada agotado y 49 bolsas, y el borrado bloqueado por la lista permitida.
