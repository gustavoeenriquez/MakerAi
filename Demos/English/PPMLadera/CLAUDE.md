# PPMLadera (English copy of `Demos/Libro/cap32-ppm/PPMLadera`)

Console demo for chapter 32 of the book "AI with Delphi": PPM, the package registry of the MakerAI
ecosystem (https://registry.cimamaker.com), used from Delphi. Café La Ladera and Lucía, its virtual
barista; everything is fictitious. English translation of the Spanish console (same flow, same
components); the Spanish original stays untouched in `Demos/Libro/cap32-ppm`.

## Switches (no arguments = all of them)

| Switch | What it shows | Needs |
|---|---|---|
| `--prompts` | `TAiPrompts`: a local template with `<#vars>`, `SearchPPM('code', 'prompt')` and `LoadFromPPM('commit-message')` (turns `{{var}}` into `<#var>`) | internet |
| `--skill` | `TAiSkills.LoadFromPPM('skill-contabilidad')`: a public SKILL.md, the catalog the model sees and what `use_skill` returns | internet |
| `--mcp` | `TAiFunctions.InstallMCPFromPPM('mcp-openmeteo')`: the developer installs the weather MCP server (into `~\.ppm\mcp\<name>`) and Lucía uses it to answer about the weather in Pitalito | `OPENAI_API_KEY` |
| `--automcp` | AutoMCP: with `AutoMCPConfig.Active` the model gets `ppm_search`, `ppm_install` and `call_mcp_tool`; it searches, installs and uses the weather server by itself, only what is in `AutoMCPConfig.Allowed` (`mcp-openmeteo`). `OnAutoMCPRequest` sees every candidate and applies `Allowed` by hand (with the event assigned, its decision is final) | `OPENAI_API_KEY` |

Without `OPENAI_API_KEY` sections C and D are skipped. `TAiGuardrails.OnCheckToolCall` prints every
tool call (`[tool] ...`), and `OnLog` prints the `[AutoMCP]` messages.

The packages used (`commit-message`, `skill-contabilidad`, `mcp-openmeteo`) are public packages
that already exist in the public registry: their names are not translated.

## Build and run

```bat
call "C:\Program Files (x86)\Embarcadero\Studio\37.0\bin\rsvars.bat"
msbuild PPMLadera.dproj /p:Config=Release /p:Platform=Win64
Win64\Release\PPMLadera.exe --mcp
Win64\Release\PPMLadera.exe --automcp
```

Model: `gpt-6-sol` through `TAiChatConnection` (OpenAI driver, synchronous). Output is flushed per
character (`SetTextBuf(Output, OutBuf, 1)`) so captures through a pipe look live.

## Glossary of renamed identifiers

`Tiene` -> `HasArg`, `Titulo` -> `Heading`, `Resumen` -> `Summary`, `TOyente` -> `TListener`
(`Revisar` -> `Review`, `Instalar` -> `Install`), `Conexion` -> `NewConnection`, `Todo` -> `RunAll`.
Local prompt template `cotizacion` -> `quote` (`<#Customer>`, `<#Quantity>`, `<#Coffee>`).
