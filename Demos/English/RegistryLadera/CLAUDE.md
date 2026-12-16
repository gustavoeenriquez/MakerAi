# RegistryLadera (English copy of `Demos/Libro/cap33-registry-corporativo/RegistryLadera`)

Console demo for chapter 33 of the book "AI with Delphi": the same code as chapter 32 (`PPMLadera`)
against a private, corporate PPM registry (PPMServer + PostgreSQL) running on this machine. What
changes in the code is ONE property: `PPMRegistryUrl` (or the `ARegistryUrl` parameter of
`TAiSkills.LoadFromPPM`, or `AutoMCPConfig.RegistryUrl`). The registry URL comes from the
`REGISTRY_LADERA` environment variable (default `http://127.0.0.1:8766`). Café La Ladera: company,
products and prices are fictitious. The Spanish original stays untouched in
`Demos/Libro/cap33-registry-corporativo`.

## Switches (no arguments = all of them)

| Switch | What it shows | Needs |
|---|---|---|
| `--health` | `GET /v1/health` of the corporate registry and of the public one (registry.cimamaker.com) | the local registry running |
| `--prompt` | `TAiPrompts` with `PPMRegistryUrl` = corporate: `SearchPPM('lucia', 'prompt')`, `LoadFromPPM('lucia-barista')`, `GetTemplate` with `customer`/`coffee` and a real `gpt-6-sol` answer with that system prompt (only if `OPENAI_API_KEY` is set) | registry |
| `--skill` | `TAiSkills.LoadFromPPM('skill-wholesale-quote', Corporate)` (skill name `wholesale-quote`) | registry |
| `--automcp` | AutoMCP with `AutoMCPConfig.RegistryUrl` = corporate and `Allowed = mcp-ladera-warehouse`: Lucía searches, installs the warehouse MCP server (`MCPLadera.exe` from demo 100, published as a package) and answers how many kilos of Huila Reserve are left | registry + `OPENAI_API_KEY` |

The video ran `RegistryLadera.exe --health --skill --automcp` (Spanish: `--salud --skill --automcp`).

## The local registry (`local-registry\`)

Step by step in `local-registry\README.md`. In short:

1. PostgreSQL with the `ppm_ladera_en` database (schema + migrations 001-003 from the `ppm` repo's
   `sql\`). The English copy uses its own database so its packages (same names as the Spanish
   ones, e.g. `lucia-barista`) never collide with the Spanish registry.
2. `PPMServer.exe` in `local-registry\` (copied from the Spanish demo; build it from
   https://github.com/gustavoeenriquez/ppm `server\` if missing; `*.exe` is git-ignored).
3. `PPM_DB_PASS` and `PPM_SECRET_KEY` in the environment, then `local-registry\start_registry.cmd`
   (port 8766, `PPM_HOST=127.0.0.1`, `PPM_ALLOW_AGENTS=1`, storage in `local-registry\storage`,
   which publishing regenerates). Only one registry can use 8766: stop the Spanish one first.
4. Register/login the `ladera` author, point `~\.ppm\config` at `http://127.0.0.1:8766` and
   `ppm publish` from each `pkgs\` folder.

Packages in `local-registry\pkgs\` (our own private packages, translated):

| Spanish | English | Type |
|---|---|---|
| `lucia-barista` (vars `cliente`, `cafe`) | `lucia-barista` (vars `customer`, `coffee`) | prompt |
| `skill-cotizacion-mayorista` (skill `cotizacion-mayorista`, `plantilla.md`) | `skill-wholesale-quote` (skill `wholesale-quote`, `template.md`) | skill |
| `mcp-bodega-ladera` | `mcp-ladera-warehouse` (tools `inventory`, `wholesale_price`; param `coffee`, `kilos`) | mcp |
| `agente-de-catalogo-de-cafe-la-ladera` | `cafe-la-ladera-catalog-agent` ("Café La Ladera Catalog Agent") | agent (A2A, Agent Card only) |

`pkgs\mcp-ladera-warehouse` needs `MCPLadera.exe` copied in before publishing: take it from the
ENGLISH copy of demo 100 (`Demos\English\100-MCPLadera`) so the tool names match the `.tool` schema (the Spanish binary exposes
`inventario`/`precio_mayorista`). `pkgs\cafe-la-ladera-catalog-agent` is published with
`ppm publish --desde-url http://127.0.0.1:8293` while the English copy of demo 093
(`Demos\English\093-A2AChatAgentTool`, `--agent-only`) serves the catalog agent; the CLI derives the package name from the Agent Card name, so that card must be named
"Café La Ladera Catalog Agent". Nothing here is published to the public registry.

## Build and run

```bat
call "C:\Program Files (x86)\Embarcadero\Studio\37.0\bin\rsvars.bat"
msbuild RegistryLadera.dproj /p:Config=Release /p:Platform=Win64
Win64\Release\RegistryLadera.exe --health --skill --automcp
```

## Glossary of renamed identifiers

`--salud` -> `--health`, `Corporativo` -> `Corporate`, `Salud` -> `Health`, `SaludDeLosDos` ->
`HealthOfBoth`, `AutoMCPCorporativo` -> `CorporateAutoMCP`, `PREGUNTA` -> `QUESTION`, `Sistema` ->
`SystemText`, `TOyente` -> `TListener`, `registro-local` -> `local-registry`, `LEEME.md` ->
`README.md`, `iniciar_registry.cmd` -> `start_registry.cmd`. `REGISTRY_LADERA` keeps its name.
