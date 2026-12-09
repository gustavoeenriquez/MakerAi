# CLAUDE.md

Demo 106: un cliente MCP contra un servidor remoto real, Floo. Es el complemento de los demos 031, 032, 075 y 100, que levantan su propio servidor.

## Qué muestra

| Pieza | Qué hace |
|---|---|
| `TMCPClientHttp` | Se conecta por Streamable HTTP a `https://api.getfloo.com/mcp`, lista las herramientas de Floo (unas 40: `list_orgs`, `list_apps`, `create_app`, `plan_deploy`, `list_deploys`, `get_logs`, `set_env_var`, entre otras) y llama `list_orgs`, una herramienta de solo lectura. |
| `Params.Values['ApiBearerToken']` | La clave de Floo, leída de la variable de entorno `FLOO_KEY`, viaja en el header `Authorization` como Bearer. Nunca va en el código. |
| `--tools` | Solo lista las herramientas, sin llamar ninguna. |

Floo (https://getfloo.com/docs/guides/mcp) es la plataforma donde los agentes crean y operan aplicaciones web en producción: hosting, Postgres, autenticación, trabajos programados y almacenamiento, todo administrado por MCP.

## Uso

```bash
set FLOO_KEY=<tu clave API de Floo>
MCPRemoteClient.exe           # lista herramientas y llama list_orgs
MCPRemoteClient.exe --tools   # solo lista herramientas
```

Sin LLM ni otra API key: el cliente MCP se usa directo, como en el ejemplo de Parallel Search del README. Para que un chat use las mismas herramientas, el mismo servidor entra por `TAiFunctions.MCPClients` con `TransportType = tpHttp`, `Params.Values['URL']` y `Params.Values['ApiBearerToken']`, como hace el demo 100 con su servidor local.

## Notas

- Floo es un servicio de terceros, sin relación con MakerAI; sus precios, límites y disponibilidad los define Floo.
- Las herramientas de escritura de Floo (`create_app`, `set_env_var`, deploys) cambian la cuenta del dueño de la clave: el demo solo llama una de lectura a propósito.
