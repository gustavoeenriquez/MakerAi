# Café La Ladera's corporate registry, on your machine (chapter 33)

1. Local PostgreSQL. Create the database and apply the schema from the PPM repo (`sql/`).
   The English copy uses its own database, `ppm_ladera_en`, so it never collides with the
   Spanish one (`ppm_ladera`, same package names such as `lucia-barista`):

       psql -U postgres -c "CREATE DATABASE ppm_ladera_en"
       psql -U postgres -d ppm_ladera_en -f sql\schema.sql
       psql -U postgres -d ppm_ladera_en -f sql\migration_001_skill_type.sql
       psql -U postgres -d ppm_ladera_en -f sql\migration_002_skill_name.sql
       psql -U postgres -d ppm_ladera_en -f sql\migration_003_agent_type.sql

2. `PPMServer.exe` (Win64) built from `server/PPMServer.dproj` in the repo
   https://github.com/gustavoeenriquez/ppm, copied into this folder.

3. In the environment, `PPM_DB_PASS` (the PostgreSQL user's password) and `PPM_SECRET_KEY`
   (any long random string). Then `start_registry.cmd`: the registry runs at
   http://127.0.0.1:8766 (`GET /v1/health`). It only listens on this machine (`PPM_HOST=127.0.0.1`);
   to open it to the company network, `PPM_HOST=0.0.0.0`. With no nginx in front, the same
   `PPMServer` serves the `.paipkg` files (route `/files/`). Only one registry can use port 8766
   at a time: stop the Spanish one before starting this one.

4. Create the account and the publishing key (only once):

       curl -X POST http://127.0.0.1:8766/v1/authors/register -H "Content-Type: application/json" -d "{\"username\":\"ladera\",\"email\":\"ti@cafelaladera.co\",\"password\":\"...\",\"full_name\":\"Café La Ladera\"}"
       curl -X POST http://127.0.0.1:8766/v1/authors/login    -H "Content-Type: application/json" -d "{\"username\":\"ladera\",\"password\":\"...\"}"

   The login response carries `api_key` (it is shown only once).

5. Point the CLI at the corporate registry (`~\.ppm\config`: `[registry] url=http://127.0.0.1:8766`,
   `[auth] api_key=...`) and publish from each folder in `pkgs\`:

       cd pkgs\lucia-barista
       ppm publish

   `pkgs\mcp-ladera-warehouse` is the MCP server from demo 100 as a package: before publishing it,
   copy `MCPLadera.exe` there from the ENGLISH copy of demo 100 (`Demos\English\100-MCPLadera`; its tools are `inventory` and
   `wholesale_price`); the manifest declares it as the `entrypoint` and `InstallMCPFromPPM` starts it
   with `--protocol stdio`.

   `pkgs\cafe-la-ladera-catalog-agent` is an A2A agent (`agent` package, just its Agent Card): it is
   built with the agent running (the English copy of `Demos\English\093-A2AChatAgentTool` with
   `--agent-only`, serving "Café La Ladera Catalog Agent" on port 8293) and
   `ppm publish --desde-url http://127.0.0.1:8293` from that folder (`--desde-url` is the PPM CLI's
   own switch). `start_registry.cmd` sets `PPM_ALLOW_AGENTS=1`: agents are only accepted in a
   private registry like this one; the public one (registry.cimamaker.com) does not accept them.

6. From Delphi, `RegistryLadera.exe` (or `REGISTRY_LADERA=http://...` for another URL). With
   `--automcp`, Lucía looks for the warehouse in the corporate registry, installs
   `mcp-ladera-warehouse` and answers with its stock.

In production (chapter 33): Linux, `systemd`, nginx with TLS in front of the internal port, and the
environment file with 600 permissions. Café La Ladera: company, products and prices are fictitious.
