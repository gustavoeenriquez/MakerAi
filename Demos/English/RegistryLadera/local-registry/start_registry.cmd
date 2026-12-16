@echo off
rem Cafe La Ladera's corporate PPM registry, on this machine (chapter 33, English copy).
rem Requires PostgreSQL with the ppm_ladera_en database (see README.md) and PPMServer.exe built
rem from https://github.com/gustavoeenriquez/ppm (server folder). Keys do NOT go here:
rem they are taken from the environment (PPM_DB_PASS and PPM_SECRET_KEY) before running this script.
set PPM_DB_HOST=127.0.0.1
set PPM_DB_PORT=5432
set PPM_DB_NAME=ppm_ladera_en
set PPM_DB_USER=postgres
set PPM_PORT=8766
rem This machine only (no firewall prompt); 0.0.0.0 to open it to the company network
set PPM_HOST=127.0.0.1
set PPM_STORAGE_PATH=%~dp0storage
set PPM_MAX_UPLOAD_MB=50
set PPM_VERSION=1.0.0-ladera
rem A2A agents ("agent" packages): only in private registries like this one; the public one does not accept them
set PPM_ALLOW_AGENTS=1
if "%PPM_DB_PASS%"=="" echo PPM_DB_PASS is missing from the environment && exit /b 1
if "%PPM_SECRET_KEY%"=="" echo PPM_SECRET_KEY is missing from the environment && exit /b 1
if not exist "%PPM_STORAGE_PATH%" mkdir "%PPM_STORAGE_PATH%"
"%~dp0PPMServer.exe"
