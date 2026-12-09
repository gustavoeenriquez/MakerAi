program MCPRemoteClient;

// =============================================================================
// DEMO 106 - Cliente MCP contra un servidor remoto real: Floo
// =============================================================================
// Los demos 031, 032, 075 y 100 levantan su propio servidor MCP. Este muestra
// el otro caso, el de produccion: conectarse por Streamable HTTP a un
// servidor remoto de un tercero, con autenticacion Bearer.
//
// El servidor es Floo (https://getfloo.com/docs/guides/mcp): la plataforma
// donde los agentes crean y operan aplicaciones web en produccion
// (hosting, Postgres, autenticacion, trabajos programados y almacenamiento),
// administrada por MCP. Publica unas 40 herramientas (list_orgs, list_apps,
// create_app, plan_deploy, list_deploys, get_logs, set_env_var, ...).
//
//   MCPRemoteClient.exe            Lista las herramientas de Floo y llama
//                                  list_orgs (solo lectura).
//   MCPRemoteClient.exe --tools    Solo lista las herramientas.
//
// La clave va en la variable de entorno FLOO_KEY y viaja como
// Params.Values['ApiBearerToken']: TMCPClientHttp la manda en el header
// Authorization (ver ValorDeAutorizacion en uMakerAi.MCPClient.Core: si el
// token no trae esquema, antepone 'Bearer '). Nunca va en el codigo.
//
// Sin LLM: el cliente MCP se usa directo, como en el ejemplo de Parallel
// Search del README. Para que un chat use estas mismas herramientas, el
// mismo servidor entra por TAiFunctions.MCPClients con TransportType tpHttp,
// como hace el demo 100 con su servidor local.
//
// Requiere FLOO_KEY (clave API de Floo del usuario).
// =============================================================================

{$APPTYPE CONSOLE}

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  uMakerAi.Core,
  uMakerAi.MCPClient.Core;

const
  FLOO_MCP_URL = 'https://api.getfloo.com/mcp';

function HasFlag(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AName) then
      Exit(True);
end;

// El resultado de un tools/call trae {"content":[{"type":"text","text":"..."}]}
function TextoDeRespuesta(ARes: TJSONObject): string;
var
  Arr: TJSONArray;
  V: TJSONValue;
  S: string;
begin
  Result := '';
  if not Assigned(ARes) then
    Exit('(sin respuesta)');
  if ARes.TryGetValue<TJSONArray>('content', Arr) then
    for V in Arr do
      if (V is TJSONObject) and TJSONObject(V).TryGetValue<string>('text', S) then
      begin
        if Result <> '' then
          Result := Result + sLineBreak;
        Result := Result + S;
      end;
  if Result = '' then
    Result := ARes.ToJSON;
end;

var
  Client: TMCPClientHttp;
  Lista: TJSONObject;
  Tools: TJSONArray;
  T: TJSONValue;
  Args, Res: TJSONObject;
  Media: TObjectList<TAiMediaFile>;
  Clave: string;

begin
  Clave := GetEnvironmentVariable('FLOO_KEY');
  if Clave = '' then
  begin
    Writeln('Falta la variable de entorno FLOO_KEY (tu clave API de Floo).');
    ExitCode := 1;
    Exit;
  end;

  Writeln('=== DEMO 106: cliente MCP remoto contra Floo ===');
  Writeln;

  Client := TMCPClientHttp.Create(nil);
  Media := TObjectList<TAiMediaFile>.Create(True);
  try
    Client.URL := FLOO_MCP_URL;
    Client.Params.Values['ApiBearerToken'] := Clave;
    Client.Params.Values['ApiHeaderName'] := 'Authorization';
    Client.Params.Values['Timeout'] := '30000';

    if not Client.Initialize then
    begin
      Writeln('No se pudo conectar con Floo (revisa FLOO_KEY y la conexion).');
      ExitCode := 2;
      Exit;
    end;

    Writeln('Servidor MCP "floo" (' + FLOO_MCP_URL + '). Herramientas que publica:');
    Lista := Client.ListTools;
    try
      if Assigned(Lista) and Lista.TryGetValue<TJSONArray>('tools', Tools) then
        for T in Tools do
          Writeln('  - ', T.GetValue<string>('name'), ': ', T.GetValue<string>('description'));
    finally
      Lista.Free;
    end;
    Writeln;

    if not HasFlag('--tools') then
    begin
      // Una llamada real de solo lectura: las organizaciones de la cuenta
      Args := TJSONObject.Create;
      Res := Client.CallTool('list_orgs', Args, Media); // CallTool toma posesion de Args
      try
        Writeln('list_orgs: ' + TextoDeRespuesta(Res));
      finally
        Res.Free;
      end;
    end;
  finally
    Media.Free;
    Client.Free;
  end;
end.
