program MCPLadera;

// =============================================================================
// DEMO 100 - Delphi functions over MCP
// =============================================================================
// The warehouse functions of Café La Ladera are published with MCP (Model
// Context Protocol): any MCP client uses them without knowing they are Delphi.
// The same .exe plays both roles:
//
//   MCPLadera.exe --server     MCP server over stdio. This is what you configure
//                              in Claude Desktop or Claude Code (see CLAUDE.md).
//   MCPLadera.exe --protocol stdio   The same: this is how InstallMCPFromPPM starts
//                              it when the .exe comes from a PPM package.
//   MCPLadera.exe              Chat that launches the server as a child process,
//                              discovers its tools and uses them. It shows
//                              every tools/call that travels over stdio.
//   MCPLadera.exe --traffic    The same, but it shows every JSON-RPC message
//                              (server/discover, tools/list, tools/call), without _meta.
//   MCPLadera.exe --http       The same chat over the HTTP transport: it starts a
//                              TAiMCPHttpServer at http://127.0.0.1:8390/mcp and
//                              connects with tpHttp. Combine it with --traffic.
//   MCPLadera.exe --server-http [--port N]   Only the HTTP server (Enter to quit).
//
//   - TAiMCPStdioServer: publishes a TAiFunctions (inventory, wholesale_price).
//   - MCPClients       : in the chat's TAiFunctions; the server's tools reach
//                        the model together with the local ones.
//
// The stdio rule: in server mode stdout is the JSON-RPC channel. No Writeln
// there; messages go to ErrOutput.
//
// Requires OPENAI_API_KEY (only the chat; the server does not call any model).
// Fictional company, products, stock and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.StrUtils,
  uMakerAi.Core,
  uMakerAi.Chat.Messages,
  uMakerAi.Tools.Functions,
  uMakerAi.MCPServer.Core,
  UMakerAi.MCPServer.Stdio,
  UMakerAi.MCPServer.Http,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations;   // registers every driver

type
  TCoffee = record
    Name: string;
    Kilos: Integer;        // in the warehouse
    PricePerKilo: Integer; // COP, base wholesale price
  end;

const
  COFFEES: array [0 .. 3] of TCoffee = (
    (Name: 'Huila Reserve'; Kilos: 18; PricePerKilo: 98000),
    (Name: 'Nariño Altura'; Kilos: 6; PricePerKilo: 108000),
    (Name: 'Sierra Nevada Organic'; Kilos: 30; PricePerKilo: 92000),
    (Name: 'Smooth Decaf'; Kilos: 0; PricePerKilo: 88000));

  QUESTIONS: array [0 .. 2] of string = (
    'How many kilos of Nariño Altura do we have left in the warehouse?',
    'A hotel wants 12 kilos of Huila Reserve. Do we have them, and how much do we charge?',
    'They are also asking about 5 kilos of Smooth Decaf.');

type
  // Framework events are 'of object': the handlers live in a class
  TWarehouse = class
  public
    procedure Inventory(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    procedure WholesalePrice(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
  end;

  // Client: shows the tools/call requests that travel over stdio
  TTraffic = class
  private
    FPending: TStringList;   // ids of tools/call without a response
    FFull: Boolean;          // --traffic: every JSON-RPC message
    procedure Show(const AArrow, AJson: string);
    procedure McpLogLine(const Msg: string);
  public
    property Full: Boolean read FFull write FFull;
    constructor Create;
    destructor Destroy; override;
    procedure McpLog(Sender: TObject; const Msg: string);
  end;

var
  FmtCOP: TFormatSettings;

function Pesos(AValue: Double): string;
begin
  Result := FormatFloat('#,##0', AValue, FmtCOP) + ' COP';
end;

// Lowercase and without accents: the model may write "Narino" or "nariño"
function NormalizeName(const S: string): string;
const
  WITH_ACCENT = 'áéíóúüñ';
  WITHOUT = 'aeiouun';
var
  I, P: Integer;
begin
  Result := LowerCase(Trim(S));
  for I := 1 to Length(Result) do
  begin
    P := Pos(Result[I], WITH_ACCENT);
    if P > 0 then
      Result[I] := WITHOUT[P];
  end;
end;

function FindCoffee(const AName: string; out ACoffee: TCoffee): Boolean;
var
  C: TCoffee;
  Wanted: string;
begin
  Wanted := NormalizeName(AName);
  // Contains, not StartsWith: in English the model may say just "Decaf" for "Smooth Decaf"
  for C in COFFEES do
    if (Wanted <> '') and (NormalizeName(C.Name).Contains(Wanted) or
      Wanted.StartsWith(NormalizeName(C.Name).Split([' '])[0])) then
    begin
      ACoffee := C;
      Exit(True);
    end;
  Result := False;
end;

function CoffeeNames: string;
var
  C: TCoffee;
begin
  Result := '';
  for C in COFFEES do
    Result := Result + IfThen(Result = '', '', ', ') + C.Name;
end;

{ TWarehouse }

procedure TWarehouse.Inventory(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
var
  C: TCoffee;
begin
  Handled := True;
  if not FindCoffee(ToolCall.Params.Values['coffee'], C) then
    ToolCall.Response := 'There is no such coffee. Coffees on the menu: ' + CoffeeNames + '.'
  else if C.Kilos = 0 then
    ToolCall.Response := C.Name + ': out of stock. Next roast: Tuesday.'
  else
    ToolCall.Response := Format('%s: %d kg in the warehouse.', [C.Name, C.Kilos]);
end;

procedure TWarehouse.WholesalePrice(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
var
  C: TCoffee;
  Kilos, Discount: Integer;
  Gross, Total: Double;
begin
  Handled := True;
  if not FindCoffee(ToolCall.Params.Values['coffee'], C) then
  begin
    ToolCall.Response := 'There is no such coffee. Coffees on the menu: ' + CoffeeNames + '.';
    Exit;
  end;
  Kilos := StrToIntDef(ToolCall.Params.Values['kilos'], 0);
  if Kilos <= 0 then
  begin
    ToolCall.Response := 'Kilos must be a whole number greater than zero.';
    Exit;
  end;
  // Wholesale discount: 10 % from 10 kg, 15 % from 25 kg
  if Kilos >= 25 then
    Discount := 15
  else if Kilos >= 10 then
    Discount := 10
  else
    Discount := 0;
  Gross := Kilos * C.PricePerKilo;
  Total := Gross * (100 - Discount) / 100;
  ToolCall.Response := Format('%d kg of %s at %s per kilo = %s; discount %d %%; total %s.',
    [Kilos, C.Name, Pesos(C.PricePerKilo), Pesos(Gross), Discount, Pesos(Total)]);
end;

{ TTraffic }

constructor TTraffic.Create;
begin
  inherited;
  FPending := TStringList.Create;
end;

destructor TTraffic.Destroy;
begin
  FPending.Free;
  inherited;
end;

// One JSON-RPC message on one line, trimmed for the console
procedure TTraffic.Show(const AArrow, AJson: string);
const
  MAX = 160;
var
  J: TJSONValue;
  T: string;
begin
  J := TJSONObject.ParseJSONValue(AJson);
  if J = nil then
    Exit;
  try
    // _meta (protocol version and client identity, in every message) is dropped
    // so the line shows the method and its content
    if (J is TJSONObject) and (TJSONObject(J).Values['params'] is TJSONObject) and
      (TJSONObject(TJSONObject(J).Values['params']).Values['_meta'] <> nil) then
      TJSONObject(TJSONObject(J).Values['params']).RemovePair('_meta').Free;
    if (J is TJSONObject) and (TJSONObject(J).Values['result'] is TJSONObject) and
      (TJSONObject(TJSONObject(J).Values['result']).Values['_meta'] <> nil) then
      TJSONObject(TJSONObject(J).Values['result']).RemovePair('_meta').Free;
    T := J.ToString;   // compact; ToString does not escape accents
  finally
    J.Free;
  end;
  if Length(T) > MAX then
    T := Copy(T, 1, MAX - 3) + '...';
  Writeln('   ', AArrow, ' ', T);
end;

procedure TTraffic.McpLog(Sender: TObject; const Msg: string);
begin
  // Over HTTP, parallel calls arrive on different threads: one line at a time
  TMonitor.Enter(Self);
  try
    McpLogLine(Msg);
  finally
    TMonitor.Exit(Self);
  end;
end;

procedure TTraffic.McpLogLine(const Msg: string);
const
  REQUEST = 'CLIENT -> SERVER: ';
  RESPONSE = 'SERVER -> CLIENT: ';
var
  J: TJSONValue;
  Params, Res: TJSONObject;
  Content: TJSONArray;
  Id, ResultText: string;
  A, B: Integer;
begin
  if FFull then
  begin
    // Stdio: 'CLIENT -> SERVER: {...}'. HTTP: 'CLIENT -> SERVER (HTTP POST to url): {...}', and the
    // response may arrive as an SSE event ('data: {...}'): take from the first { to the last }
    if Msg.StartsWith('CLIENT -> SERVER') or Msg.StartsWith('SERVER -> CLIENT') then
    begin
      A := Msg.IndexOf('{');
      B := Msg.LastIndexOf('}');
      if (A >= 0) and (B > A) then
        Show(IfThen(Msg.StartsWith('CLIENT'), '[client ->]', '[<- server]'), Msg.Substring(A, B - A + 1));
    end;
    Exit;
  end;
  if Msg.StartsWith(REQUEST) then
  begin
    J := TJSONObject.ParseJSONValue(Msg.Substring(Length(REQUEST)));
    try
      if (J is TJSONObject) and (TJSONObject(J).GetValue<string>('method', '') = 'tools/call') then
      begin
        Params := TJSONObject(J).GetValue<TJSONObject>('params');
        FPending.Add(TJSONObject(J).GetValue<string>('id', ''));
        Writeln('   [MCP] tools/call ', Params.GetValue<string>('name', ''), ' ',
          Params.GetValue<TJSONObject>('arguments').ToString);   // ToString does not escape accents
      end;
    finally
      J.Free;
    end;
  end
  else if Msg.StartsWith(RESPONSE) then
  begin
    J := TJSONObject.ParseJSONValue(Msg.Substring(Length(RESPONSE)));
    try
      if J is TJSONObject then
      begin
        Id := TJSONObject(J).GetValue<string>('id', '');
        if (Id <> '') and (FPending.IndexOf(Id) >= 0) then
        begin
          FPending.Delete(FPending.IndexOf(Id));
          ResultText := '';
          if TJSONObject(J).TryGetValue<TJSONObject>('result', Res) and
            Res.TryGetValue<TJSONArray>('content', Content) and (Content.Count > 0) then
            ResultText := TJSONObject(Content.Items[0]).GetValue<string>('text', '');
          Writeln('   [MCP] result: ', ResultText);
        end;
      end;
    finally
      J.Free;
    end;
  end;
end;

// ---------------------------------------------------------------------------
// The warehouse functions: the same ones you would use inside a chat
// ---------------------------------------------------------------------------
function CreateFunctions(AWarehouse: TWarehouse): TAiFunctions;
var
  F: TFunctionActionItem;
  P: TFunctionParamsItem;
begin
  Result := TAiFunctions.Create(nil);

  F := Result.Functions.Add;
  F.FunctionName := 'inventory';
  F.Description.Text := 'Kilos of a coffee available in the Café La Ladera warehouse.';
  F.OnAction := AWarehouse.Inventory;
  P := F.Parameters.Add;
  P.Name := 'coffee';
  P.ParamType := ptString;
  P.Description.Text := 'Coffee name: ' + CoffeeNames + '.';
  P.Required := True;

  F := Result.Functions.Add;
  F.FunctionName := 'wholesale_price';
  F.Description.Text := 'Price of a wholesale sale, with the volume discount.';
  F.OnAction := AWarehouse.WholesalePrice;
  P := F.Parameters.Add;
  P.Name := 'coffee';
  P.ParamType := ptString;
  P.Description.Text := 'Coffee name.';
  P.Required := True;
  P := F.Parameters.Add;
  P.Name := 'kilos';
  P.ParamType := ptInteger;
  P.Description.Text := 'Kilos to be sold.';
  P.Required := True;
end;

// ---------------------------------------------------------------------------
// Server mode: started by the MCP client (Claude Desktop, Claude Code, the chat)
// ---------------------------------------------------------------------------
procedure RunServer;
var
  Warehouse: TWarehouse;
  Functions: TAiFunctions;
  Server: TAiMCPStdioServer;
begin
  Warehouse := TWarehouse.Create;
  Functions := CreateFunctions(Warehouse);
  Server := TAiMCPStdioServer.Create(nil);
  try
    Server.ServerName := 'ladera';
    Server.AiFunctions := Functions;
    Server.Start;
    WriteLn(ErrOutput, 'Café La Ladera MCP server ready (stdio).');
    // Ends when the client closes stdin
    Server.WaitForInputClosed;
    Server.Stop;
  finally
    Server.Free;
    Functions.Free;
    Warehouse.Free;
  end;
end;

// ---------------------------------------------------------------------------
// HTTP server: the same functions, another transport (endpoint /mcp)
// ---------------------------------------------------------------------------
function CreateHttpServer(AFunctions: TAiFunctions; APort: Integer): TAiMCPHttpServer;
begin
  Result := TAiMCPHttpServer.Create(nil);
  Result.ServerName := 'ladera';
  Result.Port := APort;              // Endpoint: '/mcp' by default
  Result.BindAddress := '127.0.0.1'; // this machine only; on a network, the server's IP
  Result.AiFunctions := AFunctions;
  Result.Start;
end;

procedure RunHttpServer(APort: Integer);
var
  Warehouse: TWarehouse;
  Functions: TAiFunctions;
  Server: TAiMCPHttpServer;
begin
  Warehouse := TWarehouse.Create;
  Functions := CreateFunctions(Warehouse);
  Server := CreateHttpServer(Functions, APort);
  try
    Writeln(Format('Café La Ladera MCP server ready: http://127.0.0.1:%d%s (Enter to quit)',
      [APort, Server.Endpoint]));
    Readln;
    Server.Stop;
  finally
    Server.Free;
    Functions.Free;
    Warehouse.Free;
  end;
end;

// ---------------------------------------------------------------------------
// Client mode: a chat that uses the server as a tool
// ---------------------------------------------------------------------------
procedure RunClient(AHttp, ATraffic: Boolean; APort: Integer);
var
  Warehouse: TWarehouse;
  ServerFuncs: TAiFunctions;
  HttpServer: TAiMCPHttpServer;
  Traffic: TTraffic;
  Functions: TAiFunctions;
  Server: TMCPClientItem;
  Chat: TAiChatConnection;
  List: TJSONObject;
  Tools: TJSONArray;
  T: TJSONValue;
  Question, R: string;
begin
  if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
  begin
    Writeln('The OPENAI_API_KEY variable is missing.');
    ExitCode := 1;
    Exit;
  end;

  Traffic := TTraffic.Create;
  Traffic.Full := ATraffic;
  Warehouse := nil;
  ServerFuncs := nil;
  HttpServer := nil;
  Functions := TAiFunctions.Create(nil);
  Chat := TAiChatConnection.Create(nil);
  try
    if AHttp then
    begin
      // The HTTP server runs right here; in real life it would be on another machine
      Warehouse := TWarehouse.Create;
      ServerFuncs := CreateFunctions(Warehouse);
      HttpServer := CreateHttpServer(ServerFuncs, APort);
    end;

    Functions.OnLog := Traffic.McpLog;
    Server := Functions.MCPClients.Add;
    Server.Name := 'ladera';
    if AHttp then
    begin
      // HTTP client: just the server address
      Server.TransportType := tpHttp;
      Server.Params.Values['URL'] := Format('http://127.0.0.1:%d/mcp', [APort]);
    end
    else
    begin
      // The MCP server: this same .exe with --server, as a child process
      Server.TransportType := tpStdIo;
      Server.Params.Values['Command'] := ParamStr(0);
      Server.Params.Values['Arguments'] := '--server';
    end;
    Server.Enabled := True;
    // TAiFunctions hooks its OnLog to the client on the first tools/call; here from the start,
    // to also see initialize and tools/list
    Server.MCPClient.OnLog := Traffic.McpLog;
    if not (Server.MCPClient.Initialize and Server.MCPClient.Available) then
    begin
      Writeln('Could not start the MCP server.');
      ExitCode := 2;
      Exit;
    end;

    Writeln('MCP server "ladera" (', IfThen(AHttp, Server.Params.Values['URL'], 'stdio'), '). Tools it publishes:');
    List := Server.MCPClient.ListTools;
    try
      if Assigned(List) and List.TryGetValue<TJSONArray>('tools', Tools) then
        for T in Tools do
          Writeln('  - ', T.GetValue<string>('name'), ': ', T.GetValue<string>('description'));
    finally
      List.Free;
    end;
    Writeln;

    Chat.DriverName := 'OpenAi';
    Chat.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
    Chat.Params.Values['Asynchronous'] := 'False';
    Chat.Tool_Active := True;
    Chat.SystemPrompt.Text :=
      'You are Lucía, the sales assistant at Café La Ladera. For stock and wholesale prices ' +
      'always use the warehouse tools; never make up figures. Answer in English, briefly (3 lines ' +
      'at most) and in plain text without Markdown: the answer is shown in a console.';
    // The server's tools reach the model together with the local ones
    Chat.AiFunctions := Functions;

    for Question in QUESTIONS do
    begin
      Writeln('You: ', Question);
      R := Chat.AddMessageAndRun(Question, 'user', []);
      if R = '' then
        R := '(no answer) ' + Chat.LastError;
      Writeln('Lucía: ', R.Trim.Replace(sLineBreak, sLineBreak + '       '));
      Writeln;
    end;
  finally
    Chat.AiFunctions := nil;
    Chat.Free;
    Functions.Free;   // closes the child's stdin: the server ends by itself
    if Assigned(HttpServer) then
      HttpServer.Stop;
    HttpServer.Free;
    ServerFuncs.Free;
    Warehouse.Free;
    Traffic.Free;
  end;
end;

function HasFlag(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AName) then
      Exit(True);
end;

function ArgValue(const AName, ADefault: string): string;
var
  I: Integer;
begin
  Result := ADefault;
  for I := 1 to ParamCount - 1 do
    if SameText(ParamStr(I), AName) then
      Exit(ParamStr(I + 1));
end;

var
  OutBuf: array [0 .. 0] of Byte;
  Port: Integer;

begin
  // Prices in COP with the English thousands separator: 1,058,400 COP
  FmtCOP := TFormatSettings.Invariant;
  FmtCOP.ThousandSeparator := ',';
  try
    Port := StrToIntDef(ArgValue('--port', '8390'), 8390);
    // --protocol stdio: the argument TAiFunctions.InstallMCPFromPPM uses to start an MCP
    // installed from a PPM registry (see CLAUDE.md)
    if HasFlag('--server') or SameText(ArgValue('--protocol', ''), 'stdio') then
    begin
      {$IFDEF MSWINDOWS}
      SetTextCodePage(ErrOutput, CP_UTF8);   // stdout belongs to the server
      {$ENDIF}
      RunServer;
    end
    else
    begin
      {$IFDEF MSWINDOWS}
      SetConsoleOutputCP(CP_UTF8);
      SetTextCodePage(Output, CP_UTF8);
      {$ENDIF}
      // Output to a pipe (recordings, logs): the RTL gathers it in 128-byte blocks.
      // With a 1-byte buffer every character goes out as it is written.
      SetTextBuf(Output, OutBuf, 1);
      if HasFlag('--server-http') then
        RunHttpServer(Port)
      else
        RunClient(HasFlag('--http'), HasFlag('--traffic'), Port);
    end;
  except
    on E: Exception do
    begin
      WriteLn(ErrOutput, E.ClassName, ': ', E.Message);
      ExitCode := 2;
    end;
  end;
end.
