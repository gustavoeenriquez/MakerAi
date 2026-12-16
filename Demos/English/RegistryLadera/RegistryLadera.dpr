program RegistryLadera;

// =============================================================================
// BOOK "AI with Delphi" - chapter 33: the corporate registry, from Delphi
// =============================================================================
// A private PPM registry (PPMServer + PostgreSQL) running on the company network; here, on
// this same machine on port 8766 (see local-registry\README.md). What changes in the code
// is ONE property: PPMRegistryUrl (or the ARegistryUrl parameter of LoadFromPPM).
//   --health     GET /v1/health of the corporate registry (and of the public one, to compare)
//   --prompt     TAiPrompts against the corporate registry: SearchPPM, LoadFromPPM('lucia-barista') and a
//                real gpt-6-sol answer with that system prompt
//   --skill      TAiSkills.LoadFromPPM('skill-wholesale-quote', corporate url)
//   --automcp    AutoMCP against the corporate registry (AutoMCPConfig.RegistryUrl): Lucía searches,
//                installs and uses mcp-ladera-warehouse (the MCP server from demo 100, published as a
//                package), only within AutoMCPConfig.Allowed. Needs OPENAI_API_KEY
//   (no arguments: everything). REGISTRY_LADERA = corporate URL (default http://127.0.0.1:8766).
// Company, products and prices are fictitious.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.StrUtils,
  System.JSON,
  System.Diagnostics,
  System.Net.HttpClient,
  uMakerAi.Core,
  uMakerAi.Chat,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations,
  uMakerAi.Prompts,
  uMakerAi.Tools.Functions,
  uMakerAi.Tools.Skills,
  uMakerAi.Guardrails;

var
  OutBuf: array [0 .. 0] of Byte;
  Corporate: string;

function HasArg(const AArg: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AArg) then
      Exit(True);
end;

procedure Heading(const AText: string);
begin
  Writeln;
  Writeln('== ' + AText + ' ' + StringOfChar('=', 76 - Length(AText)));
end;

function Summary(const AText: string; AMax: Integer = 160): string;
begin
  Result := AText.Replace(#13, ' ').Replace(#10, ' ').Replace('  ', ' ').Trim;
  if Length(Result) > AMax then
    Result := Copy(Result, 1, AMax) + '…';
end;

function Health(const AUrl: string): string;
var
  H: THTTPClient;
  R: IHTTPResponse;
  Clock: TStopwatch;
begin
  H := THTTPClient.Create;
  try
    H.ConnectionTimeout := 5000;
    H.ResponseTimeout := 5000;
    Clock := TStopwatch.StartNew;
    try
      R := H.Get(AUrl + '/v1/health');
      Result := Format('%s -> %d %s (%d ms)', [AUrl, R.StatusCode, Summary(R.ContentAsString, 80), Clock.ElapsedMilliseconds]);
    except
      on E: Exception do
        Result := Format('%s -> no response (%s)', [AUrl, E.Message]);
    end;
  finally
    H.Free;
  end;
end;

procedure HealthOfBoth;
begin
  Heading('A. Health: the corporate registry and the public one');
  Writeln('  corporate: ' + Health(Corporate));
  Writeln('  public:    ' + Health('https://registry.cimamaker.com'));
end;

procedure Prompt;
var
  P: TAiPrompts;
  J: TJSONObject;
  List: TJSONArray;
  Item: TAiPromptItem;
  Conn: TAiChatConnection;
  SystemText, R: string;
  I: Integer;
  Clock: TStopwatch;
begin
  Heading('B. Lucía''s prompt, published in the corporate registry');
  P := TAiPrompts.Create(nil);
  try
    P.PPMRegistryUrl := Corporate;          // the only line that changes compared to chapter 32
    Writeln('  PPMRegistryUrl = ' + P.PPMRegistryUrl);
    J := P.SearchPPM('lucia', 'prompt');
    try
      if Assigned(J) and J.TryGetValue<TJSONArray>('packages', List) then
        for I := 0 to List.Count - 1 do
          Writeln(Format('  SearchPPM: %s v%s · %s', [List.Items[I].GetValue<string>('name', ''),
            List.Items[I].GetValue<string>('version', ''), Summary(List.Items[I].GetValue<string>('description', ''), 90)]))
      else
        Writeln('  SearchPPM: no response');
    finally
      J.Free;
    end;
    Clock := TStopwatch.StartNew;
    Item := P.LoadFromPPM('lucia-barista');
    if not Assigned(Item) then
    begin
      Writeln('  LoadFromPPM: lucia-barista is not in ' + Corporate);
      Exit;
    end;
    Writeln(Format('  LoadFromPPM(''lucia-barista''): %d lines in %d ms · %s', [Item.Strings.Count, Clock.ElapsedMilliseconds, Item.Descripcion]));
    SystemText := P.GetTemplate('lucia-barista', ['customer=Marta', 'coffee=Huila Reserve']);
    Writeln('  with variables: ' + Summary(SystemText, 140));
    if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
      Exit;
    Conn := TAiChatConnection.Create(nil);
    try
      Conn.DriverName := 'OpenAi';
      Conn.Model := 'gpt-6-sol';
      Conn.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
      Conn.Params.Values['Asynchronous'] := 'False';
      Conn.SystemPrompt.Text := SystemText;  // the prompt that came from the registry, with its variables
      Clock := TStopwatch.StartNew;
      R := Conn.AddMessageAndRun('Hi, what do you recommend and how much is it with shipping to Cali?', 'user', []);
      Writeln(Format('  Lucía (%.1f s): %s', [Clock.ElapsedMilliseconds / 1000, Summary(R, 300)]));
    finally
      Conn.Free;
    end;
  finally
    P.Free;
  end;
end;

procedure Skill;
var
  Fn: TAiFunctions;
  Sk: TAiSkills;
  It: TAiSkillItem;
  Clock: TStopwatch;
begin
  Heading('C. A skill of the shop, from the corporate registry');
  Fn := TAiFunctions.Create(nil);
  Sk := TAiSkills.Create(nil);
  try
    Sk.Functions := Fn;
    Clock := TStopwatch.StartNew;
    try
      It := Sk.LoadFromPPM('skill-wholesale-quote', Corporate);   // the registry goes as a parameter
      Writeln(Format('  loaded "%s" in %d ms · catalog: %s', [It.Name, Clock.ElapsedMilliseconds, Summary(Sk.Catalog, 150)]));
    except
      on E: Exception do
        Writeln('  could not load it: ' + Summary(E.Message, 200));
    end;
  finally
    Sk.Free;
    Fn.Free;
  end;
end;

{ ---------------------------------------------------------------------------- D: AutoMCP }

type
  TListener = class
    procedure Log(Sender: TObject; const Msg: string);
    procedure Review(Sender: TObject; const AToolName, AArguments: string; var AAllow: Boolean; var AReason: string);
    procedure Install(Sender: TObject; const APkgName: string; var AAllow: Boolean);
  end;

procedure TListener.Log(Sender: TObject; const Msg: string);
begin
  if Msg.StartsWith('[AutoMCP]') then
    Writeln('  ' + Msg);
end;

procedure TListener.Review(Sender: TObject; const AToolName, AArguments: string; var AAllow: Boolean; var AReason: string);
begin
  Writeln('  [tool] ' + AToolName + ' ' + Summary(AArguments, 150));
  AAllow := True;
end;

procedure TListener.Install(Sender: TObject; const APkgName: string; var AAllow: Boolean);
begin
  // With the event assigned, ITS decision is final: Allowed is applied by hand here (as in chapter 32)
  AAllow := (Sender as TAiFunctions).AutoMCPConfig.Allowed.IndexOf(APkgName) >= 0;
  Writeln('  [OnAutoMCPRequest] "' + APkgName + '": ' + IfThen(AAllow, 'allowed (it is in Allowed)', 'rejected (not in Allowed)'));
end;

procedure CorporateAutoMCP;
const
  QUESTION = 'How many kilos of Huila Reserve do we have left in the warehouse?';
var
  Fn: TAiFunctions;
  G: TAiGuardrails;
  Lsn: TListener;
  Conn: TAiChatConnection;
  R: string;
  Clock: TStopwatch;
begin
  Heading('D. AutoMCP against the corporate registry: the company warehouse');
  if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
  begin
    Writeln('  (no OPENAI_API_KEY)');
    Exit;
  end;
  Fn := TAiFunctions.Create(nil);
  G := TAiGuardrails.Create(nil);
  Lsn := TListener.Create;
  Conn := nil;
  try
    G.OnCheckToolCall := Lsn.Review;
    Fn.Guardrails := G;
    Fn.OnLog := Lsn.Log;
    Fn.OnAutoMCPRequest := Lsn.Install;
    Fn.AutoMCPConfig.RegistryUrl := Corporate;          // the same AutoMCP as chapter 32, another registry
    Fn.AutoMCPConfig.Allowed.Add('mcp-ladera-warehouse');
    Fn.AutoMCPConfig.Active := True;                    // ppm_search, ppm_install and call_mcp_tool
    Writeln('  AutoMCPConfig.RegistryUrl = ' + Fn.AutoMCPConfig.RegistryUrl);
    Conn := TAiChatConnection.Create(nil);
    Conn.DriverName := 'OpenAi';
    Conn.Model := 'gpt-6-sol';
    Conn.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
    Conn.Params.Values['Asynchronous'] := 'False';
    Conn.AiFunctions := Fn;
    Conn.Tool_Active := True;
    Conn.SystemPrompt.Text := 'You are Lucía, the virtual barista at Café La Ladera (Pitalito, Huila, Colombia). ' +
      'Answer in English, briefly, in plain text.' + sLineBreak + Fn.GetAutoMCPSystemPrompt;
    Writeln('  question: ' + QUESTION);
    Clock := TStopwatch.StartNew;
    R := Conn.AddMessageAndRun(QUESTION, 'user', []);
    Writeln(Format('  Lucía (%.1f s): %s', [Clock.ElapsedMilliseconds / 1000, Summary(R, 400)]));
  finally
    Conn.Free;
    Fn.Free;
    G.Free;
    Lsn.Free;
  end;
end;

var
  RunAll: Boolean;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  SetTextBuf(Output, OutBuf, 1);
  Corporate := GetEnvironmentVariable('REGISTRY_LADERA');
  if Corporate = '' then
    Corporate := 'http://127.0.0.1:8766';
  try
    RunAll := not (HasArg('--health') or HasArg('--prompt') or HasArg('--skill') or HasArg('--automcp'));
    if RunAll or HasArg('--health') then
      HealthOfBoth;
    if RunAll or HasArg('--prompt') then
      Prompt;
    if RunAll or HasArg('--skill') then
      Skill;
    if RunAll or HasArg('--automcp') then
      CorporateAutoMCP;
  except
    on E: Exception do
      Writeln(E.ClassName + ': ' + E.Message);
  end;
end.
