program PPMLadera;

// =============================================================================
// BOOK "AI with Delphi" - chapter 32: PPM, the ecosystem's registry, in a console
// =============================================================================
// What you can bring in from the registry (https://registry.cimamaker.com) without leaving Delphi:
//   --prompts   TAiPrompts: a local template, SearchPPM and LoadFromPPM (a prompt with variables)
//   --skill     TAiSkills.LoadFromPPM: a SKILL.md from the registry, in the catalog and on demand
//   --mcp       TAiFunctions.InstallMCPFromPPM: the developer installs an MCP server (the weather)
//               and Lucía uses it like any other tool
//   --automcp   AutoMCP: Lucía searches, installs and uses the tool herself, only within
//               AutoMCPConfig.Allowed; OnAutoMCPRequest sees every installation
//   (no arguments: everything). --mcp and --automcp need OPENAI_API_KEY. Everything is fictitious.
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
  uMakerAi.Core,
  uMakerAi.Chat,
  uMakerAi.Chat.Messages,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations,
  uMakerAi.Prompts,
  uMakerAi.Tools.Functions,
  uMakerAi.Tools.Skills,
  uMakerAi.Guardrails;

const
  LUCIA = 'You are Lucía, the virtual barista at Café La Ladera (Pitalito, Huila, Colombia). Answer in English, briefly, in plain text.';

var
  OutBuf: array [0 .. 0] of Byte;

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

function Summary(const AText: string; AMax: Integer = 120): string;
begin
  Result := AText.Replace(#13, ' ').Replace(#10, ' ').Replace('  ', ' ').Trim;
  if Length(Result) > AMax then
    Result := Copy(Result, 1, AMax) + '…';
end;

{ ---------------------------------------------------------------------------- A: prompts }

procedure Prompts;
var
  P: TAiPrompts;
  J: TJSONObject;
  List: TJSONArray;
  I: Integer;
  Item: TAiPromptItem;
  Clock: TStopwatch;
begin
  Heading('A. Prompts: a local template and one from the registry');
  P := TAiPrompts.Create(nil);
  try
    // 1. Local: the same piece from chapter 5, with <#name> variables
    P.AddString('quote', 'Quote for <#Customer>: <#Quantity> bags of <#Coffee>. Reply with the total and the delivery date.');
    Writeln('  local:    ' + P.GetTemplate('quote', ['Customer=Hotel Sierra', 'Quantity=12', 'Coffee=Huila Reserve']));
    // 2. Search the registry (prompt type)
    Writeln('  registry: ' + P.PPMRegistryUrl);
    Clock := TStopwatch.StartNew;
    J := P.SearchPPM('code', 'prompt');
    try
      if Assigned(J) and J.TryGetValue<TJSONArray>('packages', List) then
      begin
        Writeln(Format('  SearchPPM(''code'', ''prompt''): %d packages in %d ms', [List.Count, Clock.ElapsedMilliseconds]));
        for I := 0 to List.Count - 1 do
          Writeln(Format('    %-16s v%-6s %s', [List.Items[I].GetValue<string>('name', ''), List.Items[I].GetValue<string>('version', ''),
            Summary(List.Items[I].GetValue<string>('description', ''), 70)]));
      end
      else
        Writeln('  no response from the registry');
    finally
      J.Free;
    end;
    // 3. Fetch one: downloads the text, turns {{var}} into <#var> and it becomes one more item
    Clock := TStopwatch.StartNew;
    Item := P.LoadFromPPM('commit-message');
    if not Assigned(Item) then
    begin
      Writeln('  LoadFromPPM: commit-message not found');
      Exit;
    end;
    Writeln(Format('  LoadFromPPM(''commit-message''): %s · %d lines · %d ms', [Item.Descripcion, Item.Strings.Count, Clock.ElapsedMilliseconds]));
    Writeln('  with variables: ' + Summary(P.GetTemplate('commit-message', ['commit_type=feat', 'scope=orders',
      'change_summary=the voice tells the customer when the shift manager approves']), 300));
  finally
    P.Free;
  end;
end;

{ ---------------------------------------------------------------------------- B: skill }

procedure Skill;
var
  Fn: TAiFunctions;
  Sk: TAiSkills;
  It: TAiSkillItem;
  R: string;
  Clock: TStopwatch;
begin
  Heading('B. A SKILL.md from the registry, on demand (TAiSkills.LoadFromPPM)');
  Fn := TAiFunctions.Create(nil);
  Sk := TAiSkills.Create(nil);
  try
    Sk.Functions := Fn;              // registers use_skill / read_skill_file, as in chapter 17
    Clock := TStopwatch.StartNew;
    It := Sk.LoadFromPPM('skill-contabilidad');
    Writeln(Format('  loaded "%s" from the registry in %d ms', [It.Name, Clock.ElapsedMilliseconds]));
    Writeln('  catalog the model sees:');
    Writeln('    ' + Summary(Sk.Catalog, 200));
    R := Sk.ExecuteUseSkill(It.Name);   // what use_skill would hand to the model
    Writeln(Format('  use_skill(%s): %d characters; starts: %s', [It.Name, Length(R), Summary(R, 160)]));
    Writeln('  (a third-party skill is flagged as such to the model: "Third-party skill from the PPM registry")');
  finally
    Sk.Free;
    Fn.Free;
  end;
end;

{ ---------------------------------------------------------------------------- C and D: MCP }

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
  // The guard from chapter 22 sees ALL calls, including AutoMCP's and those of the installed MCP
  Writeln('  [tool] ' + AToolName + ' ' + Summary(AArguments, 150));
  AAllow := True;
end;

procedure TListener.Install(Sender: TObject; const APkgName: string; var AAllow: Boolean);
begin
  // Fires for every ppm_search candidate and before every ppm_install. NOTE: if the event is
  // assigned, ITS decision is final and Allowed/Blocked are not consulted: the list is applied by hand here.
  AAllow := (Sender as TAiFunctions).AutoMCPConfig.Allowed.IndexOf(APkgName) >= 0;
  Writeln('  [OnAutoMCPRequest] "' + APkgName + '": ' + IfThen(AAllow, 'allowed (it is in Allowed)', 'rejected (not in Allowed)'));
end;

function NewConnection(Fn: TAiFunctions; const ASystem: string): TAiChatConnection;
begin
  Result := TAiChatConnection.Create(nil);
  Result.DriverName := 'OpenAi';
  Result.Model := 'gpt-6-sol';
  Result.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
  Result.Params.Values['Asynchronous'] := 'False';
  Result.AiFunctions := Fn;
  Result.Tool_Active := True;
  Result.SystemPrompt.Text := ASystem;
end;

procedure MCP;
var
  Fn: TAiFunctions;
  G: TAiGuardrails;
  Lsn: TListener;
  Conn: TAiChatConnection;
  Item: TMCPClientItem;
  R: string;
  Clock: TStopwatch;
begin
  Heading('C. An MCP from the registry, installed by the developer (InstallMCPFromPPM)');
  Fn := TAiFunctions.Create(nil);
  G := TAiGuardrails.Create(nil);
  Lsn := TListener.Create;
  Conn := nil;
  try
    G.OnCheckToolCall := Lsn.Review;
    Fn.Guardrails := G;
    Fn.OnLog := Lsn.Log;
    // Downloads the .paipkg, extracts the binary into ~\.ppm\mcp\<name> and adds it as a stdio MCP client of this TAiFunctions
    Clock := TStopwatch.StartNew;
    Item := Fn.InstallMCPFromPPM('mcp-openmeteo');
    if not Assigned(Item) then
    begin
      Writeln('  could not install mcp-openmeteo');
      Exit;
    end;
    Writeln(Format('  installed "%s" in %.1f s; its tools reach the model with the server prefix',
      [Item.Name, Clock.ElapsedMilliseconds / 1000]));
    Conn := NewConnection(Fn, LUCIA + ' You have a weather tool: use it instead of guessing.');
    Clock := TStopwatch.StartNew;
    R := Conn.AddMessageAndRun('What is the weather like right now in Pitalito, Huila?', 'user', []);
    Writeln(Format('  Lucía (%.1f s): %s', [Clock.ElapsedMilliseconds / 1000, Summary(R, 300)]));
  finally
    Conn.Free;
    Fn.Free;
    G.Free;
    Lsn.Free;
  end;
end;

procedure AutoMCP;
var
  Fn: TAiFunctions;
  G: TAiGuardrails;
  Lsn: TListener;
  Conn: TAiChatConnection;
  R: string;
  Clock: TStopwatch;
begin
  Heading('D. AutoMCP: the model searches, installs and uses; only what Allowed says');
  Fn := TAiFunctions.Create(nil);
  G := TAiGuardrails.Create(nil);
  Lsn := TListener.Create;
  Conn := nil;
  try
    G.OnCheckToolCall := Lsn.Review;
    Fn.Guardrails := G;
    Fn.OnLog := Lsn.Log;
    Fn.OnAutoMCPRequest := Lsn.Install;
    Fn.AutoMCPConfig.Allowed.Add('mcp-openmeteo');   // allow list: nothing else gets installed
    Fn.AutoMCPConfig.Active := True;                 // exposes ppm_search, ppm_install and call_mcp_tool
    Conn := NewConnection(Fn, LUCIA + sLineBreak + Fn.GetAutoMCPSystemPrompt);
    Writeln('  question: Is it going to rain tomorrow in Pitalito, Huila? We need to know whether to ship the orders.');
    Clock := TStopwatch.StartNew;
    R := Conn.AddMessageAndRun('Is it going to rain tomorrow in Pitalito, Huila? We need to know whether to ship the orders.', 'user', []);
    Writeln(Format('  Lucía (%.1f s): %s', [Clock.ElapsedMilliseconds / 1000, Summary(R, 400)]));
    Writeln(Format('  turn tokens (all rounds): %d total, %d output', [Conn.Total_tokens, Conn.Completion_tokens]));
  finally
    Conn.Free;
    Fn.Free;
    G.Free;
    Lsn.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }

var
  RunAll: Boolean;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  SetTextBuf(Output, OutBuf, 1);
  try
    RunAll := not (HasArg('--prompts') or HasArg('--skill') or HasArg('--mcp') or HasArg('--automcp'));
    if RunAll or HasArg('--prompts') then
      Prompts;
    if RunAll or HasArg('--skill') then
      Skill;
    if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
    begin
      Writeln('(no OPENAI_API_KEY: C and D are skipped)');
      Exit;
    end;
    if RunAll or HasArg('--mcp') then
      MCP;
    if RunAll or HasArg('--automcp') then
      AutoMCP;
  except
    on E: Exception do
      Writeln(E.ClassName + ': ' + E.Message);
  end;
end.
