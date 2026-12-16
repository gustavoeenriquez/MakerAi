program A2AChatAgentTool;

// =============================================================================
// DEMO 093 - A chat that asks an A2A agent as a tool
// =============================================================================
// An LLM does not have to know everything: it can ask another agent.
//
//   1. AGENT   : a TAIAgentManager graph with the Cafe La Ladera catalog
//                (prices, tasting notes, stock), published as an A2A 1.0
//                agent with TAiA2AServer. It is deterministic: no LLM.
//   2. CHAT    : a TAiChatConnection whose TAiFunctions includes a
//                TAiA2AAgentTool. The model sees the 'coffee_catalog' tool
//                (with the description the agent publishes in its Agent Card)
//                and decides when to call it.
//
// It is the sibling of TAiA2ARemoteAgentTool (demos 072/074): that one federates
// a graph NODE; this one, a CONVERSATION.
//
// Usage:
//   A2AChatAgentTool.exe                               OpenAI (@OPENAI_API_KEY)
//   A2AChatAgentTool.exe --driver Claude               any registered driver
//   A2AChatAgentTool.exe --driver Ollama --model gemma4
//   A2AChatAgentTool.exe --no-llm                      calls the tool directly
//   A2AChatAgentTool.exe "free question"               instead of the sample ones
//   --port 8293                                        port of the A2A agent
//
// Discovering the agent in a PPM registry (since 2026-11-05):
//   A2AChatAgentTool.exe --agent-only [--seconds N]    only the agent (Enter or N s to
//                       quit): this is what you publish with
//                       ppm publish --desde-url http://127.0.0.1:8293
//   A2AChatAgentTool.exe --ppm [url]                   the chat does NOT know the agent URL:
//                       AutoMCP looks it up in the registry (url, or REGISTRY_LADERA, or
//                       http://127.0.0.1:8766), installs it from its published Agent Card
//                       and asks it with call_agent. Only within AutoMCPConfig.Allowed.
//
// Fictional company, products and prices.
// =============================================================================

{$APPTYPE CONSOLE}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.StrUtils,
  System.SyncObjs,
  uMakerAi.Agents,
  uMakerAi.A2A.Server,
  uMakerAi.A2A.Client,
  uMakerAi.Chat.Messages,
  uMakerAi.Tools.Functions,
  uMakerAi.Guardrails,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations;   // registers every driver

type
  TProduct = record
    Name, Keywords, Notes: string;
    Price, Stock: Integer;
  end;

const
  CATALOG: array [0 .. 3] of TProduct = (
    (Name: 'Huila Reserve'; Keywords: 'huila,reserve,fruit,panela,berry,berries';
     Notes: 'panela (raw cane sugar), red berries, bright acidity'; Price: 38000; Stock: 24),
    (Name: 'Nariño Altura'; Keywords: 'nariño,narino,altura,citrus,caramel';
     Notes: 'citrus, caramel, medium body'; Price: 42000; Stock: 10),
    (Name: 'Sierra Nevada Organic'; Keywords: 'sierra,nevada,organic,chocolate,walnut';
     Notes: 'dark chocolate, walnut, full body'; Price: 36000; Stock: 0),
    (Name: 'Smooth Decaf'; Keywords: 'decaf,decaffeinated,smooth,night,evening,cacao,cocoa';
     Notes: 'smooth cacao, sweet, mountain water process'; Price: 34000; Stock: 15));

  SAMPLE_QUESTIONS: array [0 .. 1] of string = (
    'I like coffees with chocolate notes. Which one do you recommend and how much is it?',
    'Do you have Nariño Altura? I want 2 bags, how much would I pay?');

type
  // Nodes of the catalog agent
  TCatalogHandlers = class
  public
    procedure SearchExec(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure SignExec(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
  end;

var
  ConsoleLock: TCriticalSection;

procedure Log(const S: string);
begin
  ConsoleLock.Enter;
  try
    Writeln(S);
  finally
    ConsoleLock.Leave;
  end;
end;

function ProductText(const P: TProduct): string;
begin
  // Prices in COP with the English thousands separator: 38,000 COP
  Result := Format('%s: notes of %s; 340 g bag at %s COP; ', [P.Name, P.Notes,
    FormatFloat('#,##0', P.Price, TFormatSettings.Invariant)]);
  if P.Stock > 0 then
    Result := Result + Format('%d bags available.', [P.Stock])
  else
    Result := Result + 'OUT OF STOCK.';
end;

procedure TCatalogHandlers.SearchExec(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string;
  var Output: string);
var
  Query, Keyword: string;
  Found: TStringList;
  P: TProduct;
begin
  // Runs on an A2A server thread: the console is locked
  Log('    [A2A agent] query received: ' + Input);
  Query := LowerCase(Input);
  Found := TStringList.Create;
  try
    for P in CATALOG do
      for Keyword in P.Keywords.Split([',']) do
        if Query.Contains(Keyword) then
        begin
          Found.Add(ProductText(P));
          Break;
        end;
    // No match: the whole catalog, so the model can choose
    if Found.Count = 0 then
      for P in CATALOG do
        Found.Add(ProductText(P));
    Output := String.Join(' ', Found.ToStringArray);
  finally
    Found.Free;
  end;
end;

procedure TCatalogHandlers.SignExec(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string;
  var Output: string);
begin
  Output := Input + ' (Source: Café La Ladera catalog; prices include VAT, shipping not included.)';
end;

const
  // The package that ppm publish --desde-url builds from this agent's Agent Card
  // (the name comes from the card's name)
  AGENT_PACKAGE = 'cafe-la-ladera-catalog-agent';

type
  // What you see in the console with --ppm: every call (guardrail), the AutoMCP
  // notices and the install decision
  TListener = class
    procedure Notify(Sender: TObject; const Msg: string);
    procedure Review(Sender: TObject; const AToolName, AArguments: string; var AAllow: Boolean; var AReason: string);
    procedure Install(Sender: TObject; const APkgName: string; var AAllow: Boolean);
  end;

function Summary(const AText: string; AMax: Integer = 150): string;
begin
  Result := AText.Replace(#13, ' ').Replace(#10, ' ').Trim;
  if Length(Result) > AMax then
    Result := Copy(Result, 1, AMax) + '…';
end;

procedure TListener.Notify(Sender: TObject; const Msg: string);
begin
  if Msg.StartsWith('[AutoMCP]') then
    Log('  ' + Msg);
end;

procedure TListener.Review(Sender: TObject; const AToolName, AArguments: string; var AAllow: Boolean; var AReason: string);
begin
  Log('  [tool] ' + AToolName + ' ' + Summary(AArguments));
  AAllow := True;
end;

procedure TListener.Install(Sender: TObject; const APkgName: string; var AAllow: Boolean);
begin
  // With the event hooked up, ITS decision is final: Allowed is applied here by hand
  AAllow := (Sender as TAiFunctions).AutoMCPConfig.Allowed.IndexOf(APkgName) >= 0;
  Log('  [OnAutoMCPRequest] "' + APkgName + '": ' + IfThen(AAllow, 'allowed (it is in Allowed)',
    'rejected (it is not in Allowed)'));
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

function HasFlag(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AName) then
      Exit(True);
end;

// Free question: the first argument that is neither an option nor an option value
function FreeQuestion: string;
var
  I: Integer;
begin
  Result := '';
  I := 1;
  while I <= ParamCount do
  begin
    if ParamStr(I).StartsWith('--') then
    begin
      // options without a value; --ppm may carry one (a URL) or not
      if SameText(ParamStr(I), '--ppm') then
      begin
        if (I < ParamCount) and ParamStr(I + 1).StartsWith('http') then
          Inc(I);
      end
      else if not (SameText(ParamStr(I), '--no-llm') or SameText(ParamStr(I), '--agent-only')) then
        Inc(I); // skips the option value
    end
    else
      Exit(ParamStr(I));
    Inc(I);
  end;
end;

function ApiKeyFor(const ADriver: string): string;
begin
  if SameText(ADriver, 'Ollama') or SameText(ADriver, 'LMStudio') or SameText(ADriver, 'GenericLLM') then
    Result := ''
  else if SameText(ADriver, 'OpenAi') then
    Result := '@OPENAI_API_KEY'
  else
    Result := '@' + UpperCase(ADriver) + '_API_KEY';
end;

procedure AskWithoutLLM(AFuncs: TAiFunctions; const AQuestion: string);
var
  ToolCall: TAiToolsFunction;
begin
  ToolCall := TAiToolsFunction.Create;
  try
    ToolCall.Name := 'coffee_catalog';
    ToolCall.Arguments := '{"query":"' + AQuestion.Replace('"', '''') + '"}';
    AFuncs.DoCallFunction(ToolCall);
    Log('  Agent answer: ' + ToolCall.Response);
  finally
    ToolCall.Free;
  end;
end;

var
  Handlers: TCatalogHandlers;
  Agent: TAIAgentManager;
  Server: TAiA2AServer;
  Funcs: TAiFunctions;
  AgentTool: TAiA2AAgentTool;
  Conn: TAiChatConnection;
  Port: Integer;
  Driver, Model, Key, Url, Answer, Registry: string;
  NoLLM, ViaPPM: Boolean;
  Guard: TAiGuardrails;
  Listener: TListener;
  Questions: TArray<string>;
  Question: string;
var
  OutBuf: array [0 .. 0] of Byte;

begin
  {$IFDEF MSWINDOWS}
  // Accents in the console (Café, Nariño)
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  // Output to a pipe (recordings, logs): the RTL gathers it in 128-byte blocks and
  // streaming would show up all at once. With a 1-byte buffer every character goes
  // out as it is written (in a real console it was already flushed on every Write).
  SetTextBuf(Output, OutBuf, 1);
  ConsoleLock := TCriticalSection.Create;
  Handlers := TCatalogHandlers.Create;
  Agent := TAIAgentManager.Create(nil);
  Server := TAiA2AServer.Create(nil);
  Funcs := TAiFunctions.Create(nil);
  AgentTool := TAiA2AAgentTool.Create(nil);
  Conn := TAiChatConnection.Create(nil);
  Guard := TAiGuardrails.Create(nil);
  Listener := TListener.Create;
  try
    try
      Port := StrToIntDef(ArgValue('--port', '8293'), 8293);
      Url := Format('http://localhost:%d', [Port]);

      // --- 1. The catalog agent, published over A2A -----------------------
      Agent.Name := 'CatalogAgent';
      Agent.AddNode('Search', Handlers.SearchExec).AddNode('Sign', Handlers.SignExec)
        .AddEdge('Search', 'Sign')
        .SetEntryPoint('Search').SetFinishPoint('Sign');

      Server.AgentManager := Agent;
      Server.AgentName := 'Café La Ladera Catalog Agent';
      Server.AgentDescription := 'Prices, tasting notes and stock of the Café La Ladera coffees';
      Server.Skills.AddSkill('catalog', 'Product catalog',
        'Answers prices, tasting notes and stock of each coffee', 'coffee, prices, catalog, stock, inventory');
      Server.Port := Port;
      Server.Active := True;
      Log('A2A agent at ' + Url + '  (Agent Card: ' + Url + '/.well-known/agent-card.json)');

      // --agent-only: just the service (to publish it with ppm publish --desde-url)
      if HasFlag('--agent-only') then
      begin
        Log('Agent only: ' + IfThen(ArgValue('--seconds', '') <> '', 'closes in ' + ArgValue('--seconds', '') + ' s',
          'Enter to quit'));
        if ArgValue('--seconds', '') <> '' then
          Sleep(StrToIntDef(ArgValue('--seconds', ''), 60) * 1000)
        else
          Readln;
        Exit;
      end;

      ViaPPM := HasFlag('--ppm');
      if not ViaPPM then
      begin
        // --- 2. The tool: the remote agent as seen from the chat -------------
        AgentTool.AgentUrl := Url;
        AgentTool.ToolName := 'coffee_catalog';
        AgentTool.Description := 'Queries the Café La Ladera catalog. Use it for prices, stock or recommendations';
        AgentTool.Functions := Funcs;  // assigning it registers the function
        AgentTool.DiscoverFromCard;    // appends the description the agent publishes
        Log('Tool for the model: ' + AgentTool.ToolName + ' - ' + AgentTool.Description);
        Log('');
      end
      else
      begin
        // --- 2'. No URL: the agent is discovered in the PPM registry ---------
        Registry := ArgValue('--ppm', '');
        if not Registry.StartsWith('http') then
          Registry := GetEnvironmentVariable('REGISTRY_LADERA');
        if Registry = '' then
          Registry := 'http://127.0.0.1:8766';
        Guard.OnCheckToolCall := Listener.Review;
        Funcs.Guardrails := Guard;
        Funcs.OnLog := Listener.Notify;
        Funcs.OnAutoMCPRequest := Listener.Install;
        Funcs.AutoMCPConfig.RegistryUrl := Registry;          // where to search
        Funcs.AutoMCPConfig.Allowed.Add(AGENT_PACKAGE);       // the only thing that can be installed
        Funcs.AutoMCPConfig.Active := True;                   // ppm_search, ppm_install, call_mcp_tool and call_agent
        Log('The chat does not know the catalog URL: it looks it up in the registry ' + Registry);
        Log('');
      end;

      Question := FreeQuestion;
      if Question <> '' then
        Questions := [Question]
      else
        Questions := [SAMPLE_QUESTIONS[0], SAMPLE_QUESTIONS[1]];

      // --- 3. The chat -------------------------------------------------------
      Driver := ArgValue('--driver', 'OpenAi');
      Model := ArgValue('--model', '');
      Key := ApiKeyFor(Driver);
      NoLLM := HasFlag('--no-llm');
      if (not NoLLM) and Key.StartsWith('@') and (GetEnvironmentVariable(Key.Substring(1)) = '') then
      begin
        Log('The ' + Key.Substring(1) + ' variable is missing: the tool is called directly, without an LLM.');
        Log('');
        NoLLM := True;
      end;

      if NoLLM and ViaPPM then
      begin
        Log('--ppm needs a model (it is the model that searches for and installs the agent).');
        Exit;
      end;
      if NoLLM then
      begin
        for Question in Questions do
        begin
          Log('> ' + Question);
          AskWithoutLLM(Funcs, Question);
          Log('');
        end;
        Exit;
      end;

      Conn.DriverName := Driver;
      if Model <> '' then
        Conn.Model := Model;
      if Key <> '' then
        Conn.Params.Values['ApiKey'] := Key;
      Conn.Params.Values['Asynchronous'] := 'False';
      if ViaPPM then
        Conn.SystemPrompt.Text :=
          'You are Lucía, the customer service assistant at Café La Ladera. ' +
          'Product, price and stock data are held by the store''s catalog agent: ' +
          'find it in the registry, install it and ask it; never make up prices. Answer in English, ' +
          'briefly and warmly, in plain text without Markdown: the answer is shown in a console.' + sLineBreak +
          Funcs.GetAutoMCPSystemPrompt
      else
        Conn.SystemPrompt.Text :=
          'You are Lucía, the customer service assistant at Café La Ladera. ' +
          'For any product, price or stock data, use the coffee_catalog tool; ' +
          'never make up prices. Answer in English, briefly and warmly, in plain text without Markdown: ' +
          'the answer is shown in a console.';
      Conn.AiFunctions := Funcs;
      Conn.Tool_Active := True;   // typed channel: the driver sends the tools
      Log(Format('Chat: %s / %s', [Conn.DriverName, Conn.AiChat.Model]));
      Log('');

      for Question in Questions do
      begin
        Log('> ' + Question);
        Answer := Conn.AddMessageAndRun(Question, 'user', []);
        if Answer = '' then
          Log('  (no answer) ' + Conn.AiChat.LastError)
        else
          Log('  ' + Answer.Trim);
        Log('');
      end;
    except
      on E: Exception do
        Log(E.ClassName + ': ' + E.Message);
    end;
  finally
    Server.Active := False;
    Conn.Free;
    Funcs.Guardrails := nil;
    Guard.Free;
    Listener.Free;
    AgentTool.Free;
    Funcs.Free;
    Server.Free;
    Agent.Free;
    Handlers.Free;
    ConsoleLock.Free;
  end;
end.
