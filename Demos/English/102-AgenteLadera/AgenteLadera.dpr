program AgenteLadera;

// =============================================================================
// DEMO 102 - The first agent: TLLMNode
// =============================================================================
// A chat answers; an agent acts. TLLMNode is an agent node with a model,
// some instructions and tools: it decides which tool to use, reads the
// result and keeps going until the task is done (the ReAct loop is handled
// by the provider's function calling).
//
//   Support  (TLLMNode)  complaint-response skill from demo 101 + two
//                        tools: check_order and schedule_exchange
//        |
//   Reviewer (TLLMNode)  checks the reply against the skill's rules
//
//   - Skill    : TAiSkill.FromFolder; its SKILL.md is the base of the node's prompt.
//   - Registry : the demo's own TAiToolRegistry, filled from a TAiFunctions
//                (RegisterFromTAiFunctions): the same functions as a chat.
//   - Graph    : TAIAgentManager with the fluent API; the output of a node is
//                the input of the next one.
//
// Requires OPENAI_API_KEY. Fictitious company, customers, orders and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  uMakerAi.Chat.Messages,
  uMakerAi.Tools.Functions,
  uMakerAi.Agents,
  uMakerAi.Agents.Skill,
  uMakerAi.Agents.ToolRegistry,
  uMakerAi.Agents.Node.LLM,
  uMakerAi.Chat.Initializations;   // drivers for the TLLMNodes

const
  CUSTOMER_MESSAGE =
    'Message from the customer Marta Gómez: "Hi, it''s order 1047. I ordered the Huila Reserve whole bean ' +
    'and it arrived ground. I need it for Saturday."';

type
  // The agent's tools and the graph events ('of object')
  TShop = class
  public
    procedure CheckOrder(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    procedure ScheduleExchange(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    procedure EnterNode(Sender: TObject; Node: TAIAgentsNode);
    procedure ExitNode(Sender: TObject; Node: TAIAgentsNode);
  end;

procedure TShop.CheckOrder(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
var
  Number: string;
begin
  Handled := True;
  Number := ToolCall.Params.Values['number'].Trim;
  Writeln('   [tool] check_order ', Number);
  if Number = '1047' then
    ToolCall.Response := 'Order 1047 from Marta Gómez, Medellín: 2 bags of Huila Reserve (340 g). ' +
      'Grind ordered: whole bean. Shipped: ground for French press (packing error). ' +
      'Delivered on October 20.'
  else
    ToolCall.Response := 'Order ' + Number + ' does not exist.';
end;

procedure TShop.ScheduleExchange(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
var
  Number: string;
begin
  Handled := True;
  Number := ToolCall.Params.Values['number'].Trim;
  Writeln('   [tool] schedule_exchange ', Number, ' (', ToolCall.Params.Values['reason'].Trim, ')');
  if Number = '1047' then
    ToolCall.Response := 'Exchange scheduled at no cost: 2 bags of Huila Reserve whole bean. ' +
      'Tracking number LAD-55821, ships tomorrow Thursday and arrives in Medellín on Friday. ' +
      'The customer hands the ground bags to the courier.'
  else
    ToolCall.Response := 'Order ' + Number + ' does not exist.';
end;

procedure TShop.EnterNode(Sender: TObject; Node: TAIAgentsNode);
begin
  Writeln('-> node ', Node.Name);
end;

// The output of each node, when it finishes: it is the input of the next one
procedure TShop.ExitNode(Sender: TObject; Node: TAIAgentsNode);
begin
  Writeln('   ', Node.Name, ': ', AdjustLineBreaks(Node.Output.Trim).Replace(sLineBreak, sLineBreak + '   '));
  Writeln;
end;

function CreateFunctions(AShop: TShop): TAiFunctions;
var
  F: TFunctionActionItem;
  P: TFunctionParamsItem;
begin
  Result := TAiFunctions.Create(nil);

  F := Result.Functions.Add;
  F.FunctionName := 'check_order';
  F.Description.Text := 'Details of a Café La Ladera order: customer, products, grind and delivery.';
  F.OnAction := AShop.CheckOrder;
  P := F.Parameters.Add;
  P.Name := 'number';
  P.ParamType := ptString;
  P.Description.Text := 'Order number.';
  P.Required := True;

  F := Result.Functions.Add;
  F.FunctionName := 'schedule_exchange';
  F.Description.Text := 'Schedules the exchange of a wrong order, at no cost to the customer. ' +
    'Returns the tracking number and the delivery date.';
  F.OnAction := AShop.ScheduleExchange;
  P := F.Parameters.Add;
  P.Name := 'number';
  P.ParamType := ptString;
  P.Description.Text := 'Order number.';
  P.Required := True;
  P := F.Parameters.Add;
  P.Name := 'reason';
  P.ParamType := ptString;
  P.Description.Text := 'What went wrong.';
  P.Required := True;
end;

// The skills folder of demo 101 (the .exe ends up in Win64\Release). Going up
// from Demos\English\102-AgenteLadera it finds Demos\English\101-SkillsLadera first.
function SkillFolder(const AName: string): string;
var
  Dir: string;
  I: Integer;
begin
  Dir := ExtractFilePath(ParamStr(0));
  for I := 0 to 4 do
  begin
    Result := TPath.Combine(Dir, '101-SkillsLadera\skills\' + AName);
    if TDirectory.Exists(Result) then
      Exit;
    Dir := TPath.GetDirectoryName(ExcludeTrailingPathDelimiter(Dir));
  end;
  raise Exception.Create('The ' + AName + ' skill of demo 101 was not found');
end;

function NewNode(AGraph: TAIAgentManager; const AName: string): TLLMNode;
begin
  Result := TLLMNode.Create(AGraph);
  Result.Name := AName;
  Result.DriverName := 'OpenAi';
  Result.ApiKey := '@OPENAI_API_KEY';
end;

procedure WaitFor(AGraph: TAIAgentManager);
begin
  while AGraph.Busy do
    CheckSynchronize(50);
  CheckSynchronize;
end;

var
  Shop: TShop;
  Functions: TAiFunctions;
  Registry: TAiToolRegistry;
  Graph: TAIAgentManager;
  Support, Reviewer: TLLMNode;
var
  OutputBuf: array [0 .. 0] of Byte;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  // Output to a pipe (recordings, logs): the RTL gathers it in 128-byte blocks.
  // With a 1-byte buffer every character goes out as it is written.
  SetTextBuf(Output, OutputBuf, 1);
  if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
  begin
    Writeln('The OPENAI_API_KEY variable is missing.');
    ExitCode := 1;
    Exit;
  end;

  Shop := TShop.Create;
  Functions := CreateFunctions(Shop);
  Registry := TAiToolRegistry.Create;
  Graph := TAIAgentManager.Create(nil);
  try
    try
      // The agent's tools: the same functions a chat would use
      Registry.RegisterFromTAiFunctions(Functions);

      // The agent: model + skill + tools
      Support := NewNode(Graph, 'Support');
      Support.Skill := TAiSkill.FromFolder(SkillFolder('complaint-response'));   // the node frees it
      Support.SystemPrompt :=
        'Before replying, check the order and, if it was the shop''s mistake, schedule the exchange. ' +
        'Use the real data from the tools. Answer in English, plain text, no Markdown.';
      Support.Registry := Registry;

      // The reviewer: no tools, it only reviews
      Reviewer := NewNode(Graph, 'Reviewer');
      Reviewer.UseAllTools := False;
      Reviewer.SystemPrompt :=
        'You review the reply another agent prepared for a Café La Ladera customer. ' +
        'Rules: 4 sentences at most, no emojis, signed "Lucía, Café La Ladera", and it must state the ' +
        'tracking number and the delivery day. If it meets everything, write APPROVED on the first line and ' +
        'below it the reply as is. If not, write CORRECTED and below it the corrected version. ' +
        'Plain text, in English.';

      Graph.OnEnterNode := Shop.EnterNode;
      Graph.OnExitNode := Shop.ExitNode;
      Graph.AddNode(Support)
        .AddNode(Reviewer)
        .AddEdge('Support', 'Reviewer')
        .SetEntryPoint('Support')
        .SetFinishPoint('Reviewer');

      Writeln(CUSTOMER_MESSAGE);
      Writeln;
      Graph.Run(CUSTOMER_MESSAGE, nil);
      WaitFor(Graph);
      ExitCode := 0;
    except
      on E: Exception do
      begin
        Writeln('ERROR: ', E.ClassName, ': ', E.Message);
        ExitCode := 2;
      end;
    end;
  finally
    Graph.Free;
    Registry.Free;
    Functions.Free;
    Shop.Free;
  end;
end.
