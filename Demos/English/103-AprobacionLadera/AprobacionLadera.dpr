program AprobacionLadera;

// =============================================================================
// DEMO 103 - Human in the loop, with checkpoints
// =============================================================================
// A large order is not dispatched until the shift manager approves it. The
// graph stops at the Approve node, saves its state to disk and the program
// ends: nothing is left waiting in memory. Hours later (another run of the
// .exe) the shift manager's answer arrives and the graph continues where it
// left off.
//
//   Quote (code) -> Approve (TAiWaitApprovalTool) -> Decide (code)
//                                                 -> Write (TLLMNode)
//
//   - TAiWaitApprovalTool : suspends the graph and fires OnSuspend with the
//                           question and the context (the quote on the blackboard).
//   - TAiFileCheckpointer : saves the suspended thread in checkpoints\.
//   - ResumeThread        : resumes the thread with the human answer as Input.
//
// Usage:
//   AprobacionLadera.exe                     quotes and waits for approval
//   AprobacionLadera.exe --respond "text"    the shift manager answers; the graph continues
//
// Requires OPENAI_API_KEY for the Writer. Fictitious company, customers and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  uMakerAi.Agents,
  uMakerAi.Agents.Checkpoint,
  uMakerAi.Agents.Tools.Approval,
  uMakerAi.Agents.Node.LLM,
  uMakerAi.Chat.Initializations;   // drivers for the TLLMNode

const
  APPROVAL_NODE = 'Approve';
  LIMIT_WITHOUT_APPROVAL = 1500000;   // COP: above this, the shift manager decides
  ORDER = 'Hotel Casa Verde: 25 kilos of Sierra Nevada Organic';
  PRICE_PER_KILO = 92000;
  KILOS = 25;
  DISCOUNT = 15;                      // % from 25 kg

type
  TSale = class
  public
    Suspended: Boolean;
    procedure Quote(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Decide(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Suspend(Sender: TObject; const AThreadID, ANodeName, AReason, AContext: string);
    procedure ExitNode(Sender: TObject; Node: TAIAgentsNode);
  end;

function Cop(AValue: Int64): string;
begin
  // English thousands separator: 1,500,000 COP
  Result := FormatFloat('#,##0', AValue, TFormatSettings.Invariant) + ' COP';
end;

procedure TSale.Quote(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Gross, Total: Int64;
begin
  Gross := Int64(KILOS) * PRICE_PER_KILO;
  Total := Gross * (100 - DISCOUNT) div 100;
  Output := Format('%s. Subtotal %s, discount %d %%, total %s.',
    [Input, Cop(Gross), DISCOUNT, Cop(Total)]);
  Node.Graph.Blackboard.SetString('quote', Output);
  Writeln('  [Quote] ', Output);
  if Total > LIMIT_WITHOUT_APPROVAL then
    Writeln('  [Quote] exceeds ', Cop(LIMIT_WITHOUT_APPROVAL), ': needs the shift manager''s approval');
end;

// The human answer arrives as Input: the request for the Writer is built here
procedure TSale.Decide(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
begin
  Writeln('  [Decide] shift manager''s answer: ', Input.Trim);
  Output := 'Quote: ' + Node.Graph.Blackboard.GetString('quote') + sLineBreak +
    'Shift manager''s answer: ' + Input.Trim;
end;

procedure TSale.Suspend(Sender: TObject; const AThreadID, ANodeName, AReason, AContext: string);
begin
  Suspended := True;
  Writeln('  [', ANodeName, '] ', AReason);
  Writeln('  The graph stops and saves its state. Thread: ', AThreadID);
end;

procedure TSale.ExitNode(Sender: TObject; Node: TAIAgentsNode);
begin
  if Node is TLLMNode then
    Writeln('  [', Node.Name, '] ', AdjustLineBreaks(Node.Output.Trim).Replace(sLineBreak, sLineBreak + '  '));
end;

function CheckpointFolder: string;
begin
  Result := TPath.Combine(ExtractFilePath(ParamStr(0)), 'checkpoints');
end;

function ValueOf(const AName: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount - 1 do
    if SameText(ParamStr(I), AName) then
      Exit(ParamStr(I + 1));
end;

procedure WaitFor(AGraph: TAIAgentManager);
begin
  while AGraph.Busy do
    CheckSynchronize(50);
  CheckSynchronize;
end;

var
  Sale: TSale;
  Graph: TAIAgentManager;
  Approval: TAiWaitApprovalTool;
  Writer: TLLMNode;
  Pending: TArray<string>;
  Answer: string;
var
  OutBuf: array [0 .. 0] of Byte;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  // Output to a pipe (recordings, logs): the RTL gathers it in 128-byte blocks.
  // With a 1-byte buffer every character goes out as it is written.
  SetTextBuf(Output, OutBuf, 1);
  if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
  begin
    Writeln('The OPENAI_API_KEY variable is missing.');
    ExitCode := 1;
    Exit;
  end;

  Sale := TSale.Create;
  Graph := TAIAgentManager.Create(nil);
  try
    try
      // The same graph in both runs: the checkpoint saves the state, not the code
      Graph.Name := 'WholesaleSale';
      Graph.AddNode('Quote', Sale.Quote)
        .AddNode(APPROVAL_NODE, nil)
        .AddNode('Decide', Sale.Decide);

      // Approve: suspends the graph and leaves the quote as the context of the question
      Approval := TAiWaitApprovalTool.Create(Graph.FindNode(APPROVAL_NODE));
      Approval.SuspendReason := 'Order over ' + Cop(LIMIT_WITHOUT_APPROVAL) + ': do you approve it?';
      Approval.ContextKey := 'quote';
      Graph.FindNode(APPROVAL_NODE).Tool := Approval;

      Writer := TLLMNode.Create(Graph);
      Writer.Name := 'Write';
      Writer.DriverName := 'OpenAi';
      Writer.ApiKey := '@OPENAI_API_KEY';
      Writer.SystemPrompt :=
        'You are Lucía, from Café La Ladera. With the quote and the shift manager''s answer, write the ' +
        'message for the customer in English: if it was approved, confirm the order with the total and ' +
        'whatever the shift manager says; if not, explain it kindly. 3 sentences at most, plain text, ' +
        'without making up any data.';
      Graph.AddNode(Writer)
        .AddEdge('Quote', APPROVAL_NODE)
        .AddEdge(APPROVAL_NODE, 'Decide')
        .AddEdge('Decide', 'Write')
        .SetEntryPoint('Quote')
        .SetFinishPoint('Write');

      // The suspension goes to disk: it survives the program closing
      ForceDirectories(CheckpointFolder);
      Graph.Checkpointer := TAiFileCheckpointer.Create(CheckpointFolder);
      Graph.OnSuspend := Sale.Suspend;
      Graph.OnExitNode := Sale.ExitNode;

      Answer := ValueOf('--respond');
      Pending := Graph.GetActiveThreads;
      if Answer = '' then
      begin
        Writeln('Order: ', ORDER);
        Graph.Run(ORDER, nil);
        WaitFor(Graph);
        if Sale.Suspended then
          Writeln('  Checkpoint in checkpoints\. The program ends; nothing is left waiting in memory.');
      end
      else if Length(Pending) = 0 then
        Writeln('No orders are waiting for approval.')
      else
      begin
        Writeln('Thread recovered from the checkpoint: ', Pending[0]);
        if not Graph.ResumeThread(Pending[0], APPROVAL_NODE, Answer) then
          raise Exception.Create('Could not resume thread ' + Pending[0]);
        WaitFor(Graph);
        Writeln('  Orders waiting for approval: ', Length(Graph.GetActiveThreads));
      end;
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
    Sale.Free;
  end;
end.
