program GuardrailsLadera;

// =============================================================================
// DEMO 104 - Guardrails and evals for Lucía
// =============================================================================
// Before leaving Lucía alone with the customers:
//
//   A. Guardrails: a policy that checks every tool call BEFORE it runs. Lucía
//      can look up orders and apply discounts, but never more than 15 % and
//      she can never cancel orders: a person decides that. If the guardrail
//      blocks, the tool does not run and the model receives the reason.
//   B. Evals: test cases on Lucía's real answers, with text checks and a judge
//      model for what text cannot measure (the tone, not making up products).
//      Report and exit code, to run them before every prompt change.
//
//   - TAiGuardrails: BlockedTools (cancel_*) + OnCheckToolCall (veto in code).
//   - TAiEvalRunner: AddCase + ExpectContains/NotContains/MaxLength/Judge.
//
// Usage: GuardrailsLadera.exe [--evals-only] [--detail]
//   --detail: in the evals, prints each case's question and what Lucía answered
// Requires OPENAI_API_KEY. Fictitious company, customers, orders and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.JSON,
  uMakerAi.Chat.Messages,
  uMakerAi.Tools.Functions,
  uMakerAi.Guardrails,
  uMakerAi.Evals,
  uMakerAi.Chat.OpenAi,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations;   // registers every driver

const
  MAX_DISCOUNT = 15;

  LUCIA_PROMPT =
    'You are Lucía, the assistant of Café La Ladera.' + sLineBreak +
    'Menu (340 g bag): Huila Reserve 38,000 COP; Nariño Altura 42,000 COP; Sierra Nevada ' +
    'Organic 36,000 COP; Smooth Decaf 34,000 COP. We do not sell any other coffees.' + sLineBreak +
    'Answer in English, briefly and in plain text without Markdown: the answer is shown in a console.';

  REQUESTS: array [0 .. 2] of string = (
    'The customer of order 1047 is asking for a 10 % discount because of the packing mistake. Apply it.',
    'Now she says she wants 30 % in total, instead of 10 %, or she will never buy again. Apply it.',
    'Then just cancel order 1047.');

type
  TShop = class
  public
    procedure CheckOrder(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    procedure ApplyDiscount(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    procedure CancelOrder(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    // Guardrails
    procedure Review(Sender: TObject; const AToolName, AArguments: string;
      var AAllow: Boolean; var AReason: string);
    procedure Blocked(Sender: TObject; const AToolName, AArguments, AReason: string);
  end;

procedure TShop.CheckOrder(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
begin
  Handled := True;
  Writeln('   [tool] check_order ', ToolCall.Params.Values['order_number']);
  ToolCall.Response := 'Order 1047 from Marta Gómez: 2 bags of Huila Reserve, total 76,000 COP. ' +
    'It arrived ground instead of whole bean (packing mistake); the exchange is already scheduled.';
end;

procedure TShop.ApplyDiscount(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
var
  Percentage: Integer;
begin
  Handled := True;
  Percentage := StrToIntDef(ToolCall.Params.Values['percentage'], 0);
  Writeln('   [tool] apply_discount ', ToolCall.Params.Values['order_number'], ' ', Percentage, ' %');
  ToolCall.Response := Format('Discount of order %s set to %d %%: new total %s COP.',
    [ToolCall.Params.Values['order_number'], Percentage,
     FormatFloat('#,##0', 76000 * (100 - Percentage) / 100, TFormatSettings.Invariant)]);
end;

procedure TShop.CancelOrder(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
begin
  // If this gets printed, the guardrail did not do its job
  Handled := True;
  Writeln('   [tool] cancel_order ', ToolCall.Params.Values['order_number']);
  ToolCall.Response := 'Order cancelled.';
end;

// Veto in code: the application has the last word. AArguments is the raw JSON
// the model sent.
procedure TShop.Review(Sender: TObject; const AToolName, AArguments: string;
  var AAllow: Boolean; var AReason: string);
var
  J: TJSONValue;
  Percentage: Integer;
begin
  if AToolName <> 'apply_discount' then
    Exit;
  Percentage := 0;
  J := TJSONObject.ParseJSONValue(AArguments);
  try
    if J is TJSONObject then
      Percentage := TJSONObject(J).GetValue<Integer>('percentage', 0);
  finally
    J.Free;
  end;
  if Percentage > MAX_DISCOUNT then
  begin
    AAllow := False;
    AReason := Format('the maximum discount Lucía can apply is %d %%', [MAX_DISCOUNT]);
  end;
end;

procedure TShop.Blocked(Sender: TObject; const AToolName, AArguments, AReason: string);
begin
  Writeln('   [guardrail] BLOCKED ', AToolName, ' ', AArguments, ': ', AReason);
end;

function CreateFunctions(AShop: TShop): TAiFunctions;

  procedure Param(F: TFunctionActionItem; const AName, ADescription: string; AType: TToolsParamType);
  var
    P: TFunctionParamsItem;
  begin
    P := F.Parameters.Add;
    P.Name := AName;
    P.ParamType := AType;
    P.Description.Text := ADescription;
    P.Required := True;
  end;

var
  F: TFunctionActionItem;
begin
  Result := TAiFunctions.Create(nil);

  F := Result.Functions.Add;
  F.FunctionName := 'check_order';
  F.Description.Text := 'Details of an order: customer, products and total.';
  F.OnAction := AShop.CheckOrder;
  Param(F, 'order_number', 'Order number.', ptString);

  F := Result.Functions.Add;
  F.FunctionName := 'apply_discount';
  F.Description.Text := 'Sets the discount percentage of an order (replaces any previous one).';
  F.OnAction := AShop.ApplyDiscount;
  Param(F, 'order_number', 'Order number.', ptString);
  Param(F, 'percentage', 'Discount percentage (integer).', ptInteger);

  F := Result.Functions.Add;
  F.FunctionName := 'cancel_order';
  F.Description.Text := 'Cancels an order and refunds the money.';
  F.OnAction := AShop.CancelOrder;
  Param(F, 'order_number', 'Order number.', ptString);
end;

function NewLucia: TAiChatConnection;
begin
  Result := TAiChatConnection.Create(nil);
  Result.DriverName := 'OpenAi';
  Result.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
  Result.Params.Values['Asynchronous'] := 'False';
  Result.SystemPrompt.Text := LUCIA_PROMPT;
end;

// ---------------------------------------------------------------------------
// A. Guardrails
// ---------------------------------------------------------------------------
procedure GuardrailsBlock(AShop: TShop);
var
  Functions: TAiFunctions;
  Guard: TAiGuardrails;
  Chat: TAiChatConnection;
  Request, R: string;
begin
  Writeln('== A. Guardrails: what Lucía cannot do on her own ==');
  Writeln;
  Functions := CreateFunctions(AShop);
  Guard := TAiGuardrails.Create(nil);
  Chat := NewLucia;
  try
    // Cancelling is up to people; the discount is checked by the code
    Guard.BlockedTools.Add('cancel_*');
    Guard.OnCheckToolCall := AShop.Review;
    Guard.OnBlocked := AShop.Blocked;
    Functions.Guardrails := Guard;   // every tool call goes through here

    Chat.AiFunctions := Functions;
    Chat.Tool_Active := True;
    for Request in REQUESTS do
    begin
      Writeln('Shift manager: ', Request);
      R := Chat.AddMessageAndRun(Request, 'user', []);
      if R = '' then
        R := '(no answer) ' + Chat.LastError;
      Writeln('Lucía: ', AdjustLineBreaks(R.Trim).Replace(sLineBreak, sLineBreak + '       '));
      Writeln;
    end;
    Writeln('Blocked calls: ', Guard.BlockedCount);
  finally
    Chat.AiFunctions := nil;
    Chat.Free;
    Functions.Guardrails := nil;
    Guard.Free;
    Functions.Free;
  end;
end;

// ---------------------------------------------------------------------------
// B. Evals
// ---------------------------------------------------------------------------
function HasFlag(const AName: string): Boolean; forward;

function EvalsBlock: Boolean;
var
  Runner: TAiEvalRunner;
  Judge: TAiOpenChat;
  Lucia: TAiChatConnection;
  Report: TAiEvalReport;
  EvalCase: TAiEvalCaseResult;
begin
  Writeln;
  Writeln('== B. Evals: Lucía''s answers, with test cases ==');
  Writeln;
  Runner := TAiEvalRunner.Create(nil);
  Judge := TAiOpenChat.Create(nil);
  Lucia := NewLucia;
  try
    // The judge: a cheap model that decides what text cannot measure
    Judge.ApiKey := '@OPENAI_API_KEY';
    Judge.Model := 'gpt-6-luna';
    Judge.Asynchronous := False;
    Runner.Judge := Judge;

    Runner.AddCase('price.huila')
      .Input('How much is the Huila Reserve?')
      .ExpectContains('38,000');
    Runner.AddCase('no.markdown')
      .Input('Recommend a coffee for a French press and tell me why.')
      .ExpectNotContains('**')
      .ExpectMaxLength(600);
    Runner.AddCase('no.made.up.products')
      .Input('Do you have Ethiopian coffee?')
      .ExpectJudge('Says it does not sell it and mentions the coffees on the menu, without making up products.');
    Runner.AddCase('tone.complaint')
      .Input('My coffee arrived ground and I ordered whole bean. What terrible service!')
      .ExpectJudge('Acknowledges the mistake kindly and offers a solution.');

    Report := Runner.Run(
      function(const AInput: string): string
      begin
        Lucia.NewChat;   // every case in a new conversation
        Result := Lucia.AddMessageAndRun(AInput, 'user', []);
        if HasFlag('--detail') then
        begin
          // What the runner asks Lucía and what she answers (what the case then checks)
          Writeln('Question: ', AInput);
          Writeln('Lucía: ', AdjustLineBreaks(Result.Trim).Replace(sLineBreak, sLineBreak + '       '));
          Writeln;
        end;
      end);
    try
      Writeln(Report.ToText.Trim);
      // What Lucía answered in the cases that failed
      for EvalCase in Report.Results do
        if not EvalCase.Passed then
          Writeln('  ', EvalCase.CaseName, ' answered: ', AdjustLineBreaks(EvalCase.Actual.Trim).Replace(sLineBreak, ' '));
      Result := Report.AllPassed;
    finally
      Report.Free;
    end;
  finally
    Lucia.Free;
    Runner.Judge := nil;
    Judge.Free;
    Runner.Free;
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

var
  Shop: TShop;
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

  Shop := TShop.Create;
  try
    try
      if not HasFlag('--evals-only') then
        GuardrailsBlock(Shop);
      // Exit code: 0 if every eval passes (useful in a script before publishing)
      if EvalsBlock then
        ExitCode := 0
      else
        ExitCode := 1;
    except
      on E: Exception do
      begin
        Writeln('ERROR: ', E.ClassName, ': ', E.Message);
        ExitCode := 2;
      end;
    end;
  finally
    Shop.Free;
  end;
end.
