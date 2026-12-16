program AgentGraphLadera;

// =============================================================================
// DEMO 098 - Orchestration: a Café La Ladera order as an agent graph
// =============================================================================
// An order goes through several steps. Some can run in parallel, others decide
// the path. Everything is built with the fluent API of TAIAgentManager:
//
//   Receive --+--> Inventory --+
//             +--> Quote ------+--> Consolidate (jmAll: waits for the 3 branches)
//             +--> Shipping ---+          |
//                                         | lmExpression: 'missing > 0'
//                         +---------------+---------------+
//                         v                               v (fallback, NextNo)
//                      Notify                         Dispatch
//                         |                    lmConditional (next_route)
//                         |                  'local' /            \ 'national'
//                         |                 Courier               Carrier
//                         +-----------------+----------------------+
//                                           v
//                                  Writer (TLLMNode, jmAny)
//
//   - Fanout    : several AddEdge from the same node = parallel branches.
//   - Join      : SetJoinMode(jmAll) waits for every branch.
//   - Blackboard: the graph's shared memory (missing, total, zone...).
//   - Expression: AddExpressionEdge is evaluated against the blackboard;
//                 AddFallbackEdge is the path when none matches.
//   - Conditional: AddConditionalEdge picks the branch by the value of 'next_route'.
//   - TLLMNode  : the last node is an LLM that writes the message to the customer
//                 (without OPENAI_API_KEY, or with --no-llm, the code writes it).
//   - --otel    : exports the traces (OpenTelemetry, OTLP/HTTP) to localhost:4318.
//
// Fictitious company, products and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  System.StrUtils,
  System.Generics.Collections,
  uMakerAi.Agents,
  uMakerAi.Agents.Node.LLM,
  uMakerAi.Chat.Initializations,   // drivers for the TLLMNode
  uMakerAi.Telemetry;

type
  TProduct = record
    Name: string;
    Price, Stock: Integer;
  end;

const
  CATALOG: array [0 .. 3] of TProduct = (
    (Name: 'Huila Reserve'; Price: 38000; Stock: 24),
    (Name: 'Nariño Altura'; Price: 42000; Stock: 10),
    (Name: 'Sierra Nevada Organic'; Price: 36000; Stock: 0),
    (Name: 'Smooth Decaf'; Price: 34000; Stock: 15));

  // "quantity product, quantity product | city"
  ORDERS: array [0 .. 2] of string = (
    '2 Huila Reserve, 1 Nariño Altura | Pitalito',
    '3 Smooth Decaf | Bogotá',
    '1 Sierra Nevada Organic, 1 Huila Reserve | Medellín');

  LOCAL_CITY = 'Pitalito';

type
  TOrder = class
  private
    FLock: TCriticalSection;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Log(const S: string);
    // Graph nodes
    procedure Receive(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Inventory(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Quote(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Shipping(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Consolidate(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Notify(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure DispatchOrder(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Courier(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Carrier(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure WriteWithoutLLM(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
  end;

constructor TOrder.Create;
begin
  inherited;
  FLock := TCriticalSection.Create;
end;

destructor TOrder.Destroy;
begin
  FLock.Free;
  inherited;
end;

procedure TOrder.Log(const S: string);
begin
  // The branches run on pool threads: the console is guarded by a lock
  FLock.Enter;
  try
    Writeln(S);
  finally
    FLock.Leave;
  end;
end;

function FindProduct(const AName: string; out P: TProduct): Boolean;
var
  X: TProduct;
begin
  for X in CATALOG do
    if SameText(X.Name, AName) then
    begin
      P := X;
      Exit(True);
    end;
  Result := False;
end;

function Cop(AValue: Integer): string;
begin
  // English thousands separator: 38,000 COP
  Result := FormatFloat('#,##0', AValue, TFormatSettings.Invariant) + ' COP';
end;

procedure TOrder.Receive(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Parts: TArray<string>;
begin
  // Splits products and city, and leaves them on the blackboard for every branch
  Parts := Input.Split(['|']);
  Node.Graph.Blackboard.SetString('items', Parts[0].Trim);
  Node.Graph.Blackboard.SetString('city', Parts[1].Trim);
  Log('  [Receive] products: ' + Parts[0].Trim + '  city: ' + Parts[1].Trim);
  Output := Input;
end;

procedure TOrder.Inventory(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Item, Name, MissingNames: string;
  Qty, Missing: Integer;
  P: TProduct;
begin
  Missing := 0;
  MissingNames := '';
  for Item in Node.Graph.Blackboard.GetString('items').Split([',']) do
  begin
    Qty := StrToIntDef(Item.Trim.Split([' '])[0], 0);
    Name := Item.Trim.Substring(Item.Trim.IndexOf(' ') + 1);
    if not FindProduct(Name, P) or (P.Stock < Qty) then
    begin
      Inc(Missing);
      MissingNames := MissingNames + IfThen(MissingNames <> '', ', ') + Name;
    end;
  end;
  Node.Graph.Blackboard.SetInteger('missing', Missing);
  Node.Graph.Blackboard.SetString('out_of_stock', MissingNames);
  Log(Format('  [Inventory] missing: %d %s', [Missing, MissingNames]));
  Output := 'missing=' + IntToStr(Missing);
end;

procedure TOrder.Quote(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Item, Name: string;
  Subtotal: Integer;
  P: TProduct;
begin
  Subtotal := 0;
  for Item in Node.Graph.Blackboard.GetString('items').Split([',']) do
  begin
    Name := Item.Trim.Substring(Item.Trim.IndexOf(' ') + 1);
    if FindProduct(Name, P) then
      Inc(Subtotal, StrToIntDef(Item.Trim.Split([' '])[0], 0) * P.Price);
  end;
  Node.Graph.Blackboard.SetInteger('subtotal', Subtotal);
  Log('  [Quote] subtotal: ' + Cop(Subtotal));
  Output := 'subtotal=' + IntToStr(Subtotal);
end;

procedure TOrder.Shipping(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Cost: Integer;
begin
  if SameText(Node.Graph.Blackboard.GetString('city'), LOCAL_CITY) then
    Cost := 5000
  else
    Cost := 15000;
  Node.Graph.Blackboard.SetInteger('shipping', Cost);
  Log('  [Shipping] cost: ' + Cop(Cost));
  Output := 'shipping=' + IntToStr(Cost);
end;

procedure TOrder.Consolidate(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  BB: TAIBlackboard;
  Total: Integer;
begin
  // jmAll: it gets here only once, when the three branches are done
  BB := Node.Graph.Blackboard;
  Total := BB.GetInteger('subtotal') + BB.GetInteger('shipping');
  BB.SetInteger('total', Total);
  Log(Format('  [Consolidate] total %s, missing %d', [Cop(Total), BB.GetInteger('missing')]));
  Output := Input;
end;

procedure TOrder.Notify(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
begin
  Log('  [Notify] not dispatched: out of ' + Node.Graph.Blackboard.GetString('out_of_stock'));
  Output := Format('Order on hold. Out-of-stock products: %s. Order: %s. City: %s.',
    [Node.Graph.Blackboard.GetString('out_of_stock'), Node.Graph.Blackboard.GetString('items'),
     Node.Graph.Blackboard.GetString('city')]);
end;

procedure TOrder.DispatchOrder(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Zone: string;
begin
  // The conditional link of this node reads 'next_route' (its default ConditionalKey)
  if SameText(Node.Graph.Blackboard.GetString('city'), LOCAL_CITY) then
    Zone := 'local'
  else
    Zone := 'national';
  Node.Graph.Blackboard.SetString('next_route', Zone);
  Log('  [Dispatch] zone: ' + Zone);
  Output := Input;
end;

procedure TOrder.Courier(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
begin
  Log('  [Courier] delivery today in ' + Node.Graph.Blackboard.GetString('city'));
  Output := Format('Order confirmed: %s. Total %s including shipping. Delivery today by courier in %s.',
    [Node.Graph.Blackboard.GetString('items'), Cop(Node.Graph.Blackboard.GetInteger('total')),
     Node.Graph.Blackboard.GetString('city')]);
end;

procedure TOrder.Carrier(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string;
  var Output: string);
begin
  Log('  [Carrier] national waybill to ' + Node.Graph.Blackboard.GetString('city'));
  Output := Format('Order confirmed: %s. Total %s including shipping. Ships by carrier to %s, arrives in 2 to 3 days.',
    [Node.Graph.Blackboard.GetString('items'), Cop(Node.Graph.Blackboard.GetInteger('total')),
     Node.Graph.Blackboard.GetString('city')]);
end;

procedure TOrder.WriteWithoutLLM(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string;
  var Output: string);
begin
  Output := 'Hi, this is Café La Ladera. ' + Input;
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

procedure WaitFor(AGraph: TAIAgentManager);
begin
  // The branches run on the thread pool; the console handles what is synchronized
  while AGraph.Busy do
    CheckSynchronize(50);
  CheckSynchronize;
end;

var
  Order: TOrder;
  Graph: TAIAgentManager;
  Writer: TLLMNode;
  Routes: TDictionary<string, string>;
  OrderText, Answer: string;
  WithLLM: Boolean;
  Telemetry: TAiTelemetry;
var
  OutBuf: array [0 .. 0] of Byte;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  // Output to a pipe (recordings, logs): the RTL gathers it in 128-byte blocks and
  // the streaming would show up all at once. With a 1-byte buffer every character
  // goes out as it is written (on a real console it was already flushed on each Write).
  SetTextBuf(Output, OutBuf, 1);
  WithLLM := not HasFlag('--no-llm') and (GetEnvironmentVariable('OPENAI_API_KEY') <> '');
  // With --otel every order leaves a trace: the graph, each node and the model call
  Telemetry := nil;
  if HasFlag('--otel') then
  begin
    Telemetry := TAiTelemetry.Create(nil);
    Telemetry.ServiceName := 'LaderaOrder';
    Telemetry.Enabled := True;
    Writeln('[otel] Exporting traces to ', Telemetry.Endpoint);
  end;
  Order := TOrder.Create;
  Graph := TAIAgentManager.Create(nil);
  Routes := TDictionary<string, string>.Create;
  try
    try
      Graph.Name := 'LaderaOrder';

      // --- Nodes ---------------------------------------------------------------
      Graph.AddNode('Receive', Order.Receive)
        .AddNode('Inventory', Order.Inventory)
        .AddNode('Quote', Order.Quote)
        .AddNode('Shipping', Order.Shipping)
        .AddNode('Consolidate', Order.Consolidate)
        .AddNode('Notify', Order.Notify)
        .AddNode('Dispatch', Order.DispatchOrder)
        .AddNode('Courier', Order.Courier)
        .AddNode('Carrier', Order.Carrier);

      // The last node: an LLM that writes the message to the customer
      if WithLLM then
      begin
        Writer := TLLMNode.Create(Graph);
        Writer.Name := 'Writer';
        Writer.DriverName := 'OpenAi';
        Writer.ApiKey := '@OPENAI_API_KEY';
        Writer.SystemPrompt :=
          'You are Lucía, from Café La Ladera. Turn the order status into a WhatsApp message ' +
          'for the customer: warm, in English, 3 lines at most, without making up any data.';
        Graph.AddNode(Writer);
      end
      else
        Graph.AddNode('Writer', Order.WriteWithoutLLM);

      // --- Edges ---------------------------------------------------------------
      // Fanout: three AddEdge from Receive = three parallel branches
      Graph.AddEdge('Receive', 'Inventory')
        .AddEdge('Receive', 'Quote')
        .AddEdge('Receive', 'Shipping')
        // Join: the three branches arrive at Consolidate, which waits for all of them
        .AddEdge('Inventory', 'Consolidate')
        .AddEdge('Quote', 'Consolidate')
        .AddEdge('Shipping', 'Consolidate')
        .SetJoinMode('Consolidate', jmAll)
        // Expression against the blackboard, with a default path
        .AddExpressionEdge('Consolidate', 'Notify', 'missing > 0')
        .AddFallbackEdge('Consolidate', 'Dispatch');

      // Conditional: the value of 'next_route' picks the branch
      Routes.Add('local', 'Courier');
      Routes.Add('national', 'Carrier');
      Graph.AddConditionalEdge('Dispatch', 'ByZone', Routes);

      // Every ending arrives at the Writer; it runs on the first arrival
      Graph.AddEdge('Notify', 'Writer')
        .AddEdge('Courier', 'Writer')
        .AddEdge('Carrier', 'Writer')
        .SetJoinMode('Writer', jmAny)
        .SetEntryPoint('Receive')
        .SetFinishPoint('Writer');

      Writeln('Writer: ', IfThen(WithLLM, 'TLLMNode (OpenAI)', 'code (no LLM)'));
      Writeln;

      for OrderText in ORDERS do
      begin
        Writeln('==== Order: ', OrderText, ' ', StringOfChar('=', 20));
        // Clean run: blackboard and node state reset for every order
        Graph.Run(OrderText, nil);
        WaitFor(Graph);
        Answer := Graph.FindNode('Writer').Output;
        Writeln('  >> ', AdjustLineBreaks(Answer.Trim).Replace(sLineBreak, sLineBreak + '     '));
        Writeln;
      end;
    except
      on E: Exception do
        Writeln(E.ClassName, ': ', E.Message);
    end;
  finally
    Routes.Free;
    Graph.Free;
    Order.Free;
    Telemetry.Free;   // exports the pending spans
  end;
end.
