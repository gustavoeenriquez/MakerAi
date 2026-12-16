program EnrutadorLadera;

// =============================================================================
// DEMO 105 - Routing each message to the right agent with Jev
// =============================================================================
// Customers write to Café La Ladera about orders, complaints, wholesale
// purchases and questions about the coffees. Before spending a language model
// we have to decide who handles each message. Jev (TypeSafe AI) does not
// generate text: it answers typed questions with calibrated probabilities, in
// milliseconds and for a fraction of the cost.
//
//   Reception (TAiJevRouterTool) --(lmConditional)--> Orders
//                                                  -> Complaints
//                                                  -> Wholesale
//                                                  -> Menu
//                                                  -> Person  (other topics)
//                                --(NextNo)--------> Person  (low confidence)
//
//   - Routes  : one route per agent, described the way you would explain it
//               to a receptionist. Jev picks one, with its confidence.
//   - Flags   : yes/no questions in the SAME call (here, whether it is urgent).
//   - MinConfidence: below it, the message goes to a person.
//   - Usage   : requests, tokens and cost of Jev.
//
// The agents are simple nodes so only the decision is shown; in the shop each
// one would be a TLLMNode like the one in demo 102.
//
// Requires TYPESAFE_API_KEY (does not use OpenAI). Fictitious company and customers.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.Diagnostics,
  System.Generics.Collections,
  uMakerAi.Jev,
  uMakerAi.Agents,
  uMakerAi.Agents.Tools.JevRouter;

const
  MESSAGES: array [0 .. 4] of string = (
    'Has my order 1047 shipped yet? I need it by Saturday.',
    'My coffee arrived ground and I ordered whole bean. Terrible!',
    'We are a hotel and we want 20 kilos a month. What price can you give us?',
    'Which one is less acidic, the Huila Reserve or the Sierra Nevada?',
    'I would like to propose a partnership to the owner to export to Japan.');

  // key=description: what Jev reads to decide
  ROUTES: array [0 .. 4] of string = (
    'Orders=Status, shipping or delivery of an order already placed',
    'Complaints=A product or a delivery went wrong and the customer is complaining',
    'Wholesale=Large purchases by the kilo for hotels, restaurants or offices',
    'Menu=Questions about the shop''s coffees: flavor, acidity, brewing, price per bag',
    'Person=Other topics for the owner: partnerships, suppliers, press, jobs');

type
  TReception = class
  public
    procedure Handle(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Finish(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
  end;

procedure TReception.Handle(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string;
  var Output: string);
begin
  Output := 'handled by ' + Node.Name;
end;

procedure TReception.Finish(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string;
  var Output: string);
begin
  Output := Input;
end;

function Key(const AOption: string): string;
begin
  Result := AOption.Substring(0, AOption.IndexOf('='));
end;

function Description(const AOption: string): string;
begin
  Result := AOption.Substring(AOption.IndexOf('=') + 1);
end;

var
  Reception: TReception;
  Graph: TAIAgentManager;
  Router: TAiJevRouterTool;
  Targets: TDictionary<string, string>;
  R, Msg: string;
  Clock: TStopwatch;
  Usage: TAiJevUsage;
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
  if GetEnvironmentVariable('TYPESAFE_API_KEY') = '' then
  begin
    Writeln('The TYPESAFE_API_KEY environment variable is missing (https://console.typesafe.ai/keys).');
    ExitCode := 1;
    Exit;
  end;

  Reception := TReception.Create;
  Graph := TAIAgentManager.Create(nil);
  try
    try
      Graph.AddNode('Reception', nil)
        .AddNode('End', Reception.Finish);
      for R in ROUTES do
        Graph.AddNode(Key(R), Reception.Handle);

      // Reception is done by Jev: one call picks the route and answers the flags
      Router := TAiJevRouterTool.Create(Graph);
      for R in ROUTES do
        Router.AddRoute(Key(R), Description(R));
      Router.AddFlag('urgent', 'Does the customer need an urgent answer?');
      Router.InputField := 'query';   // name of the input in Jev's state; the questions quote it
      Router.Instructions := 'Which Café La Ladera agent should handle `query`?';
      Router.MinConfidence := 0.6;   // below this, a person handles it
      Graph.FindNode('Reception').Tool := Router;

      // Chosen route -> node; no confident route -> NextNo (Person)
      Targets := TDictionary<string, string>.Create;
      try
        for R in ROUTES do
          Targets.Add(Key(R), Key(R));
        Graph.AddConditionalEdge('Reception', 'Router', Targets);
      finally
        Targets.Free;
      end;
      Graph.FindNode('Reception').Next.NextNo := Graph.FindNode('Person');
      for R in ROUTES do
        Graph.AddEdge(Key(R), 'End');
      Graph.SetEntryPoint('Reception')
        .SetFinishPoint('End');

      for Msg in MESSAGES do
      begin
        Clock := TStopwatch.StartNew;
        // Run with a seed: every message starts with a clean blackboard
        Graph.Run(Msg, procedure(B: TAIBlackboard) begin end);
        while Graph.Busy do
          CheckSynchronize(20);
        CheckSynchronize;
        Clock.Stop;

        Writeln('Customer: ', Msg);
        Writeln(Format('  -> %s   (confidence %s, urgent %s, %d ms)', [Graph.EndNode.Output.Replace('handled by ', ''),
          Graph.Blackboard.GetString('Reception.jev.confidence'),
          Graph.Blackboard.GetString('Reception.jev.urgent'), Clock.ElapsedMilliseconds]));
        Writeln('     alternatives: ', Graph.Blackboard.GetString('Reception.jev.top'));
        if Graph.Blackboard.GetString('Reception.jev.error') <> '' then
          Writeln('     error: ', Graph.Blackboard.GetString('Reception.jev.error'));
        Writeln;
      end;

      Usage := Router.Usage;
      Writeln(Format('Jev: %d calls, %d input tokens, US$ %.6f in total.',
        [Usage.Requests, Usage.InputTokens, Usage.CostUSD], TFormatSettings.Invariant));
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
    Reception.Free;
  end;
end.
