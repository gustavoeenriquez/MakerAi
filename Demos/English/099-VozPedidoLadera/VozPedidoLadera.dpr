program VozPedidoLadera;

// =============================================================================
// DEMO 099 - The summit: a voice that delegates to a federated graph
// =============================================================================
// A customer calls Cafe La Ladera and orders coffee by speaking. What happens:
//
//   voice (GPT-Live)
//     -> DelegateChat: a chat with the 'ladera_orders' tool
//          -> TAiA2AAgentTool: calls the ORDERS AGENT over A2A
//               graph: Receive -> [Inventory || Quote] -> Consolidate
//                        Inventory is a FEDERATED node: TAiA2ARemoteAgentTool
//                        asks the WAREHOUSE AGENT (another graph) over A2A
//               Consolidate -> 'shortages > 0' ? Notify : Confirm -> Respond
//     <- the answer comes back along the same chain and the voice speaks it
//
// Three agents, two delegation protocols (DelegateChat and A2A) and a graph
// that delegates a node to another graph. In a single process for the demo; in
// real life Warehouse and Orders run on other servers (only the URL changes).
//
// Usage:
//   VozPedidoLadera.exe                       microphone and speakers (Enter to quit)
//   VozPedidoLadera.exe --audio order.pcm     voice from a PCM16 24 kHz mono file
//                                             (test without a microphone; no audio playback)
//   ... --output call.pcm                     saves both voices (customer and Lucia) to a PCM16
//                                             24 kHz mono file, aligned with the run's clock
//   VozPedidoLadera.exe --text "I want 2 bags of Huila Reserve for Pitalito"
//                                             no voice: the delegated chat directly
//
// Requires OPENAI_API_KEY. Fictional company, products and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  System.StrUtils,
  System.IOUtils,
  System.Diagnostics,
  System.Math,
  uMakerAi.Agents,
  uMakerAi.A2A.Server,
  uMakerAi.A2A.Client,
  uMakerAi.Tools.Functions,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations,   // registers every driver
  uMakerAi.Realtime,
  uMakerAi.Realtime.OpenAI.Live,
  uMakerAi.Utils.AudioCapture,
  uMakerAi.Utils.AudioPlayback;

const
  WAREHOUSE_PORT = 8301;
  ORDERS_PORT = 8302;
  LOCAL_CITY = 'Pitalito';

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

type
  // Nodes of both graphs and voice events (events are "of object")
  TLadera = class
  private
    FLock: TCriticalSection;
  public
    LastAnswer: string;
    TextCount: Integer;       // complete assistant texts received
    Delegations: Integer;
    SessionReady, Closed: Boolean;
    Clock: TStopwatch;
    OutFile: TFileStream;     // --output: the voices, for a video or a review
    Mix: TArray<Integer>;     // both voices added together, in 24 kHz samples
    VoiceEnd: array [Boolean] of Int64;   // where each voice's recording ends (True = Lucia)
    procedure RecordAudio(const AData: TBytes; ALucia: Boolean);
    constructor Create;
    destructor Destroy; override;
    procedure Log(const S: string);
    // Warehouse agent
    procedure Check(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    // Orders agent
    procedure Receive(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Quote(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Consolidate(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Notify(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Confirm(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    procedure Respond(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
    // Voice
    procedure VoiceReady(Sender: TObject);
    procedure VoiceUser(Sender: TObject; const Transcript, ItemId: string);
    procedure VoiceAssistant(Sender: TObject; const AText: string);
    procedure VoiceDelegation(Sender: TObject; const DelegationId, Context: string);
    procedure VoiceError(Sender: TObject; const ErrorMsg, ErrorCode: string);
    procedure VoiceClosed(Sender: TObject; const Reason: string; Seconds: Double);
    procedure VoiceAudio(Sender: TObject; const AData: TBytes);
  end;

var
  Player: TAiAudioPlayer;
  Live: TAiOpenAiLiveChat;
  Inv: TFormatSettings;   // English number format in the log (1.2s, 38,000 COP)

constructor TLadera.Create;
begin
  inherited;
  FLock := TCriticalSection.Create;
  Clock := TStopwatch.StartNew;
end;

destructor TLadera.Destroy;
var
  Pcm: TBytes;
  I: Integer;
begin
  if OutFile <> nil then
  begin
    SetLength(Pcm, Length(Mix) * 2);
    for I := 0 to High(Mix) do
      PSmallInt(@Pcm[I * 2])^ := EnsureRange(Mix[I], -32768, 32767);
    if Length(Pcm) > 0 then
      OutFile.WriteBuffer(Pcm[0], Length(Pcm));
    OutFile.Free;
  end;
  FLock.Free;
  inherited;
end;

// Adds a voice to the mix where it sounds in the run's timeline. Each voice
// keeps its own position: the customer speaks continuously from her first chunk
// and Lucia sounds when it arrives or when the previous audio ends, like a speaker
// (her voice arrives faster than real time). GPT-Live sends silent audio while it
// listens: with a single position for both voices, those chunks split the
// customer's voice.
procedure TLadera.RecordAudio(const AData: TBytes; ALucia: Boolean);
var
  Start: Int64;
  I, N: Integer;
begin
  if (OutFile = nil) or (Length(AData) = 0) then
    Exit;
  Start := VoiceEnd[ALucia];
  if ALucia or (Start = 0) then
    Start := Max(Start, Clock.ElapsedMilliseconds * 24);
  N := Length(AData) div 2;
  if Start + N > Length(Mix) then
    SetLength(Mix, Start + N);   // the new part stays at zero (silence)
  for I := 0 to N - 1 do
    Inc(Mix[Start + I], PSmallInt(@AData[I * 2])^);
  VoiceEnd[ALucia] := Start + N;
end;

procedure TLadera.Log(const S: string);
begin
  // The agents run on A2A server threads: the console is locked
  FLock.Enter;
  try
    Writeln(Format('%5.1fs  %s', [Clock.ElapsedMilliseconds / 1000, S], Inv));
  finally
    FLock.Leave;
  end;
end;

function Pesos(AValue: Integer): string;
begin
  Result := FormatFloat('#,##0', AValue, Inv) + ' COP';
end;

function FindProduct(const AName: string; out P: TProduct): Boolean;
var
  X: TProduct;
begin
  for X in CATALOG do
    if SameText(X.Name, AName.Trim) then
    begin
      P := X;
      Exit(True);
    end;
  Result := False;
end;

// "2 Huila Reserve" -> quantity and name
procedure SplitItem(const AItem: string; out AQty: Integer; out AName: string);
var
  S: string;
begin
  S := AItem.Trim;
  AQty := StrToIntDef(S.Split([' '])[0], 1);
  AName := S.Substring(S.IndexOf(' ') + 1).Trim;
end;

{ ---- Warehouse agent: says what is in stock and what is not ------------------ }

procedure TLadera.Check(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Item, Name, OutOfStock: string;
  Qty: Integer;
  P: TProduct;
begin
  Log('        [Warehouse] query over A2A: ' + Input);
  OutOfStock := '';
  for Item in Input.Split([',']) do
  begin
    SplitItem(Item, Qty, Name);
    if not FindProduct(Name, P) or (P.Stock < Qty) then
      OutOfStock := OutOfStock + IfThen(OutOfStock <> '', ', ') + Name;
  end;
  if OutOfStock = '' then
    Output := 'AVAILABLE'
  else
    Output := 'OUT OF STOCK: ' + OutOfStock;
end;

{ ---- Orders agent --------------------------------------------------------------- }

procedure TLadera.Receive(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Parts: TArray<string>;
begin
  // Format the tool asks for: "quantity product, ... | city"
  Log('      [Orders] order received over A2A: ' + Input);
  Parts := Input.Split(['|']);
  Node.Graph.Blackboard.SetString('items', Parts[0].Trim);
  if Length(Parts) > 1 then
    Node.Graph.Blackboard.SetString('city', Parts[1].Trim)
  else
    Node.Graph.Blackboard.SetString('city', LOCAL_CITY);
  // Both branches get the products; Inventory sends them to the Warehouse
  Output := Parts[0].Trim;
end;

procedure TLadera.Quote(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  Item, Name: string;
  Qty, Subtotal: Integer;
  P: TProduct;
begin
  Subtotal := 0;
  for Item in Node.Graph.Blackboard.GetString('items').Split([',']) do
  begin
    SplitItem(Item, Qty, Name);
    if FindProduct(Name, P) then
      Inc(Subtotal, Qty * P.Price);
  end;
  if SameText(Node.Graph.Blackboard.GetString('city'), LOCAL_CITY) then
    Node.Graph.Blackboard.SetInteger('shipping', 5000)
  else
    Node.Graph.Blackboard.SetInteger('shipping', 15000);
  Node.Graph.Blackboard.SetInteger('subtotal', Subtotal);
  Output := 'subtotal=' + IntToStr(Subtotal);
end;

procedure TLadera.Consolidate(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  BB: TAIBlackboard;
  Warehouse: string;
begin
  // jmAll: Inventory (the Warehouse, over A2A) and Quote have finished
  BB := Node.Graph.Blackboard;
  Warehouse := Node.Graph.FindNode('Inventory').Output;
  if Warehouse.Contains('OUT OF STOCK') then
  begin
    BB.SetInteger('shortages', 1);
    BB.SetString('out_of_stock', Warehouse.Substring(Warehouse.IndexOf(':') + 1).Trim);
  end
  else
    BB.SetInteger('shortages', 0);
  BB.SetInteger('total', BB.GetInteger('subtotal') + BB.GetInteger('shipping'));
  Log(Format('      [Orders] warehouse: %s; total %s', [Warehouse, Pesos(BB.GetInteger('total'))]));
  Output := Input;
end;

procedure TLadera.Notify(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
begin
  Output := Format('CANNOT SHIP: out of stock %s. Available: Huila Reserve, Nariño Altura, ' +
    'Smooth Decaf.', [Node.Graph.Blackboard.GetString('out_of_stock')]);
end;

procedure TLadera.Confirm(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
var
  BB: TAIBlackboard;
begin
  BB := Node.Graph.Blackboard;
  Output := Format('ORDER CONFIRMED: %s. Subtotal %s, shipping %s, total %s. Delivery in %s %s.',
    [BB.GetString('items'), Pesos(BB.GetInteger('subtotal')), Pesos(BB.GetInteger('shipping')),
     Pesos(BB.GetInteger('total')), BB.GetString('city'),
     IfThen(SameText(BB.GetString('city'), LOCAL_CITY), 'today by courier', 'in 2 to 3 days')]);
end;

procedure TLadera.Respond(Node, BeforeNode: TAIAgentsNode; Link: TAIAgentsLink; Input: string; var Output: string);
begin
  Output := Input;
  Log('      [Orders] answer: ' + Output);
end;

{ ---- Voice events ------------------------------------------------------------------ }

procedure TLadera.VoiceReady(Sender: TObject);
begin
  SessionReady := True;
  Log('[voice] session ready');
end;

procedure TLadera.VoiceUser(Sender: TObject; const Transcript, ItemId: string);
begin
  Log('[voice] customer: ' + Transcript.Trim);
end;

procedure TLadera.VoiceAssistant(Sender: TObject; const AText: string);
begin
  LastAnswer := AText.Trim;
  Inc(TextCount);
  Log('[voice] Lucía: ' + LastAnswer);
end;

procedure TLadera.VoiceDelegation(Sender: TObject; const DelegationId, Context: string);
begin
  Inc(Delegations);
  Log('  [delegation] to the chat with the ladera_orders tool');
end;

procedure TLadera.VoiceError(Sender: TObject; const ErrorMsg, ErrorCode: string);
begin
  Log('[voice] ERROR ' + ErrorCode + ': ' + ErrorMsg);
end;

procedure TLadera.VoiceClosed(Sender: TObject; const Reason: string; Seconds: Double);
begin
  Closed := True;
  Log(Format('[voice] session closed (%s, %.0f s of audio)', [Reason, Seconds], Inv));
end;

procedure TLadera.VoiceAudio(Sender: TObject; const AData: TBytes);
begin
  // Lucia's voice, to the speakers (not played in the file test)
  RecordAudio(AData, True);
  if Player.Active then
    Player.PlayPCM16(AData, Live.TargetSampleRate, 1);
end;

{ ---- Utilities ------------------------------------------------------------------- }

function ArgValue(const AName, ADefault: string): string;
var
  I: Integer;
begin
  Result := ADefault;
  for I := 1 to ParamCount - 1 do
    if SameText(ParamStr(I), AName) then
      Exit(ParamStr(I + 1));
end;

// Waits while serving what the components queue for the main thread
procedure Pump(AMs: Integer);
var
  T: TStopwatch;
begin
  T := TStopwatch.StartNew;
  while T.ElapsedMilliseconds < AMs do
    CheckSynchronize(20);
end;

// The microphone: a thread reads Enter while the main one serves the voice
var
  QuitByEnter: Boolean;

procedure WaitForEnter;
begin
  TThread.CreateAnonymousThread(
    procedure
    begin
      Readln;
      QuitByEnter := True;
    end).Start;
  while not QuitByEnter do
    CheckSynchronize(20);
end;

// Feeds the session with a PCM16 24 kHz mono file, in real time
procedure SpeakFromFile(ALadera: TLadera; const AFileName: string);
const
  BLOCK = 4800;   // 100 ms at 24 kHz, 16 bits
var
  Data, Chunk, Silence: TBytes;
  Pos, Waited, Texts: Integer;
  T: TStopwatch;
begin
  Data := TFile.ReadAllBytes(AFileName);
  if AFileName.EndsWith('.wav', True) then
    Data := Copy(Data, 44, MaxInt);   // standard WAV header
  ALadera.Log(Format('[voice] sending %s (%.1f s of audio)', [ExtractFileName(AFileName), Length(Data) / 48000], Inv));
  Pos := 0;
  while Pos < Length(Data) do
  begin
    Chunk := Copy(Data, Pos, BLOCK);
    Live.SendAudioChunk(Chunk);
    ALadera.RecordAudio(Chunk, False);   // the customer's voice, at its time
    Inc(Pos, BLOCK);
    Pump(100);
  end;
  // Silence so the server VAD closes the turn
  SetLength(Silence, BLOCK);
  FillChar(Silence[0], BLOCK, 0);
  for Waited := 1 to 15 do
  begin
    Live.SendAudioChunk(Silence);
    Pump(100);
  end;
  // Waits for the final answer: after delegating, 10 s without new assistant
  // text (each text restarts the count, so her sentence is not cut off)
  T := TStopwatch.StartNew;
  Waited := 0;
  Texts := ALadera.TextCount;
  while T.ElapsedMilliseconds < 90000 do
  begin
    Live.SendAudioChunk(Silence);   // the session keeps "hearing" silence
    Pump(100);
    if ALadera.TextCount <> Texts then
    begin
      Texts := ALadera.TextCount;
      Waited := 0;
    end
    else if (ALadera.Delegations > 0) and (ALadera.TextCount > 0) then
    begin
      Inc(Waited);
      if Waited > 100 then
        Break;
    end;
  end;
end;

var
  Ladera: TLadera;
  Warehouse, Orders: TAIAgentManager;
  SrvWarehouse, SrvOrders: TAiA2AServer;
  Federated: TAiA2ARemoteAgentTool;
  Funcs: TAiFunctions;
  OrdersTool: TAiA2AAgentTool;
  Chat: TAiChatConnection;
  Capture: TAiAudioCapture;
  TextArg, AudioArg: string;
var
  OutBuf: array [0 .. 0] of Byte;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  // Output to a pipe (recordings, logs): the RTL gathers it in 128-byte blocks and
  // streaming would show up all at once. With a 1-byte buffer every character goes
  // out as it is written (in a real console it was already flushed on every Write).
  SetTextBuf(Output, OutBuf, 1);
  Inv := TFormatSettings.Invariant;
  if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
  begin
    Writeln('The OPENAI_API_KEY variable is missing.');
    ExitCode := 1;
    Exit;
  end;
  TextArg := ArgValue('--text', '');
  AudioArg := ArgValue('--audio', '');

  Ladera := TLadera.Create;
  if ArgValue('--output', '') <> '' then
    Ladera.OutFile := TFileStream.Create(ArgValue('--output', ''), fmCreate);
  Warehouse := TAIAgentManager.Create(nil);
  Orders := TAIAgentManager.Create(nil);
  SrvWarehouse := TAiA2AServer.Create(nil);
  SrvOrders := TAiA2AServer.Create(nil);
  Funcs := TAiFunctions.Create(nil);
  OrdersTool := TAiA2AAgentTool.Create(nil);
  Chat := TAiChatConnection.Create(nil);
  Live := TAiOpenAiLiveChat.Create(nil);
  Capture := TAiAudioCapture.Create(nil);
  Player := TAiAudioPlayer.Create(nil);
  try
    try
      // --- 1. Warehouse agent: a one-node graph, published over A2A --------------
      Warehouse.Name := 'WarehouseAgent';
      Warehouse.AddNode('Check', Ladera.Check).SetEntryPoint('Check').SetFinishPoint('Check');
      SrvWarehouse.AgentManager := Warehouse;
      SrvWarehouse.AgentName := 'Café La Ladera Warehouse';
      SrvWarehouse.AgentDescription := 'Stock of each coffee';
      SrvWarehouse.Port := WAREHOUSE_PORT;
      SrvWarehouse.Active := True;

      // --- 2. Orders agent: its Inventory node is the Warehouse (federation) -----
      Orders.Name := 'OrdersAgent';
      Orders.AddNode('Receive', Ladera.Receive)
        .AddNode('Inventory', nil)
        .AddNode('Quote', Ladera.Quote)
        .AddNode('Consolidate', Ladera.Consolidate)
        .AddNode('Notify', Ladera.Notify)
        .AddNode('Confirm', Ladera.Confirm)
        .AddNode('Respond', Ladera.Respond);
      Federated := TAiA2ARemoteAgentTool.Create(Orders);
      Federated.AgentUrl := Format('http://localhost:%d', [WAREHOUSE_PORT]);
      Orders.FindNode('Inventory').Tool := Federated;   // the node is run by another agent
      Orders.AddEdge('Receive', 'Inventory').AddEdge('Receive', 'Quote')
        .AddEdge('Inventory', 'Consolidate').AddEdge('Quote', 'Consolidate')
        .SetJoinMode('Consolidate', jmAll)
        .AddExpressionEdge('Consolidate', 'Notify', 'shortages > 0')
        .AddFallbackEdge('Consolidate', 'Confirm')
        .AddEdge('Notify', 'Respond').AddEdge('Confirm', 'Respond')
        .SetEntryPoint('Receive').SetFinishPoint('Respond');
      SrvOrders.AgentManager := Orders;
      SrvOrders.AgentName := 'Café La Ladera Orders';
      SrvOrders.AgentDescription := 'Checks stock, quotes and confirms coffee orders';
      SrvOrders.Port := ORDERS_PORT;
      SrvOrders.Active := True;
      Ladera.Log(Format('A2A agents: Warehouse on :%d, Orders on :%d', [WAREHOUSE_PORT, ORDERS_PORT]));

      // --- 3. The delegated chat: sees the Orders agent as a tool ---------------
      OrdersTool.AgentUrl := Format('http://localhost:%d', [ORDERS_PORT]);
      OrdersTool.ToolName := 'ladera_orders';
      OrdersTool.Description :=
        'Checks stock, quotes and confirms a coffee order. The query parameter uses the exact ' +
        'format "quantity product, quantity product | city", with the catalog names: ' +
        'Huila Reserve, Nariño Altura, Sierra Nevada Organic, Smooth Decaf. ' +
        'Example: "2 Huila Reserve, 1 Nariño Altura | Pitalito".';
      OrdersTool.Functions := Funcs;
      Chat.DriverName := 'OpenAi';
      Chat.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
      Chat.Params.Values['Asynchronous'] := 'False';
      Chat.AiFunctions := Funcs;
      Chat.Tool_Active := True;
      Chat.SystemPrompt.Text :=
        'You are the Café La Ladera order backend behind a voice assistant. For any order ' +
        'use the ladera_orders tool; if the city is missing, use Pitalito. Reply with the result, ' +
        'briefly, with no formatting or lists, in English: it will be spoken aloud.';

      if TextArg <> '' then
      begin
        // --- No voice: the chain chat -> Orders -> Warehouse -------------------------
        Ladera.Log('Customer (text): ' + TextArg);
        Ladera.Log('Lucía: ' + Chat.AddMessageAndRun(TextArg, 'user', []).Trim);
        Exit;
      end;

      // --- 4. The voice: GPT-Live delegates the reasoning to that chat ----------
      Live.Instructions :=
        'You are Lucía, from Café La Ladera, taking orders over the phone. Always speak in English, ' +
        'warm and brief. To take or confirm an order, delegate: the system checks stock and prices. ' +
        'Never make up prices.';
      Live.DelegateChat := Chat;
      Live.InputSampleRate := 24000;
      Live.OnSessionReady := Ladera.VoiceReady;
      Live.OnTranscriptCompleted := Ladera.VoiceUser;
      Live.OnAssistantText := Ladera.VoiceAssistant;
      Live.OnDelegation := Ladera.VoiceDelegation;
      Live.OnError := Ladera.VoiceError;
      Live.OnSessionClosed := Ladera.VoiceClosed;
      Live.OnAudioChunk := Ladera.VoiceAudio;
      Live.Connect;
      while not Ladera.SessionReady and not Ladera.Closed do
        CheckSynchronize(20);

      if AudioArg <> '' then
        SpeakFromFile(Ladera, AudioArg)
      else
      begin
        // Microphone -> session, and Lucia's voice -> speakers
        Player.Active := True;
        Capture.Source := asMicrophone;
        Capture.OutputSampleRate := 24000;
        Capture.OutputChannels := 1;
        Capture.RealtimeSTT := Live;
        Capture.Active := True;
        Ladera.Log('Speak whenever you like (use headphones). Enter to finish.');
        WaitForEnter;
        Capture.Active := False;
      end;
      Live.Disconnect;
      Pump(500);
    except
      on E: Exception do
        Ladera.Log(E.ClassName + ': ' + E.Message);
    end;
  finally
    Capture.Free;
    Live.Free;
    Player.Free;
    Chat.Free;
    OrdersTool.Free;
    Funcs.Free;
    SrvOrders.Active := False;
    SrvWarehouse.Active := False;
    SrvOrders.Free;
    SrvWarehouse.Free;
    Orders.Free;
    Warehouse.Free;
    Ladera.Free;
  end;
end.
