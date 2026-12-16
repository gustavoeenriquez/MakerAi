program ChatStreaming;

// =============================================================================
// DEMO 094 - Streaming, system prompt and history
// =============================================================================
// Three ideas every chat needs, with the virtual barista of Cafe La Ladera:
//
//   1. SYSTEM PROMPT : SystemPrompt sets who the assistant is, what it knows
//                      (the shop's menu) and which rules it follows.
//   2. STREAMING     : with Asynchronous=True the answer arrives in chunks
//                      through OnReceiveData; OnReceiveDataEnd signals the end.
//   3. HISTORY       : Messages keeps the conversation. That is why the model
//                      understands "and how much is that one?". NewChat forgets
//                      it; Messages.SaveToFile / LoadFromFile save it and
//                      bring it back.
//
// Usage:
//   ChatStreaming.exe                          OpenAI (@OPENAI_API_KEY)
//   ChatStreaming.exe --driver Claude          any registered driver
//   ChatStreaming.exe --driver Ollama --model gemma4
//   ChatStreaming.exe --no-streaming           same chat, complete answer
//   ChatStreaming.exe --interactive            free chat: /new /save
//                                              /load /history /exit
//
// Fictional company, products and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.StrUtils,
  System.Classes,
  System.SyncObjs,
  System.Diagnostics,
  System.JSON,
  System.Net.HttpClient,
  uMakerAi.Chat,
  uMakerAi.Chat.Messages,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations;   // registers every driver

const
  HISTORY_FILE = 'ladera_history.json';

  SYSTEM_PROMPT =
    'You are Lucía, the virtual barista of Café La Ladera, a Colombian specialty coffee shop.' + sLineBreak +
    'Menu (340 g bag): Huila Reserve 38,000 COP (panela (raw cane sugar), red berries); ' +
    'Nariño Altura 42,000 COP (citrus, caramel); Sierra Nevada Organic 36,000 COP ' +
    '(dark chocolate, walnut); Smooth Decaf 34,000 COP (smooth cacao).' + sLineBreak +
    'Rules: answer in English, warm and brief (4 lines at most), in plain text without Markdown. ' +
    'You only talk about coffee and the shop; if asked about anything else, kindly steer back to coffee. ' +
    'Do not make up products or prices that are not on the menu.';

type
  // Receives the chat events. MakerAI events are "of object":
  // they need a method of a class, not an anonymous method.
  TListener = class
  private
    FLock: TCriticalSection;
    FDone: TEvent;
    FError: string;
    FFirstChunk: Boolean;
    FClock: TStopwatch;
    FMsFirstChunk: Int64;
  public
    constructor Create;
    destructor Destroy; override;
    procedure OnChunk(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject; aRole, aText: string);
    procedure OnFinished(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject; aRole, aText: string);
    procedure OnFailed(Sender: TObject; const ErrorMsg: string; AException: Exception; const AResponse: IHTTPResponse);
    procedure Prepare;
    function Wait: Boolean;
    property Error: string read FError;
    property MsFirstChunk: Int64 read FMsFirstChunk;
  end;

var
  ConsoleLock: TCriticalSection;

procedure Log(const S: string = '');
begin
  ConsoleLock.Enter;
  try
    Writeln(S);
  finally
    ConsoleLock.Leave;
  end;
end;

{ TListener }

constructor TListener.Create;
begin
  inherited;
  FLock := TCriticalSection.Create;
  FDone := TEvent.Create(nil, True, False, '');
end;

destructor TListener.Destroy;
begin
  FDone.Free;
  FLock.Free;
  inherited;
end;

procedure TListener.Prepare;
begin
  FError := '';
  FFirstChunk := True;
  FMsFirstChunk := 0;
  FDone.ResetEvent;
  FClock := TStopwatch.StartNew;
end;

procedure TListener.OnChunk(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject;
  aRole, aText: string);
begin
  // Each chunk is written as soon as it arrives, without a line break.
  // It may come from the HTTP request thread: the console is locked.
  if aText = '' then
    Exit;
  ConsoleLock.Enter;
  try
    if FFirstChunk then
    begin
      FFirstChunk := False;
      FMsFirstChunk := FClock.ElapsedMilliseconds;
    end;
    Write(aText);
  finally
    ConsoleLock.Leave;
  end;
end;

procedure TListener.OnFinished(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject;
  aRole, aText: string);
begin
  FDone.SetEvent;
end;

procedure TListener.OnFailed(Sender: TObject; const ErrorMsg: string; AException: Exception;
  const AResponse: IHTTPResponse);
begin
  FError := ErrorMsg;
  FDone.SetEvent;
end;

function TListener.Wait: Boolean;
begin
  // Some drivers deliver their events with TThread.Queue: in a console the
  // main thread has to serve them with CheckSynchronize while it waits.
  while FDone.WaitFor(0) <> wrSignaled do
    CheckSynchronize(50);
  Result := FError = '';
end;

{ Command-line helpers }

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

function ApiKeyFor(const ADriver: string): string;
begin
  if SameText(ADriver, 'Ollama') or SameText(ADriver, 'LMStudio') or SameText(ADriver, 'GenericLLM') then
    Result := ''
  else if SameText(ADriver, 'OpenAi') then
    Result := '@OPENAI_API_KEY'
  else
    Result := '@' + UpperCase(ADriver) + '_API_KEY';
end;

{ The chat }

var
  Conn: TAiChatConnection;
  Listener: TListener;
  Streaming: Boolean;

procedure Ask(const AQuestion: string);
var
  Clock: TStopwatch;
  Answer: string;
begin
  Log('You: ' + AQuestion);
  ConsoleLock.Enter;
  try
    Write('Lucía: ');
  finally
    ConsoleLock.Leave;
  end;

  if Streaming then
  begin
    Listener.Prepare;
    Conn.AddMessageAndRun(AQuestion, 'user', []);   // returns right away
    if not Listener.Wait then
      Log('[error] ' + Listener.Error)
    else
    begin
      Log;
      Log(Format('  (first chunk after %d ms)', [Listener.MsFirstChunk]));
    end;
  end
  else
  begin
    Clock := TStopwatch.StartNew;
    Answer := Conn.AddMessageAndRun(AQuestion, 'user', []);   // blocks until the end
    if Answer = '' then
      Log('[error] ' + Conn.LastError)
    else
    begin
      Log(Answer.Trim);
      Log(Format('  (complete answer after %d ms)', [Clock.ElapsedMilliseconds]));
    end;
  end;
  Log;
end;

procedure ShowHistory;
var
  I: Integer;
  M: TAiChatMessage;
  Text: string;
begin
  Log(Format('--- History: %d messages ---', [Conn.Messages.Count]));
  for I := 0 to Conn.Messages.Count - 1 do
  begin
    M := Conn.Messages[I];
    Text := M.Prompt.Replace(sLineBreak, ' ').Trim;
    if Text.Length > 70 then
      Text := Text.Substring(0, 70) + '...';
    Log(Format('  %d. %-9s %s', [I + 1, M.Role, Text]));
  end;
  Log(Format('  Tokens: %d input, %d output', [Conn.Prompt_tokens, Conn.Completion_tokens]));
  Log;
end;

procedure Title(const S: string);
begin
  Log('==== ' + S + ' ' + StringOfChar('=', 60 - Length(S)));
  Log;
end;

procedure GuidedChat;
begin
  Title('1. System prompt');
  Log('SystemPrompt:');
  Log('  ' + Conn.SystemPrompt.Text.Trim.Replace(sLineBreak, sLineBreak + '  '));
  Log;
  Ask('Hi, which coffee do you recommend if I like chocolate?');

  Title('2. The rules are followed');
  Ask('Can you help me with my math homework?');

  Title('3. History: the model remembers');
  Ask('And how much are two bags of that one?');
  ShowHistory;

  Title('4. Save, forget and restore');
  Conn.Messages.SaveToFile(HISTORY_FILE);
  Log('History saved to ' + HISTORY_FILE);
  Conn.NewChat;
  Log(Format('NewChat: the history now has %d messages.', [Conn.Messages.Count]));
  Log;
  Ask('Which coffee did I ask you about a moment ago?');

  Conn.NewChat;
  Conn.Messages.LoadFromFile(HISTORY_FILE);
  Log(Format('History loaded from %s: %d messages.', [HISTORY_FILE, Conn.Messages.Count]));
  Log;
  Ask('Which coffee did I ask you about a moment ago?');
end;

procedure FreeChat;
var
  Line: string;
begin
  Log('Type your question. Commands: /new /save /load /history /exit');
  Log;
  while True do
  begin
    Write('> ');
    Readln(Line);
    Line := Line.Trim;
    if Line = '' then
      Continue;
    if SameText(Line, '/exit') then
      Break
    else if SameText(Line, '/new') then
    begin
      Conn.NewChat;
      Log('New conversation.');
      Log;
    end
    else if SameText(Line, '/save') then
    begin
      Conn.Messages.SaveToFile(HISTORY_FILE);
      Log('Saved to ' + HISTORY_FILE);
      Log;
    end
    else if SameText(Line, '/load') then
    begin
      if FileExists(HISTORY_FILE) then
      begin
        Conn.NewChat;
        Conn.Messages.LoadFromFile(HISTORY_FILE);
        Log(Format('Loaded %d messages.', [Conn.Messages.Count]));
      end
      else
        Log('No saved history yet.');
      Log;
    end
    else if SameText(Line, '/history') then
      ShowHistory
    else
      Ask(Line);
  end;
end;

var
  Driver, Model, Key: string;
var
  OutputBuf: array [0 .. 0] of Byte;

begin
  {$IFDEF MSWINDOWS}
  // Accents (Lucía, Nariño) in the console
  SetConsoleOutputCP(CP_UTF8);
  SetConsoleCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  SetTextCodePage(Input, CP_UTF8);
  {$ENDIF}
  // Output to a pipe (recordings, logs): the RTL groups it in 128-byte blocks and
  // the streaming would show up all at once. With a 1-byte buffer each character
  // goes out as it is written (a real console already flushed on every Write).
  SetTextBuf(Output, OutputBuf, 1);
  ConsoleLock := TCriticalSection.Create;
  Listener := TListener.Create;
  Conn := TAiChatConnection.Create(nil);
  try
    try
      Driver := ArgValue('--driver', 'OpenAi');
      Model := ArgValue('--model', '');
      Key := ApiKeyFor(Driver);
      if Key.StartsWith('@') and (GetEnvironmentVariable(Key.Substring(1)) = '') then
      begin
        Log('Missing variable ' + Key.Substring(1) + '. Set it or use --driver Ollama.');
        ExitCode := 1;
        Exit;
      end;
      Streaming := not HasFlag('--no-streaming');

      Conn.DriverName := Driver;
      if Model <> '' then
        Conn.Model := Model;
      if Key <> '' then
        Conn.Params.Values['ApiKey'] := Key;
      Conn.Params.Values['Asynchronous'] := BoolToStr(Streaming, True);
      Conn.Tool_Active := False;   // this chat uses no tools
      Conn.SystemPrompt.Text := SYSTEM_PROMPT;
      Conn.OnReceiveData := Listener.OnChunk;
      Conn.OnReceiveDataEnd := Listener.OnFinished;
      Conn.OnError := Listener.OnFailed;

      Log(Format('Chat: %s / %s, %s', [Conn.DriverName, Conn.AiChat.Model,
        IfThen(Streaming, 'with streaming', 'without streaming')]));
      Log;

      if HasFlag('--interactive') then
        FreeChat
      else
        GuidedChat;
    except
      on E: Exception do
        Log(E.ClassName + ': ' + E.Message);
    end;
  finally
    Conn.Free;
    Listener.Free;
    ConsoleLock.Free;
  end;
end.
