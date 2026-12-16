program ChatMemoryLadera;

// =============================================================================
// DEMO 097 - Persistent memory in the chat
// =============================================================================
// The history (Messages) lasts as long as the conversation. Persistent memory
// survives it: Marta comes back another day, with a new chat, and Lucía
// remembers her.
//
//   - TAiMemory       : memories in SQLite (FTS5; with OPENAI_API_KEY, also
//                       embeddings and hybrid search). One namespace per customer.
//   - PersistentMemory: assigned to the chat, on every turn it looks up what is
//                       relevant and injects it before the prompt (MemoryTokenBudget).
//   - Analyzer        : a cheap model reads the conversation and decides what is
//                       worth remembering (preferences, facts). Here AnalyzeNow
//                       is called when the session closes; with
//                       AnalysisInterval = N it runs by itself every N turns.
//
// Usage:
//   ChatMemoryLadera.exe             session 1 + session 2 (new database)
//   ChatMemoryLadera.exe --session2  only session 2, with what was already saved
//
// Fictitious company, customers, products and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  // FireDAC: a console app has to link the driver and the factories
  FireDAC.Stan.Def,
  FireDAC.Stan.Async,
  FireDAC.Stan.ExprFuncs,
  FireDAC.Phys.SQLite,
  FireDAC.Phys.SQLiteDef,
  FireDAC.DApt,
  uMakerAi.Memory.Types,
  uMakerAi.Memory,
  uMakerAi.Embeddings.OpenAi,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations;   // registers every driver

const
  SYSTEM_PROMPT =
    'You are Lucía, the virtual barista of Café La Ladera.' + sLineBreak +
    'Menu (340 g bag): Huila Reserve 38,000 COP (panela (raw cane sugar), red berries, bright acidity); ' +
    'Nariño Altura 42,000 COP (citrus, caramel, high acidity); Sierra Nevada Organic 36,000 COP ' +
    '(dark chocolate, walnut, low acidity); Smooth Decaf 34,000 COP (smooth cacao).' + sLineBreak +
    'If the message carries a "Memory context" block, those are things the customer told you on ' +
    'previous visits: use them naturally. Answer in English, warm and brief (5 lines at most), ' +
    'in plain text without Markdown: the answer is shown in a console.';

  SESSION_1: array [0 .. 2] of string = (
    'Hi, I''m Marta. At home I brew my coffee in a French press and I drink it without sugar.',
    'I love fruity coffees. Oh, and last week I bought the Nariño Altura and found it way too acidic.',
    'OK, I''m not buying anything today. Thanks!');

  SESSION_2 = 'Hi Lucía, I''m back. Which coffee do you recommend this time and how should I brew it?';

function NewChatConnection(AMemory: TAiMemory): TAiChatConnection;
begin
  Result := TAiChatConnection.Create(nil);
  Result.DriverName := 'OpenAi';
  Result.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
  Result.Params.Values['Asynchronous'] := 'False';
  Result.Tool_Active := False;
  Result.SystemPrompt.Text := SYSTEM_PROMPT;
  // The memory is queried on every turn and what is relevant travels with the prompt
  Result.PersistentMemory := AMemory;
  Result.MemoryTokenBudget := 400;
end;

procedure Talk(AChat: TAiChatConnection; const AQuestion: string);
var
  R: string;
begin
  Writeln('Marta: ', AQuestion);
  R := AChat.AddMessageAndRun(AQuestion, 'user', []);
  if R = '' then
    R := '(no answer) ' + AChat.LastError;
  Writeln('Lucía: ', R.Trim.Replace(sLineBreak, sLineBreak + '       '));
  Writeln;
end;

procedure ShowMemories(AMemory: TAiMemory);
var
  List: TMemoryEntryList;
  E: TMemoryEntry;
begin
  List := AMemory.Recall(1, 20);
  try
    Writeln(Format('--- %d memories about Marta in %s ---', [List.Count, ExtractFileName(AMemory.DbPath)]));
    for E in List do
      Writeln(Format('  imp=%d  %s', [E.Importance, E.Content]));
    Writeln;
  finally
    List.Free;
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
  Memory: TAiMemory;
  Embedder: TAiOpenAiEmbeddings;
  Analyzer, Chat: TAiChatConnection;
  DbPath, Question: string;
  Saved: Integer;
var
  OutputBuf: array [0 .. 0] of Byte;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  {$ENDIF}
  // Output to a pipe (recordings, logs): the RTL gathers it in 128-byte blocks and
  // streaming would show up all at once. With a 1-byte buffer every character goes
  // out as it is written (a real console already flushed on every Write).
  SetTextBuf(Output, OutputBuf, 1);
  if GetEnvironmentVariable('OPENAI_API_KEY') = '' then
  begin
    Writeln('The OPENAI_API_KEY variable is missing.');
    ExitCode := 1;
    Exit;
  end;

  DbPath := TPath.Combine(ExtractFilePath(ParamStr(0)), 'ladera_memory.db');
  if not HasFlag('--session2') and TFile.Exists(DbPath) then
    TFile.Delete(DbPath);

  Memory := TAiMemory.Create(nil);
  Embedder := TAiOpenAiEmbeddings.Create(nil);
  Analyzer := TAiChatConnection.Create(nil);
  try
    try
      // Embeddings: the search finds "I brew in a French press" even if the
      // question says "how should I brew it" (by meaning, not just by words)
      Embedder.ApiKey := '@OPENAI_API_KEY';
      Memory.Embedder := Embedder;
      Memory.Namespace := 'customer-marta';   // each customer, their own memory
      Memory.DbPath := DbPath;

      // The one who decides what to remember: a cheap, synchronous model
      Analyzer.DriverName := 'OpenAi';
      Analyzer.Model := 'gpt-6-luna';
      Analyzer.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
      Analyzer.Params.Values['Asynchronous'] := 'False';
      Analyzer.Tool_Active := False;
      Memory.Analyzer := Analyzer;
      Memory.AnalysisInterval := 0;   // by hand, when the session closes

      if not HasFlag('--session2') then
      begin
        Writeln('==== Session 1: Marta comes in for the first time ', StringOfChar('=', 13));
        Writeln;
        Chat := NewChatConnection(Memory);
        try
          for Question in SESSION_1 do
            Talk(Chat, Question);
          Writeln(Format('(session history: %d messages; lost when the chat closes)', [Chat.Messages.Count]));
        finally
          Chat.Free;
        end;
        Saved := Memory.AnalyzeNow;
        Writeln(Format('(the analyzer saved %d memories when the session closed)', [Saved]));
        Writeln;
        ShowMemories(Memory);
      end;

      Writeln('==== Session 2: another day, a new chat ', StringOfChar('=', 23));
      Writeln;
      Writeln('What the memory injects for this question:');
      Writeln('  ', Memory.BuildContext(SESSION_2, 400).Trim.Replace(sLineBreak, sLineBreak + '  '));
      Writeln;
      Chat := NewChatConnection(Memory);
      try
        Writeln(Format('(history at the start: %d messages)', [Chat.Messages.Count]));
        Writeln;
        Talk(Chat, SESSION_2);
      finally
        Chat.Free;
      end;
    except
      on E: Exception do
        Writeln(E.ClassName, ': ', E.Message);
    end;
  finally
    Memory.Free;
    Analyzer.Free;
    Embedder.Free;
  end;
end.
