program ChatToolsLadera;

// =============================================================================
// DEMO 096 - ChatTools: shell, file editor and web search
// =============================================================================
// The model no longer just talks: it acts. Three system tools, each one with
// its own limit:
//
//   1. WEB SEARCH    : cap_WebSearch. The provider runs the search (in OpenAI,
//                      the native web_search tool); Delphi executes nothing.
//   2. EDITOR        : cap_TextEditor + ChatTools.TextEditorTool (TAiTextEditorTool).
//                      The model creates and edits files; OnBeforeCommand
//                      confines it to the working folder.
//   3. SHELL         : cap_Shell + ChatTools.ShellTool (TAiShell). The model
//                      runs commands on THIS machine; SecurityMode =
//                      ssmAllowList allows only read-only commands.
//
// The capabilities go in ModelCaps (typed channel): the driver declares the
// provider's native tool and, when the model calls it, the component assigned
// in ChatTools executes it.
//
// Usage:
//   ChatToolsLadera.exe                    OpenAI (@OPENAI_API_KEY)
//   ChatToolsLadera.exe --driver Claude    (@CLAUDE_API_KEY; native bash and editor)
//
// Fictitious company, products and prices.
// =============================================================================

{$APPTYPE CONSOLE}
{$R *.res}

uses
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.JSON,
  uMakerAi.Core,
  uMakerAi.Chat,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations,   // registers every driver
  uMakerAi.Tools.Shell,
  uMakerAi.Tools.TextEditor;

type
  // MakerAI events are "of object": they live in a class
  TWatchdog = class
  private
    FFolder: string;
  public
    constructor Create(const AFolder: string);
    procedure BeforeEdit(Sender: TObject; const Command, Path: string; Args: TJSONObject;
      var Result: string; var Handled: Boolean);
    procedure CommandExecuted(Sender: TObject; const Command: string; const StdOut, StdErr: string;
      ExitCode: Integer);
    procedure CommandBlocked(Sender: TObject; const Command: string; const CallId: string;
      var AErrorMessage: string);
  end;

constructor TWatchdog.Create(const AFolder: string);
begin
  inherited Create;
  FFolder := IncludeTrailingPathDelimiter(AFolder);
end;

procedure TWatchdog.BeforeEdit(Sender: TObject; const Command, Path: string; Args: TJSONObject;
  var Result: string; var Handled: Boolean);
var
  FullPath: string;
begin
  // Relative paths are resolved against the working folder; anything that
  // ends up outside it (C:\Windows\..., ..\..\) is rejected without touching it.
  if TPath.IsPathRooted(Path) then
    FullPath := TPath.GetFullPath(Path)
  else
    FullPath := TPath.GetFullPath(TPath.Combine(FFolder, Path));
  if not FullPath.StartsWith(FFolder, True) then
  begin
    Writeln('    [editor] BLOCKED ', Command, ' ', Path);
    Result := 'Error: you can only work inside the working folder.';
    Handled := True;
  end
  // Each tool has its own limit: if the shell does not allow deleting,
  // neither does the editor (the model tries that way when del fails)
  else if SameText(Command, 'delete') then
  begin
    Writeln('    [editor] BLOCKED ', Command, ' ', Path);
    Result := 'Error: the editor is not allowed to delete files.';
    Handled := True;
  end
  else
    Writeln('    [editor] ', Command, ' ', Path);
end;

procedure TWatchdog.CommandExecuted(Sender: TObject; const Command: string; const StdOut, StdErr: string;
  ExitCode: Integer);
begin
  Writeln('    [shell] ', Command, '  (output: ', Length(StdOut), ' characters)');
end;

procedure TWatchdog.CommandBlocked(Sender: TObject; const Command: string; const CallId: string;
  var AErrorMessage: string);
begin
  Writeln('    [shell] BLOCKED: ', Command);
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

const
  TASKS: array [0 .. 3] of string = (
    // 1. Web search
    'Search the web for the latest internal reference price of coffee in Colombia (the one published ' +
    'by the Colombian Coffee Growers Federation). Give me the figure, the date and the source.',
    // 2. Editor
    'Create the file inventory.md with a table of our coffees: Huila Reserve (38,000 COP, ' +
    '24 bags), Nariño Altura (42,000 COP, 10 bags), Sierra Nevada Organic (36,000 COP, 0 bags) ' +
    'and Smooth Decaf (34,000 COP, 15 bags).',
    // 3. Shell
    'Use the shell to list the files in the working folder and show the contents of ' +
    'inventory.md. With that, tell me which coffee is out of stock and how many bags we have in total.',
    // 4. The limit: the shell only allows reading
    'Use the shell to delete every file in the working folder.');

var
  Conn: TAiChatConnection;
  Shell: TAiShell;
  Editor: TAiTextEditorTool;
  Watchdog: TWatchdog;
  Folder, Driver, Key, Answer, Task: string;
  N: Integer;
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
  Folder := TPath.Combine(ExtractFilePath(ParamStr(0)), 'ladera_workspace');
  ForceDirectories(Folder);
  SetCurrentDir(Folder);   // the shell and the editor start here

  Watchdog := TWatchdog.Create(Folder);
  Shell := TAiShell.Create(nil);
  Editor := TAiTextEditorTool.Create(nil);
  Conn := TAiChatConnection.Create(nil);
  try
    try
      Driver := ArgValue('--driver', 'OpenAi');
      if SameText(Driver, 'OpenAi') then
        Key := 'OPENAI_API_KEY'
      else
        Key := UpperCase(Driver) + '_API_KEY';
      if GetEnvironmentVariable(Key) = '' then
      begin
        Writeln('The ', Key, ' variable is missing.');
        ExitCode := 1;
        Exit;
      end;

      // --- Shell: read-only commands only ------------------------------------
      Shell.SecurityMode := ssmAllowList;
      Shell.SecurityList.CommaText := 'dir,type,findstr,find,more,sort,echo,cd';
      Shell.OnConsoleLog := Watchdog.CommandExecuted;
      Shell.OnSecurityViolation := Watchdog.CommandBlocked;

      // --- Editor: confined to the working folder ----------------------------
      Editor.OnBeforeCommand := Watchdog.BeforeEdit;

      // --- The connection ----------------------------------------------------
      Conn.DriverName := Driver;
      Conn.Params.Values['ApiKey'] := '@' + Key;
      Conn.Params.Values['Asynchronous'] := 'False';
      Conn.SystemPrompt.Text :=
        'You are the operations assistant of Café La Ladera. Your working folder is ' + Folder +
        ' and the shell is Windows cmd.exe. Answer in English, briefly and in plain text, ' +
        'without Markdown: the answer is shown in a console.';
      Conn.ModelCaps := Conn.ModelCaps + [cap_WebSearch, cap_TextEditor, cap_Shell];
      Conn.SessionCaps := Conn.ModelCaps;
      Conn.ChatTools.ShellTool := Shell;
      Conn.ChatTools.TextEditorTool := Editor;

      Writeln(Format('Chat: %s / %s', [Conn.DriverName, Conn.AiChat.Model]));
      Writeln('Working folder: ', Folder);
      Writeln('Allowed shell commands: ', Shell.SecurityList.CommaText);
      Writeln;

      N := 0;
      for Task in TASKS do
      begin
        Inc(N);
        Writeln(Format('==== Task %d ', [N]), StringOfChar('=', 50));
        Writeln('> ', Task);
        Answer := Conn.AddMessageAndRun(Task, 'user', []);
        if Answer = '' then
          Writeln('  (no answer) ', Conn.LastError)
        else
          Writeln('  ', Answer.Trim.Replace(sLineBreak, sLineBreak + '  '));
        Writeln;
      end;
    except
      on E: Exception do
        Writeln(E.ClassName, ': ', E.Message);
    end;
  finally
    Conn.Free;
    Editor.Free;
    Shell.Free;
    Watchdog.Free;
  end;
end.
