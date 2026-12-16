program SkillsLadera;

// =============================================================================
// DEMO 101 - Café La Ladera skills
// =============================================================================
// A skill is a folder with a SKILL.md: frontmatter (name and when to use it)
// + the instructions. It is the format of Agent Skills (Claude Code) and of the
// PPM registry. The skills\ folder brings three from the shop:
//
//   wholesale-quote     prices, discounts and a template (template.md)
//   complaint-response  how Lucía replies to an upset customer
//   tasting-sheet       the format of a coffee's sheet for the menu
//
// TAiSkills offers them ON DEMAND: the model only sees the catalog (one line
// per skill) and loads the one it needs with use_skill; if the instructions
// ask for it, it reads the support files with read_skill_file. A question
// that matches no skill loads nothing.
//
// Requires OPENAI_API_KEY. Fictitious company, products and prices.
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
  uMakerAi.Tools.Skills,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations;   // registers every driver

const
  QUESTIONS: array [0 .. 3] of string = (
    'Hotel Casa Verde wants 15 kilos of Sierra Nevada Organic. Prepare the quote for them.',
    'A customer writes: "I ordered the Huila Reserve whole bean and it arrived ground". Reply to her.',
    'Write the tasting sheet of the Nariño Altura for the menu.',
    'How do you say "specialty coffee" in Spanish? Answer with the translation only.');

type
  // Framework events are 'of object': the handlers live in a class
  TEvents = class
  public
    Skills: TAiSkills;
    procedure SkillLoaded(Sender: TObject; ASkill: TAiSkillItem);
    procedure ReadFile(Sender: TObject; FunctionAction: TFunctionActionItem;
      FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
  end;

procedure TEvents.SkillLoaded(Sender: TObject; ASkill: TAiSkillItem);
begin
  Writeln('   [skill] use_skill ', ASkill.Name);
end;

// Shows the read and delegates it to TAiSkills (ExecuteReadFile is public)
procedure TEvents.ReadFile(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
begin
  Handled := True;
  Writeln('   [skill] read_skill_file ', ToolCall.Params.Values['name'], '/',
    ToolCall.Params.Values['path']);
  try
    ToolCall.Response := Skills.ExecuteReadFile(ToolCall.Params.Values['name'],
      ToolCall.Params.Values['path']);
  except
    on E: Exception do
      ToolCall.Response := 'Error: ' + E.Message;
  end;
end;

// The skills\ folder is next to the .dpr; the .exe ends up in Win64\Release
function FindSkillsFolder: string;
var
  Dir: string;
  I: Integer;
begin
  Dir := ExtractFilePath(ParamStr(0));
  for I := 0 to 3 do
  begin
    Result := TPath.Combine(Dir, 'skills');
    if TDirectory.Exists(Result) then
      Exit;
    Dir := TPath.GetDirectoryName(ExcludeTrailingPathDelimiter(Dir));
  end;
  raise Exception.Create('The demo''s skills\ folder was not found');
end;

var
  Events: TEvents;
  Functions: TAiFunctions;
  Skills: TAiSkills;
  Chat: TAiChatConnection;
  Folder, Question, R: string;
  I, FullSize: Integer;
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

  Events := TEvents.Create;
  Functions := TAiFunctions.Create(nil);
  Skills := TAiSkills.Create(nil);
  Chat := TAiChatConnection.Create(nil);
  try
    try
      // The skills are registered as two functions (use_skill, read_skill_file)
      // in the chat's TAiFunctions
      Folder := FindSkillsFolder;
      Skills.OnSkillLoaded := Events.SkillLoaded;
      Skills.Functions := Functions;
      Writeln('Skills in the skills\ folder: ', Skills.LoadFromFolder(Folder));
      Events.Skills := Skills;
      Functions.Functions.GetFunction(Skills.ReadFunctionName).OnAction := Events.ReadFile;

      // What travels on every turn is the catalog, not the instructions
      FullSize := 0;
      for I := 0 to Skills.Skills.Count - 1 do
        Inc(FullSize, Skills.Skills[I].Instructions.Text.Length);
      Writeln('Catalog the model sees (', Skills.Catalog.Length, ' characters; the full skills add up to ',
        FullSize, '):');
      Writeln(Skills.Catalog.Trim);
      Writeln;

      Chat.DriverName := 'OpenAi';
      Chat.Params.Values['ApiKey'] := '@OPENAI_API_KEY';
      Chat.Params.Values['Asynchronous'] := 'False';
      Chat.Tool_Active := True;
      Chat.SystemPrompt.Text :=
        'You are Lucía, the assistant of Café La Ladera. Answer in English and in plain text ' +
        'without Markdown: the answer is shown in a console.';
      Chat.AiFunctions := Functions;

      for Question in QUESTIONS do
      begin
        // Each request in a new chat: the skill is loaded because the request asks for it
        Chat.NewChat;
        Writeln('You: ', Question);
        R := Chat.AddMessageAndRun(Question, 'user', []);
        if R = '' then
          R := '(no answer) ' + Chat.LastError;
        Writeln('Lucía: ', AdjustLineBreaks(R.Trim).Replace(sLineBreak, sLineBreak + '       '));
        Writeln;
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
    Chat.AiFunctions := nil;
    Chat.Free;
    Skills.Free;
    Functions.Free;
    Events.Free;
  end;
end.
