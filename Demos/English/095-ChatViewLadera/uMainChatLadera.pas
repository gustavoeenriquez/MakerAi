unit uMainChatLadera;

// =============================================================================
// DEMO 095 - Chat with a user interface: TAIChatView + TAIChatInput
// =============================================================================
// The virtual barista of Cafe La Ladera, now with a window:
//
//   - TAIChatView    : bubbles with Markdown, token-by-token streaming
//                      (BeginAssistantMessage / AppendToken / FinishMessage),
//                      steps (AddStep: "Thinking") and a footer with tokens and time.
//   - TAIChatInput   : text, attachments (image and PDF) and microphone.
//   - TAIVoiceMonitor: records the voice; when the user stops talking,
//                      TAIChatInput sends the WAV through OnSendEvent.
//   - Audio          : the chat model does not listen to audio, so the session
//                      asks for cap_Audio and the framework transcribes it first
//                      (gap SessionCaps - ModelCaps) with the ChatTools
//                      SpeechTool: gpt-transcribe.
//
// The connection is built in code (FormCreate) so it can be read in one place.
// Fictional company, products and prices.
//
// Language (MakerAI 4.0): the combo on the right switches TAiLocale.Language
// between Spanish, English and Portuguese (or --language es|en|pt; this English
// copy starts in English). The framework texts (chat menu, Copy/Save buttons,
// errors) are already translated; the demo's own texts are registered with
// TAiLocale.RegisterTable (RegisterTexts) and read with AiStr/AiFmt. Lucia
// answers in the language the customer writes in.
// =============================================================================

interface

uses
  System.SysUtils, System.StrUtils, System.DateUtils, System.Types, System.UITypes, System.Classes, System.IOUtils,
  System.JSON, System.Threading, System.Diagnostics, System.Net.HttpClient,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics, FMX.Dialogs, FMX.StdCtrls,
  FMX.Layouts, FMX.ListBox, FMX.Controls.Presentation,
  // UI first: AIChat.Types also declares a TAIChatMessage and Delphi is not
  // case sensitive; the one from uMakerAi.Chat.Messages, which comes later, wins.
  AIChat.Types,
  AIChat.Control.FMX,
  AIChat.Input,
  uMakerAi.Core,
  uMakerAi.Localization,
  uMakerAi.Chat,
  uMakerAi.Chat.Messages,
  uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations,   // registers every driver
  uMakerAi.OpenAI.Audio,
  uMakerAi.OpenAI.Audio.Tool,
  uMakerAi.Utils.VoiceMonitor;

type
  TFormChatLadera = class(TForm)
    LayoutTop: TLayout;
    ComboDriver: TComboBox;
    btnNew: TButton;
    btnSave: TButton;
    btnOpen: TButton;
    lblStatus: TLabel;
    ComboLanguage: TComboBox;
    ChatView1: TAIChatView;
    ChatInput1: TAIChatInput;
    AIVoiceMonitor1: TAIVoiceMonitor;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure ChatInput1SendEvent(Sender: TObject; APrompt: string; aMediaFiles: TAiMediaFiles;
      aAudioStream: TMemoryStream);
    procedure ChatInput1Cancel(Sender: TObject);
    procedure ChatInput1MicToggle(Sender: TObject; AActivate: Boolean);
    procedure ComboDriverChange(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure btnSaveClick(Sender: TObject);
    procedure btnOpenClick(Sender: TObject);
    procedure ComboLanguageChange(Sender: TObject);
  private
    FConn: TAiChatConnection;
    FSpeech: TAiOpenAiSpeechTool;
    FBubble: Integer;         // assistant bubble being written
    FUserBubble: Integer;     // bubble of the user's last message
    FThinking: Boolean;
    FClock: TStopwatch;
    FTask: ITask;             // the current turn (runs outside the main thread)
    FClosing: Boolean;
    FGreeting: Boolean;       // the chat only has the greeting: redone when the language changes
    procedure SetupConnection(const ADriver: string);
    procedure ApplyLanguage(const ALang: string);
    procedure Greet;
    procedure ShowModel;
    procedure OnThinking(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject; aRole, aText: string);
    procedure OnChunk(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject; aRole, aText: string);
    procedure OnFinished(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject; aRole, aText: string);
    procedure OnFailed(Sender: TObject; const ErrorMsg: string; AException: Exception; const AResponse: IHTTPResponse);
    procedure FinishThinking;
    procedure ShowTranscription;
    procedure SetStatus(const AText: string);
    function DataFolder: string;
    // Automatic test: --test "question" "@file|question" ... [--capture x.png]
    // For video recording: [--typing] [--pause ms] [--size 1440x1000] [--marks file]
    procedure StartTest;
    procedure TestStep(Sender: TObject);
  private
    FTest: TStringList;
    FCapture: string;
    FTestTimer: TTimer;
    FTyping: Boolean;          // types the question letter by letter into the input
    FPauseMs: Integer;         // wait after each answer (and before closing)
    FTurnEnd: Cardinal;        // when the last answer finished
    FTypingText: string;       // question being typed
    FPendingFile: string;      // attachment of the question being typed
    FMarks: string;            // marks file for the video editing
    FTurn: Integer;
    procedure Mark(const AName: string);
  end;

var
  FormChatLadera: TFormChatLadera;

implementation

{$R *.fmx}

const
  SYSTEM_PROMPT =
    'You are Lucía, the virtual barista of Café La Ladera, a Colombian specialty coffee shop.' + sLineBreak +
    'Menu (340 g bag): Huila Reserve 38,000 COP (panela (raw cane sugar), red berries); ' +
    'Nariño Altura 42,000 COP (citrus, caramel); Sierra Nevada Organic 36,000 COP ' +
    '(dark chocolate, walnut); Smooth Decaf 34,000 COP (smooth cacao).' + sLineBreak +
    'If you are sent a photo, describe it and relate it to coffee. If you are sent a PDF ' +
    '(an invoice, a spec sheet), summarize what matters. Use Markdown: lists and bold.' + sLineBreak +
    'Answer in the language the customer writes in (English by default), warm and brief. ' +
    'You only talk about coffee and the shop. ' +
    'Do not make up products or prices that are not on the menu.';

  LANGUAGES: array [0 .. 2] of string = ('es', 'en', 'pt');

// The demo's texts: same mechanism as the framework (key/text pairs per
// language; a missing key falls back to English)
procedure RegisterTexts;
begin
  TAiLocale.RegisterTable('en', [
    'demo095.new',            'New',
    'demo095.save',           'Save',
    'demo095.open',           'Open',
    'demo095.welcome1',       'Hi! I''m **Lucía**, from Café La Ladera ☕',
    'demo095.welcome2',       'Ask me about our coffees, send me a photo or a PDF, or talk to me with the microphone.',
    'demo095.missing_var',    'Missing environment variable %s',
    'demo095.voice_note',     '(voice note)',
    'demo095.writing',        'Lucía is typing...',
    'demo095.thinking',       'Thinking',
    'demo095.tokens_in',      '%d input tokens',
    'demo095.tokens_cached',  ' (%d cached)',
    'demo095.tokens_out',     ' · %d output · %.1f s',
    'demo095.error',          'Error: %s',
    'demo095.cancelled_note', 'cancelled',
    'demo095.cancelled',      'Cancelled',
    'demo095.new_chat',       'New conversation',
    'demo095.saved',          'Saved in %s',
    'demo095.nothing_saved',  'There is no saved conversation',
    'demo095.loaded',         'Conversation restored: %d messages'
  ]);
  TAiLocale.RegisterTable('es', [
    'demo095.new',            'Nueva',
    'demo095.save',           'Guardar',
    'demo095.open',           'Abrir',
    'demo095.welcome1',       '¡Hola! Soy **Lucía**, de Café La Ladera ☕',
    'demo095.welcome2',       'Pregúntame por nuestros cafés, mándame una foto o un PDF, o háblame con el micrófono.',
    'demo095.missing_var',    'Falta la variable %s',
    'demo095.voice_note',     '(nota de voz)',
    'demo095.writing',        'Lucía está escribiendo...',
    'demo095.thinking',       'Pensando',
    'demo095.tokens_in',      '%d tokens de entrada',
    'demo095.tokens_cached',  ' (%d en caché)',
    'demo095.tokens_out',     ' · %d de salida · %.1f s',
    'demo095.error',          'Error: %s',
    'demo095.cancelled_note', 'cancelado',
    'demo095.cancelled',      'Cancelado',
    'demo095.new_chat',       'Conversación nueva',
    'demo095.saved',          'Guardado en %s',
    'demo095.nothing_saved',  'No hay conversación guardada',
    'demo095.loaded',         'Conversación recuperada: %d mensajes'
  ]);
  TAiLocale.RegisterTable('pt', [
    'demo095.new',            'Nova',
    'demo095.save',           'Salvar',
    'demo095.open',           'Abrir',
    'demo095.welcome1',       'Olá! Sou a **Lucía**, do Café La Ladera ☕',
    'demo095.welcome2',       'Pergunte sobre nossos cafés, mande uma foto ou um PDF, ou fale comigo pelo microfone.',
    'demo095.missing_var',    'Falta a variável %s',
    'demo095.voice_note',     '(nota de voz)',
    'demo095.writing',        'Lucía está digitando...',
    'demo095.thinking',       'Pensando',
    'demo095.tokens_in',      '%d tokens de entrada',
    'demo095.tokens_cached',  ' (%d em cache)',
    'demo095.tokens_out',     ' · %d de saída · %.1f s',
    'demo095.error',          'Erro: %s',
    'demo095.cancelled_note', 'cancelado',
    'demo095.cancelled',      'Cancelado',
    'demo095.new_chat',       'Nova conversa',
    'demo095.saved',          'Salvo em %s',
    'demo095.nothing_saved',  'Não há conversa salva',
    'demo095.loaded',         'Conversa recuperada: %d mensagens'
  ]);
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

{ TFormChatLadera }

procedure TFormChatLadera.FormCreate(Sender: TObject);
var
  LLang: string;
  I: Integer;
begin
  FBubble := -1;
  FUserBubble := -1;

  // Voice note transcription: OpenAI gpt-transcribe
  FSpeech := TAiOpenAiSpeechTool.Create(Self);
  FSpeech.ApiKey := '@OPENAI_API_KEY';
  FSpeech.TranscriptionModel := tmGptTranscribe;
  FSpeech.TranscriptionLanguage := 'en';

  FConn := TAiChatConnection.Create(Self);
  FConn.OnReceiveThinking := OnThinking;
  FConn.OnReceiveData := OnChunk;
  FConn.OnReceiveDataEnd := OnFinished;
  FConn.OnError := OnFailed;

  ComboDriver.Items.CommaText := 'OpenAi,Claude,Gemini,Ollama';
  ComboDriver.ItemIndex := 0;   // fires ComboDriverChange -> SetupConnection

  ChatInput1.ValidExtensions := 'jpg,jpeg,png,webp,pdf,wav,mp3,m4a';

  // Language: English in this copy (the Spanish demo uses the system one),
  // unless --language xx
  LLang := 'en';
  for I := 1 to ParamCount - 1 do
    if SameText(ParamStr(I), '--language') then
      LLang := TAiLocale.PrimaryLanguage(ParamStr(I + 1));
  ComboLanguage.Items.CommaText := 'Español,English,Português';
  ComboLanguage.ItemIndex := 1; // English if the language is not on the list
  for I := 0 to High(LANGUAGES) do
    if LANGUAGES[I] = LLang then
      ComboLanguage.ItemIndex := I;   // fires ComboLanguageChange -> ApplyLanguage
  ApplyLanguage(LANGUAGES[ComboLanguage.ItemIndex]);

  Greet;
  StartTest;
end;

procedure TFormChatLadera.ComboLanguageChange(Sender: TObject);
begin
  if ComboLanguage.ItemIndex >= 0 then
    ApplyLanguage(LANGUAGES[ComboLanguage.ItemIndex]);
end;

procedure TFormChatLadera.ApplyLanguage(const ALang: string);
begin
  // Framework (chat menu, drawn buttons, errors) and demo at the same time.
  // The TAIChatView context menu rebuilds itself when it opens.
  TAiLocale.Language := ALang;
  btnNew.Text := AiStr('demo095.new');
  btnSave.Text := AiStr('demo095.save');
  btnOpen.Text := AiStr('demo095.open');
  // The voice note is transcribed in the chosen language
  if Assigned(FSpeech) then
    FSpeech.TranscriptionLanguage := ALang;
  if Assigned(FConn) and (FConn.DriverName <> '') then
    ShowModel;
  // If there is no conversation yet, the greeting is redone in the new language
  if FGreeting and (ChatView1.MessageCount = 1) then
  begin
    ChatView1.ClearMessages;
    Greet;
  end;
end;

procedure TFormChatLadera.Greet;
begin
  ChatView1.AddMessage(TChatRole.crAssistant,
    AiStr('demo095.welcome1') + sLineBreak + sLineBreak + AiStr('demo095.welcome2'));
  FGreeting := True;
end;

procedure TFormChatLadera.ShowModel;
var
  Key: string;
begin
  Key := ApiKeyFor(FConn.DriverName);
  if Key.StartsWith('@') and (GetEnvironmentVariable(Key.Substring(1)) = '') then
    SetStatus(AiFmt('demo095.missing_var', [Key.Substring(1)]))
  else
    SetStatus(Format('%s / %s', [FConn.DriverName, FConn.AiChat.Model]));
end;

procedure TFormChatLadera.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // Closing in the middle of a turn: the task still uses FConn (for example,
  // transcribing the voice note). The events are disconnected, the run is
  // aborted and we wait for it to end; meanwhile CheckSynchronize serves what
  // was already queued.
  FClosing := True;
  AIVoiceMonitor1.Active := False;
  FConn.OnReceiveThinking := nil;
  FConn.OnReceiveData := nil;
  FConn.OnReceiveDataEnd := nil;
  FConn.OnError := nil;
  FConn.Abort;
  if Assigned(FTask) then
    while not FTask.Wait(50) do
      CheckSynchronize;
  CheckSynchronize;
  CanClose := True;
end;

procedure TFormChatLadera.FormDestroy(Sender: TObject);
begin
  FTest.Free;
end;

procedure TFormChatLadera.SetupConnection(const ADriver: string);
var
  Key: string;
begin
  // Changing DriverName recreates the inner chat: the history starts from scratch
  FConn.DriverName := ADriver;
  Key := ApiKeyFor(ADriver);
  if Key <> '' then
    FConn.Params.Values['ApiKey'] := Key;
  FConn.Params.Values['Asynchronous'] := 'True';   // streaming
  FConn.SystemPrompt.Text := SYSTEM_PROMPT;
  FConn.Tool_Active := False;

  // What the model understands directly (ModelCaps) and what the session asks
  // for (SessionCaps). The gap (SessionCaps - ModelCaps) is solved by the
  // framework before calling the model: here, cap_Audio -> transcribe.
  if SameText(ADriver, 'OpenAi') then
    // gpt-6-sol reads images and PDF (input_file of the Responses API)
    FConn.ModelCaps := [cap_Image, cap_Pdf, cap_Reasoning];
  FConn.SessionCaps := FConn.ModelCaps + [cap_Audio];
  FConn.ChatTools.SpeechTool := FSpeech;
  ShowModel;
end;

procedure TFormChatLadera.ComboDriverChange(Sender: TObject);
begin
  if ComboDriver.ItemIndex < 0 then
    Exit;
  SetupConnection(ComboDriver.Items[ComboDriver.ItemIndex]);
  ChatView1.ClearMessages;
end;

procedure TFormChatLadera.ChatInput1SendEvent(Sender: TObject; APrompt: string; aMediaFiles: TAiMediaFiles;
  aAudioStream: TMemoryStream);
var
  Files: TAiMediaFilesArray;
  Note: TAiMediaFile;
begin
  // aMediaFiles and aAudioStream are freed when this event returns:
  // ToMediaFileArray returns copies, and the audio is copied into a TAiMediaFile.
  Files := aMediaFiles.ToMediaFileArray;
  if Assigned(aAudioStream) and (aAudioStream.Size > 100) then
  begin
    Note := TAiMediaFile.Create;
    aAudioStream.Position := 0;
    Note.LoadFromStream('voice_note.wav', aAudioStream);
    Files := Files + [Note];
    if APrompt = '' then
      APrompt := '🎤 ' + AiStr('demo095.voice_note');
  end;

  FGreeting := False;
  ChatView1.AddUserMessage(APrompt, aMediaFiles);
  FUserBubble := ChatView1.MessageCount - 1;
  ChatView1.BeginAssistantMessage;
  FBubble := ChatView1.MessageCount - 1;
  FThinking := False;
  FClock := TStopwatch.StartNew;
  SetStatus(AiStr('demo095.writing'));

  // The audio bridge (transcription) runs before the model call and is
  // synchronous: in a separate thread the window does not freeze.
  FTask := TTask.Run(
    procedure
    begin
      try
        FConn.AddMessageAndRun(IfThen(APrompt.StartsWith('🎤'), '', APrompt), 'user', Files);
      except
        on E: Exception do
        begin
          var Msg := E.Message;
          TThread.Queue(nil,
            procedure
            begin
              OnFailed(FConn, Msg, nil, nil);
            end);
        end;
      end;
    end);
end;

procedure TFormChatLadera.OnThinking(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject;
  aRole, aText: string);
begin
  // The reasoning is not shown: only a "Thinking" step while it lasts
  TThread.Queue(nil,
    procedure
    begin
      if FClosing then
        Exit;
      if (FBubble >= 0) and not FThinking then
      begin
        FThinking := True;
        ChatView1.AddStep(FBubble, 'think', AiStr('demo095.thinking'));
      end;
    end);
end;

procedure TFormChatLadera.FinishThinking;
begin
  if FThinking then
  begin
    FThinking := False;
    ChatView1.FinishStep(FBubble, 'think', True, FClock.ElapsedMilliseconds, '');
  end;
end;

procedure TFormChatLadera.OnChunk(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject;
  aRole, aText: string);
begin
  // It may come from the HTTP request thread: the UI is touched on the main thread
  if aText = '' then
    Exit;
  TThread.Queue(nil,
    procedure
    begin
      if FClosing or (FBubble < 0) then
        Exit;
      FinishThinking;
      ChatView1.AppendToken(FBubble, aText);
    end);
end;

procedure TFormChatLadera.OnFinished(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSonObject;
  aRole, aText: string);
var
  Footer: string;
  InputTokens: Integer;
begin
  if Assigned(aMsg) then
  begin
    // The framework counters are disjoint: Prompt_tokens are the new ones and
    // Cached_tokens/Cache_write_tokens the cached ones. Input is the sum; showing
    // only Prompt_tokens, a cached turn would say "3 tokens".
    InputTokens := aMsg.Prompt_tokens + aMsg.Cached_tokens + aMsg.Cache_write_tokens;
    Footer := AiFmt('demo095.tokens_in', [InputTokens]);
    if aMsg.Cached_tokens > 0 then
      Footer := Footer + AiFmt('demo095.tokens_cached', [aMsg.Cached_tokens]);
    Footer := Footer + AiFmt('demo095.tokens_out', [aMsg.Completion_tokens, FClock.ElapsedMilliseconds / 1000]);
  end
  else
    Footer := Format('%.1f s', [FClock.ElapsedMilliseconds / 1000]);
  TThread.Queue(nil,
    procedure
    begin
      if FClosing or (FBubble < 0) then
        Exit;
      FinishThinking;
      ShowTranscription;
      ChatView1.FinishMessage(FBubble);
      ChatView1.SetMessageFooter(FBubble, Footer);
      FBubble := -1;
      ChatInput1.Busy := False;
      ShowModel;
    end);
end;

procedure TFormChatLadera.ShowTranscription;
var
  I: Integer;
  Msg: TAiChatMessage;
  Text: string;
begin
  // If the user sent a voice note, their bubble shows what was understood
  for I := FConn.Messages.Count - 1 downto 0 do
  begin
    Msg := FConn.Messages[I];
    if Msg.Role <> 'user' then
      Continue;
    Text := Msg.GetMediaTranscription;
    if (Text <> '') and (FUserBubble >= 0) then
      ChatView1.SetMessageText(FUserBubble, '🎤 ' + Text.Trim);
    Break;
  end;
end;

procedure TFormChatLadera.OnFailed(Sender: TObject; const ErrorMsg: string; AException: Exception;
  const AResponse: IHTTPResponse);
begin
  TThread.Queue(nil,
    procedure
    begin
      if FClosing then
        Exit;
      if FBubble >= 0 then
      begin
        FinishThinking;
        ChatView1.SetMessageText(FBubble, '⚠️ ' + ErrorMsg);
        ChatView1.FinishMessage(FBubble);
        FBubble := -1;
      end;
      ChatInput1.Busy := False;
      SetStatus(AiFmt('demo095.error', [ErrorMsg]));
    end);
end;

procedure TFormChatLadera.ChatInput1Cancel(Sender: TObject);
begin
  FConn.Abort;
  if FBubble >= 0 then
  begin
    FinishThinking;
    ChatView1.SetMessageFooter(FBubble, AiStr('demo095.cancelled_note'));
    ChatView1.FinishMessage(FBubble);
    FBubble := -1;
  end;
  ChatInput1.Busy := False;
  SetStatus(AiStr('demo095.cancelled'));
end;

procedure TFormChatLadera.ChatInput1MicToggle(Sender: TObject; AActivate: Boolean);
begin
  // The microphone button only changes its drawing: the monitor does the recording
  AIVoiceMonitor1.Active := AActivate;
end;

procedure TFormChatLadera.btnNewClick(Sender: TObject);
begin
  FConn.NewChat;
  ChatView1.ClearMessages;
  SetStatus(AiStr('demo095.new_chat'));
end;

function TFormChatLadera.DataFolder: string;
begin
  Result := TPath.Combine(TPath.GetDocumentsPath, 'CafeLaLadera');
  ForceDirectories(Result);
end;

procedure TFormChatLadera.btnSaveClick(Sender: TObject);
var
  St: TFileStream;
begin
  // Two different things: what is shown (ChatView) and what the model remembers (Messages)
  St := TFileStream.Create(TPath.Combine(DataFolder, 'screen.json'), fmCreate);
  try
    ChatView1.SaveToStream(St);
  finally
    St.Free;
  end;
  FConn.Messages.SaveToFile(TPath.Combine(DataFolder, 'history.json'));
  SetStatus(AiFmt('demo095.saved', [DataFolder]));
end;

procedure TFormChatLadera.btnOpenClick(Sender: TObject);
var
  St: TFileStream;
begin
  if not FileExists(TPath.Combine(DataFolder, 'history.json')) then
  begin
    SetStatus(AiStr('demo095.nothing_saved'));
    Exit;
  end;
  St := TFileStream.Create(TPath.Combine(DataFolder, 'screen.json'), fmOpenRead);
  try
    ChatView1.ClearMessages;
    ChatView1.LoadFromStream(St);
  finally
    St.Free;
  end;
  FConn.NewChat;
  FConn.Messages.LoadFromFile(TPath.Combine(DataFolder, 'history.json'));
  SetStatus(AiFmt('demo095.loaded', [FConn.Messages.Count]));
end;

procedure TFormChatLadera.StartTest;
var
  I: Integer;
begin
  I := 1;
  while I <= ParamCount do
  begin
    if SameText(ParamStr(I), '--capture') and (I < ParamCount) then
    begin
      FCapture := ParamStr(I + 1);
      Inc(I);
    end
    else if SameText(ParamStr(I), '--pause') and (I < ParamCount) then
    begin
      FPauseMs := StrToIntDef(ParamStr(I + 1), 0);
      Inc(I);
    end
    else if SameText(ParamStr(I), '--size') and (I < ParamCount) then
    begin
      // "1440x1000": size of the client area (so the video does not grow)
      ClientWidth := StrToIntDef(ParamStr(I + 1).Split(['x'])[0], ClientWidth);
      ClientHeight := StrToIntDef(ParamStr(I + 1).Split(['x'])[1], ClientHeight);
      Inc(I);
    end
    else if SameText(ParamStr(I), '--marks') and (I < ParamCount) then
    begin
      FMarks := ParamStr(I + 1);
      Inc(I);
    end
    else if SameText(ParamStr(I), '--language') then
      Inc(I)   // already applied in FormCreate
    else if SameText(ParamStr(I), '--typing') then
      FTyping := True
    else if not SameText(ParamStr(I), '--test') then
    begin
      if not Assigned(FTest) then
        FTest := TStringList.Create;
      FTest.Add(ParamStr(I));
    end;
    Inc(I);
  end;
  if not Assigned(FTest) then
    Exit;
  FTestTimer := TTimer.Create(Self);
  FTestTimer.Interval := 50;
  FTurnEnd := TThread.GetTickCount + 1500;   // let the window show before the first question
  FTestTimer.OnTimer := TestStep;
end;

procedure TFormChatLadera.TestStep(Sender: TObject);

  procedure Send(const AQuestion, AFile: string);
  var
    Files: TAiMediaFiles;
    MF: TAiMediaFile;
  begin
    Files := TAiMediaFiles.Create;
    try
      if AFile <> '' then
      begin
        MF := TAiMediaFile.Create;
        MF.LoadFromFile(AFile);
        Files.Add(MF);
      end;
      ChatInput1.PromptText := '';
      ChatInput1.Busy := True;
      Mark('send' + IntToStr(FTurn));
      ChatInput1SendEvent(ChatInput1, AQuestion, Files, nil);
    finally
      Files.Free;
    end;
  end;

var
  Line, Question: string;
begin
  // Sends each question as if the user typed it, one after another
  if ChatInput1.Busy then
  begin
    FTurnEnd := 0;
    Exit;
  end;
  if FTurnEnd = 0 then
  begin
    FTurnEnd := TThread.GetTickCount;
    if FTurn > 0 then
      Mark('end' + IntToStr(FTurn));
  end;

  // Typing in progress: one letter per tick (50 ms)
  if FTypingText <> '' then
  begin
    if ChatInput1.PromptText.Length < FTypingText.Length then
      ChatInput1.PromptText := FTypingText.Substring(0, ChatInput1.PromptText.Length + 1)
    else if Int64(TThread.GetTickCount) - Int64(FTurnEnd) > 700 then
    begin
      Question := FTypingText;
      FTypingText := '';
      Send(Question, FPendingFile);
    end;
    Exit;
  end;

  if Int64(TThread.GetTickCount) - Int64(FTurnEnd) < FPauseMs then
    Exit;

  if FTest.Count = 0 then
  begin
    FTestTimer.Enabled := False;
    if FCapture <> '' then
      with ChatView1.MakeScreenshot do
      try
        SaveToFile(FCapture);
      finally
        Free;
      end;
    Close;
    Exit;
  end;
  Line := FTest[0];
  FTest.Delete(0);
  Inc(FTurn);
  Mark('q' + IntToStr(FTurn));
  Question := Line;
  FPendingFile := '';
  // "@path|question": attaches a file
  if Line.StartsWith('@') then
  begin
    Question := Line.Substring(Line.IndexOf('|') + 1);
    FPendingFile := Line.Substring(1, Line.IndexOf('|') - 1);
  end;
  if FTyping and (Question <> '') then
  begin
    FTypingText := Question;
    ChatInput1.PromptText := '';
    FTurnEnd := TThread.GetTickCount + Cardinal(Question.Length) * 50;  // short pause after typing
  end
  else
    Send(Question, FPendingFile);
end;

procedure TFormChatLadera.Mark(const AName: string);
begin
  // UTC time in ms: grabar_ventana.py turns it into video seconds (tiempos.json)
  if FMarks <> '' then
    TFile.AppendAllText(FMarks, Format('%s'#9'%d'#13#10,
      [AName, Round((TTimeZone.Local.ToUniversalTime(Now) - UnixDateDelta) * MSecsPerDay)]));
end;

procedure TFormChatLadera.SetStatus(const AText: string);
begin
  lblStatus.Text := AText;
end;

initialization
  RegisterTexts;

end.
