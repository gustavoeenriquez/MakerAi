// =============================================================================
//  Demo 070 - ChatRAGTools
//  Multi-provider chat (MakerAI) + local RAG with SQLite + TAiFunctions
//  (TDateTime and PlotSeries) + TabControl with WebBrowser(Edge), TeeChart and Memo.
//
//  Built "code-first": every component is created and wired in FormCreate so
//  the demo is self-contained and easy to follow.
//  Based on the pattern of 012-ChatAllFunctions (ChatFull).
// =============================================================================
unit uMain;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  System.JSON, System.Threading, System.IOUtils, System.DateUtils, System.Net.HttpClient,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics, FMX.Dialogs, FMX.Layouts,
  FMX.StdCtrls, FMX.Controls.Presentation, FMX.ScrollBox, FMX.Memo, FMX.Memo.Types,
  FMX.Edit, FMX.ListBox, FMX.TabControl, FMX.WebBrowser,
  // TeeChart (FMX)
  FMXTee.Engine, FMXTee.Procs, FMXTee.Chart, FMXTee.Series,
  // FireDAC (embedded SQLite, no external DLL thanks to SQLiteWrapper.Stat)
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.Phys.SQLite, FireDAC.Phys.SQLiteDef,
  FireDAC.Phys.SQLiteWrapper.Stat, FireDAC.FMXUI.Wait, FireDAC.Comp.UI,
  FireDAC.DApt, Data.DB, FireDAC.Comp.Client,
  // MakerAI
  uMakerAi.Core, uMakerAi.Chat, uMakerAi.Chat.Messages, uMakerAi.Chat.AiConnection,
  uMakerAi.Chat.Initializations, uMakerAi.Tools.Functions,
  uMakerAi.RAG.Vectors, uMakerAi.RAG.Vector.Driver.SQLite,
  uMakerAi.Embeddings.Core, uMakerAi.Embeddings.OpenAi;

type
  TFormMain = class(TForm)
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    // --- MakerAI components (non-visual) ---
    AiConn: TAiChatConnection;
    AiFunctions1: TAiFunctions;
    Embeddings: TAiOpenAiEmbeddings;
    RAG: TAiRAGVector;
    RAGDriver: TAiRAGVectorSQLiteDriver;
    // --- SQLite ---
    FDConn: TFDConnection;
    FGUIWait: TFDGUIxWaitCursor;
    // --- UI: chat (left) ---
    ComboDriver, ComboModel: TComboBox;
    ChkUseRAG: TCheckBox;
    MemoChat, MemoPrompt: TMemo;
    BtnSend, BtnLoadRAG: TButton;
    // --- UI: TabControl (right) ---
    Tab: TTabControl;
    tabWeb, tabChart, tabLog: TTabItem;
    WebBrowser1: TWebBrowser;
    Chart1: TChart;
    FSeries: TLineSeries;
    MemoLog: TMemo;
    procedure BuildUI;
    procedure BuildAi;
    procedure InitProviders;
    // UI events
    procedure ComboDriverChange(Sender: TObject);
    procedure BtnSendClick(Sender: TObject);
    procedure BtnLoadRAGClick(Sender: TObject);
    // chat events
    procedure AiConnReceiveData(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSONObject; aRole, aText: string);
    procedure AiConnReceiveDataEnd(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSONObject; aRole, aText: string);
    procedure AiConnError(Sender: TObject; const ErrorMsg: string; AException: Exception; const AResponse: IHTTPResponse);
    // functions (tools)
    procedure FuncGetDateTime(Sender: TObject; FunctionAction: TFunctionActionItem; FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    procedure FuncPlotSeries(Sender: TObject; FunctionAction: TFunctionActionItem; FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
    // helpers
    procedure AddLog(const S: string);
    procedure ChatAppend(const S: string);
    function ParseDate(const S: string; aIndex: Integer): TDateTime;
    // Automatic test / video recording, without keyboard or mouse:
    //   --driver OpenAi --model gpt-6-sol --test [--typing] [--pause ms] [--size 1600x900] [--marks file] "question" ...
    procedure StartTest;
    procedure TestStep(Sender: TObject);
  private
    FTest: TStringList;
    FTestTimer: TTimer;
    FTyping: Boolean;
    FPauseMs: Integer;
    FTurnEnd: Cardinal;
    FTypingText: string;
    FTypedChars: Integer;     // letters of FTypingText already written in the memo
    FMarks: string;           // marks file for the video editing
    FTurn: Integer;
    FRAGLoad: Cardinal;       // "@rag file": the text is already in the prompt; it is indexed when this expires
    procedure Mark(const AName: string);
  public
  end;

var
  FormMain: TFormMain;

implementation

{$R *.fmx}

const
  CHART_DT_FMT = 'mm/dd';

// =============================================================================
//  Form creation
// =============================================================================
procedure TFormMain.FormCreate(Sender: TObject);
begin
  BuildUI;
  BuildAi;
  InitProviders;
  AddLog('Ready. Choose a provider and a model, type a prompt and press Send.');
  AddLog('Tools available to the AI: GetDateTime, PlotSeries.');
  AddLog('Local RAG in SQLite: ' + FDConn.Params.Database);
  StartTest;
end;

procedure TFormMain.FormDestroy(Sender: TObject);
begin
  FTest.Free;
  try
    if Assigned(FDConn) then
      FDConn.Connected := False;
  except
  end;
end;

// =============================================================================
//  UI - built in code
// =============================================================================
procedure TFormMain.BuildUI;
var
  LLeft, LTopBar, LBottom: TLayout;
  Spl: TSplitter;
begin
  // ---------- Left panel (chat) ----------
  LLeft := TLayout.Create(Self);
  LLeft.Parent := Self;
  LLeft.Align := TAlignLayout.Left;
  LLeft.Width := 560;

  // top bar: selectors + RAG
  LTopBar := TLayout.Create(Self);
  LTopBar.Parent := LLeft;
  LTopBar.Align := TAlignLayout.Top;
  LTopBar.Height := 96;

  ComboDriver := TComboBox.Create(Self);
  ComboDriver.Parent := LTopBar;
  ComboDriver.Position.X := 10; ComboDriver.Position.Y := 10;
  ComboDriver.Width := 200;
  ComboDriver.OnChange := ComboDriverChange;

  ComboModel := TComboBox.Create(Self);
  ComboModel.Parent := LTopBar;
  ComboModel.Position.X := 220; ComboModel.Position.Y := 10;
  ComboModel.Width := 320;

  ChkUseRAG := TCheckBox.Create(Self);
  ChkUseRAG.Parent := LTopBar;
  ChkUseRAG.Position.X := 10; ChkUseRAG.Position.Y := 52;
  ChkUseRAG.Width := 220;
  ChkUseRAG.Text := 'Use RAG (local context)';

  BtnLoadRAG := TButton.Create(Self);
  BtnLoadRAG.Parent := LTopBar;
  BtnLoadRAG.Position.X := 240; BtnLoadRAG.Position.Y := 48;
  BtnLoadRAG.Width := 300;
  BtnLoadRAG.Text := 'Load text/file into RAG...';
  BtnLoadRAG.OnClick := BtnLoadRAGClick;

  // bottom area: prompt + send
  LBottom := TLayout.Create(Self);
  LBottom.Parent := LLeft;
  LBottom.Align := TAlignLayout.Bottom;
  LBottom.Height := 130;

  BtnSend := TButton.Create(Self);
  BtnSend.Parent := LBottom;
  BtnSend.Align := TAlignLayout.Right;
  BtnSend.Width := 90;
  BtnSend.Text := 'Send';
  BtnSend.OnClick := BtnSendClick;

  MemoPrompt := TMemo.Create(Self);
  MemoPrompt.Parent := LBottom;
  MemoPrompt.Align := TAlignLayout.Client;
  MemoPrompt.TextSettings.WordWrap := True;
  MemoPrompt.Lines.Text := 'Hi, tell me the current date and time.';

  // center: chat memo
  MemoChat := TMemo.Create(Self);
  MemoChat.Parent := LLeft;
  MemoChat.Align := TAlignLayout.Client;
  MemoChat.ReadOnly := True;
  MemoChat.TextSettings.WordWrap := True;

  // ---------- Splitter ----------
  Spl := TSplitter.Create(Self);
  Spl.Parent := Self;
  Spl.Align := TAlignLayout.Left;
  Spl.Width := 6;

  // ---------- Right TabControl ----------
  Tab := TTabControl.Create(Self);
  Tab.Parent := Self;
  Tab.Align := TAlignLayout.Client;

  tabWeb := Tab.Add;
  tabWeb.Text := 'Web (Edge)';
  WebBrowser1 := TWebBrowser.Create(Self);
  WebBrowser1.Parent := tabWeb;
  WebBrowser1.Align := TAlignLayout.Client;

  tabChart := Tab.Add;
  tabChart.Text := 'Chart (TeeChart)';
  Chart1 := TChart.Create(Self);
  Chart1.Parent := tabChart;
  Chart1.Align := TAlignLayout.Client;
  Chart1.View3D := False;
  Chart1.Title.Text.Text := 'Time series';
  FSeries := TLineSeries.Create(Chart1);
  Chart1.AddSeries(FSeries);
  FSeries.XValues.DateTime := True;
  FSeries.Pointer.Visible := True;         // one point per value
  Chart1.Legend.Visible := False;          // a single series: the title is enough
  Chart1.BottomAxis.DateTimeFormat := CHART_DT_FMT;
  Chart1.BottomAxis.Increment := 1;        // one mark per day

  tabLog := Tab.Add;
  tabLog.Text := 'Log';
  MemoLog := TMemo.Create(Self);
  MemoLog.Parent := tabLog;
  MemoLog.Align := TAlignLayout.Client;
  MemoLog.ReadOnly := True;

  Tab.ActiveTab := tabLog;

  // browser start page
  try
    WebBrowser1.URL := 'https://makerai.cimamaker.com';
    WebBrowser1.Navigate;
  except
  end;
end;

// =============================================================================
//  MakerAI components + SQLite RAG
// =============================================================================
procedure TFormMain.BuildAi;
var
  LFn: TFunctionActionItem;
  LParam: TFunctionParamsItem;
begin
  // ---- SQLite (FireDAC, embedded) ----
  FGUIWait := TFDGUIxWaitCursor.Create(Self);
  FDConn := TFDConnection.Create(Self);
  FDConn.LoginPrompt := False;
  FDConn.Params.DriverID := 'SQLite';
  FDConn.Params.Database := TPath.Combine(TPath.GetDirectoryName(ParamStr(0)), 'rag_demo.db');
  FDConn.Params.Add('LockingMode=Normal');
  FDConn.Connected := True;

  // ---- Embeddings (OpenAI) ----
  Embeddings := TAiOpenAiEmbeddings.Create(Self);
  Embeddings.ApiKey := '@OPENAI_API_KEY';

  // ---- RAG SQLite driver (vector search in pure Delphi, no vec0) ----
  RAGDriver := TAiRAGVectorSQLiteDriver.Create(Self);
  RAGDriver.Connection := FDConn;
  RAGDriver.TableName := 'vec_docs';
  try
    RAGDriver.CreateSchema('vec_docs');
  except
    on E: Exception do
      AddLog('Warning while creating the RAG schema: ' + E.Message);
  end;

  // ---- Vector store ----
  RAG := TAiRAGVector.Create(Self, True);
  RAG.Embeddings := Embeddings;
  RAG.Driver := RAGDriver;

  // ---- Chat connection ----
  AiConn := TAiChatConnection.Create(Self);
  AiConn.OnReceiveData := AiConnReceiveData;
  AiConn.OnReceiveDataEnd := AiConnReceiveDataEnd;
  AiConn.OnError := AiConnError;

  // ---- TAiFunctions with two functions ----
  AiFunctions1 := TAiFunctions.Create(Self);

  // 1) GetDateTime
  LFn := AiFunctions1.Functions.Add;
  LFn.FunctionName := 'GetDateTime';
  LFn.Enabled := True;
  LFn.Description.Text := 'Returns the current system date and time in ISO 8601 format.';
  LFn.OnAction := FuncGetDateTime;
  LParam := LFn.Parameters.Add;
  LParam.Name := 'timezone';
  LParam.ParamType := ptString;
  LParam.Description.Text := 'Optional time zone (informational only).';
  LParam.Required := False;

  // 2) PlotSeries (schema with an array of points via RawSchemaJson)
  LFn := AiFunctions1.Functions.Add;
  LFn.FunctionName := 'PlotSeries';
  LFn.Enabled := True;
  LFn.Description.Text := 'Plots a time series in the chart panel. ' +
    'Takes a title and an array of points {date, value}.';
  LFn.RawSchemaJson :=
    '{"type":"object","properties":{' +
    '"title":{"type":"string","description":"Chart title"},' +
    '"points":{"type":"array","description":"Points of the time series",' +
    '"items":{"type":"object","properties":{' +
    '"date":{"type":"string","description":"Date or time in ISO 8601"},' +
    '"value":{"type":"number","description":"Numeric value of the point"}},' +
    '"required":["date","value"]}}},"required":["points"]}';
  LFn.OnAction := FuncPlotSeries;

  // connect the functions to the chat
  AiConn.AiFunctions := AiFunctions1;
end;

// =============================================================================
//  Providers and models
// =============================================================================
procedure TFormMain.InitProviders;
var
  List: TStringList;
begin
  try
    List := AiConn.GetDriversNames;
    try
      List.Sort;
      ComboDriver.Items.Assign(List);
      if ComboDriver.Items.Count > 0 then
      begin
        ComboDriver.ItemIndex := 0;
        ComboDriverChange(ComboDriver);
      end;
    finally
      List.Free;
    end;
  except
    on E: Exception do
      AddLog('Could not load the providers: ' + E.Message);
  end;
end;

procedure TFormMain.ComboDriverChange(Sender: TObject);
var
  List: TStringList;
begin
  if not Assigned(ComboDriver.Selected) then
    Exit;

  AiConn.DriverName := Trim(ComboDriver.Selected.Text);
  // tools through the typed channel (not through Params) and streaming
  AiConn.Tool_Active := True;
  AiConn.Params.Values['Asynchronous'] := 'True';
  // the chat is a TMemo: without Markdown, the ** would show as is
  AiConn.SystemPrompt.Text := 'Answer in English, briefly and in plain text, without Markdown.';

  try
    List := AiConn.GetModels;
    try
      List.Sort;
      ComboModel.Items.Assign(List);
      if ComboModel.Items.Count > 0 then
        ComboModel.ItemIndex := 0;
    finally
      List.Free;
    end;
  except
    on E: Exception do
      AddLog('Could not load the models of ' + AiConn.DriverName + ': ' + E.Message);
  end;
end;

// =============================================================================
//  Sending the prompt (with optional RAG)
// =============================================================================
procedure TFormMain.BtnSendClick(Sender: TObject);
var
  LPrompt, LContext, LFinal: string;
begin
  LPrompt := Trim(MemoPrompt.Lines.Text);
  if LPrompt = '' then
    Exit;

  if Assigned(ComboModel.Selected) then
    AiConn.Model := Trim(ComboModel.Selected.Text);

  // RAG: retrieve local context and put it before the prompt
  LFinal := LPrompt;
  if ChkUseRAG.IsChecked then
  begin
    try
      LContext := RAG.SearchText(LPrompt, 5, 0.3);
      if Trim(LContext) <> '' then
      begin
        LFinal := 'Use the following CONTEXT (retrieved from the local database) to answer.' + sLineBreak +
          '--- CONTEXT ---' + sLineBreak + LContext + sLineBreak +
          '--- QUESTION ---' + sLineBreak + LPrompt;
        AddLog('RAG: context retrieved (' + Length(LContext).ToString + ' chars).');
      end
      else
        AddLog('RAG: no relevant matches.');
    except
      on E: Exception do
        AddLog('RAG error: ' + E.Message);
    end;
  end;

  ChatAppend('You: ' + LPrompt + sLineBreak + 'AI: ');
  MemoPrompt.Lines.Clear;
  BtnSend.Enabled := False;

  TTask.Run(
    procedure
    begin
      try
        AiConn.AddMessageAndRun(LFinal, 'user', []);
      except
        on E: Exception do
          TThread.Queue(nil,
            procedure
            begin
              AddLog('Error while sending: ' + E.Message);
              BtnSend.Enabled := True;
            end);
      end;
    end);
end;

// =============================================================================
//  Loading documents into RAG (SQLite)
// =============================================================================
procedure TFormMain.BtnLoadRAGClick(Sender: TObject);
var
  Dlg: TOpenDialog;
  LText: string;
  N: Integer;
begin
  // if the prompt has text, index it; otherwise open a .txt file
  LText := Trim(MemoPrompt.Lines.Text);
  if LText = '' then
  begin
    Dlg := TOpenDialog.Create(Self);
    try
      Dlg.Filter := 'Text (*.txt;*.md)|*.txt;*.md|All (*.*)|*.*';
      if not Dlg.Execute then
        Exit;
      LText := TFile.ReadAllText(Dlg.FileName, TEncoding.UTF8);
    finally
      Dlg.Free;
    end;
  end;

  if Trim(LText) = '' then
    Exit;

  try
    N := RAG.AddItemsFromPlainText(LText, nil, 512, 20);
    AddLog(Format('RAG: %d chunks indexed in SQLite.', [N]));
    MemoPrompt.Lines.Clear;
  except
    on E: Exception do
      AddLog('RAG: indexing error: ' + E.Message + ' (check OPENAI_API_KEY for embeddings)');
  end;
end;

// =============================================================================
//  Chat events
// =============================================================================
procedure TFormMain.AiConnReceiveData(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSONObject; aRole, aText: string);
begin
  if aText = '' then
    Exit;
  TThread.Queue(nil,
    procedure
    begin
      MemoChat.Lines.Text := MemoChat.Lines.Text + aText;
      MemoChat.GoToTextEnd;
    end);
end;

procedure TFormMain.AiConnReceiveDataEnd(const Sender: TObject; aMsg: TAiChatMessage; aResponse: TJSONObject; aRole, aText: string);
begin
  TThread.Queue(nil,
    procedure
    begin
      // in synchronous mode aText carries the complete answer; in async mode it
      // was already painted in OnReceiveData, so we only close the turn.
      if (MemoChat.Lines.Text <> '') and (aText <> '') and
         (Pos(aText, MemoChat.Lines.Text) = 0) then
        MemoChat.Lines.Text := MemoChat.Lines.Text + aText;

      ChatAppend(sLineBreak + sLineBreak);
      // Prompt_tokens are only the new tokens; the cached ones come separately
      if Assigned(aMsg) then
        AddLog(Format('Tokens -> prompt:%d (cache:%d)  completion:%d  total:%d  (%s)',
          [aMsg.Prompt_tokens + aMsg.Cached_tokens + aMsg.Cache_write_tokens, aMsg.Cached_tokens,
           aMsg.Completion_tokens, aMsg.Total_tokens, aMsg.Model]));
      BtnSend.Enabled := True;
    end);
end;

procedure TFormMain.AiConnError(Sender: TObject; const ErrorMsg: string; AException: Exception; const AResponse: IHTTPResponse);
begin
  TThread.Queue(nil,
    procedure
    begin
      AddLog('ERROR: ' + ErrorMsg);
      BtnSend.Enabled := True;
    end);
end;

// =============================================================================
//  Functions (tools) called by the AI
// =============================================================================
procedure TFormMain.FuncGetDateTime(Sender: TObject; FunctionAction: TFunctionActionItem; FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
var
  LNow: string;
begin
  LNow := FormatDateTime('yyyy-mm-dd"T"hh:nn:ss', Now);
  ToolCall.Response := LNow;
  // The log is written later, on the main thread: with the copied value, not with
  // ToolCall (by then the chat may have freed it and the log came out empty)
  TThread.Queue(nil,
    procedure
    begin
      AddLog('Tool GetDateTime -> ' + LNow);
    end);
  Handled := True;
end;

procedure TFormMain.FuncPlotSeries(Sender: TObject; FunctionAction: TFunctionActionItem; FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
var
  jObj: TJSONObject;
  jPoints: TJSONArray;
  LTitle: string;
  LCount: Integer;
begin
  Handled := True;
  jObj := TJSONObject.ParseJSONValue(ToolCall.Arguments) as TJSONObject;
  if not Assigned(jObj) then
  begin
    ToolCall.Response := 'Error: invalid JSON arguments.';
    Exit;
  end;
  try
    LTitle := '';
    jObj.TryGetValue<string>('title', LTitle);
    if not jObj.TryGetValue<TJSONArray>('points', jPoints) or (jPoints.Count = 0) then
    begin
      ToolCall.Response := 'Error: no points were received to plot.';
      Exit;
    end;

    LCount := jPoints.Count;
    // Plot on the main thread (it touches the UI)
    TThread.Synchronize(nil,
      procedure
      var
        k: Integer;
        po: TJSONObject;
        d: string;
        v: Double;
      begin
        FSeries.Clear;
        if LTitle <> '' then
        begin
          FSeries.Title := LTitle;
          Chart1.Title.Text.Text := LTitle;
        end;
        for k := 0 to jPoints.Count - 1 do
        begin
          if not(jPoints.Items[k] is TJSONObject) then
            Continue;
          po := jPoints.Items[k] as TJSONObject;
          d := '';
          po.TryGetValue<string>('date', d);
          v := 0;
          po.TryGetValue<Double>('value', v);
          FSeries.AddXY(ParseDate(d, k), v);
        end;
        Chart1.BottomAxis.DateTimeFormat := CHART_DT_FMT;
        Tab.ActiveTab := tabChart;
        AddLog(Format('Tool PlotSeries -> %d points. "%s"', [LCount, LTitle]));
      end);

    ToolCall.Response := Format('OK, chart generated with %d points.', [LCount]);
  finally
    jObj.Free;
  end;
end;

// =============================================================================
//  Automatic test (used to record the series videos)
// =============================================================================
procedure TFormMain.StartTest;
var
  I, K: Integer;
  Arg, Value: string;
begin
  I := 1;
  while I <= ParamCount do
  begin
    Arg := ParamStr(I);
    if I < ParamCount then
      Value := ParamStr(I + 1)
    else
      Value := '';
    if SameText(Arg, '--driver') then
    begin
      K := ComboDriver.Items.IndexOf(Value);
      if K >= 0 then
        ComboDriver.ItemIndex := K;   // OnChange loads the provider's models
      Inc(I);
    end
    else if SameText(Arg, '--model') then
    begin
      K := ComboModel.Items.IndexOf(Value);
      if K < 0 then
        K := ComboModel.Items.Add(Value);
      ComboModel.ItemIndex := K;
      Inc(I);
    end
    else if SameText(Arg, '--pause') then
    begin
      FPauseMs := StrToIntDef(Value, 0);
      Inc(I);
    end
    else if SameText(Arg, '--size') then
    begin
      ClientWidth := StrToIntDef(Value.Split(['x'])[0], ClientWidth);
      ClientHeight := StrToIntDef(Value.Split(['x'])[1], ClientHeight);
      Inc(I);
    end
    else if SameText(Arg, '--marks') then
    begin
      FMarks := Value;
      Inc(I);
    end
    else if SameText(Arg, '--typing') then
      FTyping := True
    else if not SameText(Arg, '--test') then
    begin
      if not Assigned(FTest) then
        FTest := TStringList.Create;
      FTest.Add(Arg);
    end;
    Inc(I);
  end;
  if not Assigned(FTest) then
    Exit;
  MemoPrompt.Lines.Clear;
  FTurnEnd := TThread.GetTickCount + 1500;
  FTestTimer := TTimer.Create(Self);
  FTestTimer.Interval := 50;
  FTestTimer.OnTimer := TestStep;
end;

procedure TFormMain.TestStep(Sender: TObject);
var
  Question: string;
begin
  // Sends each question as if the user typed it, one after another
  if not BtnSend.Enabled then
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

  // "@rag file": the text shows in the prompt for a moment, is indexed as with
  // the button, and "Use RAG" stays checked for the next questions
  if FRAGLoad <> 0 then
  begin
    if TThread.GetTickCount < FRAGLoad then
      Exit;
    FRAGLoad := 0;
    BtnLoadRAGClick(BtnLoadRAG);
    ChkUseRAG.IsChecked := True;
    Tab.ActiveTab := tabLog;
    Mark('rag' + IntToStr(FTurn));
    FTurnEnd := TThread.GetTickCount;
    Exit;
  end;

  if FTypingText <> '' then
  begin
    if FTypedChars < FTypingText.Length then
    begin
      Inc(FTypedChars);
      MemoPrompt.Lines.Text := FTypingText.Substring(0, FTypedChars);
    end
    else if Int64(TThread.GetTickCount) - Int64(FTurnEnd) > 700 then
    begin
      FTypingText := '';
      Mark('send' + IntToStr(FTurn));
      BtnSendClick(BtnSend);
    end;
    Exit;
  end;

  if Int64(TThread.GetTickCount) - Int64(FTurnEnd) < FPauseMs then
    Exit;
  if FTest.Count = 0 then
  begin
    FTestTimer.Enabled := False;
    Close;
    Exit;
  end;
  Question := FTest[0];
  FTest.Delete(0);
  Inc(FTurn);
  Mark('q' + IntToStr(FTurn));
  if Question.StartsWith('@rag ') then
  begin
    MemoPrompt.Lines.Text := TFile.ReadAllText(Question.Substring(5).Trim, TEncoding.UTF8);
    FRAGLoad := TThread.GetTickCount + 2500;
  end
  else if FTyping then
  begin
    FTypingText := Question;
    FTypedChars := 0;
    MemoPrompt.Lines.Clear;
    FTurnEnd := TThread.GetTickCount + Cardinal(Question.Length) * 50;
  end
  else
  begin
    MemoPrompt.Lines.Text := Question;
    Mark('send' + IntToStr(FTurn));
    BtnSendClick(BtnSend);
  end;
end;

procedure TFormMain.Mark(const AName: string);
begin
  // UTC time in ms: grabar_ventana.py turns it into video seconds (tiempos.json)
  if FMarks <> '' then
    TFile.AppendAllText(FMarks, Format('%s'#9'%d'#13#10,
      [AName, Round((TTimeZone.Local.ToUniversalTime(Now) - UnixDateDelta) * MSecsPerDay)]));
end;

// =============================================================================
//  Helpers
// =============================================================================
procedure TFormMain.AddLog(const S: string);
begin
  if not Assigned(MemoLog) then
    Exit;
  MemoLog.Lines.Add(FormatDateTime('hh:nn:ss', Now) + '  ' + S);
  MemoLog.GoToTextEnd;
end;

procedure TFormMain.ChatAppend(const S: string);
begin
  MemoChat.Lines.Text := MemoChat.Lines.Text + S;
  MemoChat.GoToTextEnd;
end;

function TFormMain.ParseDate(const S: string; aIndex: Integer): TDateTime;
var
  d: TDateTime;
begin
  // ReturnUTC = True: the date as it arrives. With False it was converted to local
  // time and "2026-10-19" landed on the 18th at 19:00 (UTC-5)
  if (S <> '') and TryISO8601ToDate(S, d, True) then
    Exit(d);
  if (S <> '') and TryStrToDateTime(S, d) then
    Exit(d);
  if (S <> '') and TryStrToDate(S, d) then
    Exit(d);
  // fallback: consecutive days starting today
  Result := Trunc(Now) + aIndex;
end;

end.
