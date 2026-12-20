// MIT License
//
// Copyright (c) <year> <copyright holders>
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in
// all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
// THE SOFTWARE.
//
// Nombre: Gustavo Enr?quez
// Redes Sociales:
// - Email: gustavoeenriquez@gmail.com

// - Telegram: https://t.me/MakerAi_Suite_Delphi
// - Telegram: https://t.me/MakerAi_Delphi_Suite_English

// - LinkedIn: https://www.linkedin.com/in/gustavo-enriquez-3937654a/
// - Youtube: https://www.youtube.com/@cimamaker3945
// - GitHub: https://github.com/gustavoeenriquez/


// -----------------------------------------------------------------------------
// CITATIONS (RAG Nativo) - Estado de implementaci?n
// -----------------------------------------------------------------------------
// 1. Core: TAiMediaFile.EnableCitations, Title, Context  [COMPLETADO]
// 2. Core: TAiMsgCitation, TAiMsgCitations en TAiChatMessage  [COMPLETADO]
// 3. Claude.GetMessages: Inyectar "citations": {"enabled": true}  [COMPLETADO]
// 4. Claude.ProcessStreamChunk: Captura citations_delta  [YA FUNCIONABA]
// 5. Claude.ParseChat: Parsear char_location, page_location, etc.  [COMPLETADO]
// Ref: https://docs.anthropic.com/en/docs/build-with-claude/citations
// -----------------------------------------------------------------------------
// ------ Herramientas que no se implementar?n por ahora --------------------
// 1. https://platform.claude.com/docs/es/agents-and-tools/tool-use/code-execution-tool
// 2. https://platform.claude.com/docs/es/agents-and-tools/tool-use/fine-grained-tool-streaming
// 3.




// https://platform.claude.com/docs/en/intro
// https://platform.claude.com/docs/en/api/beta/messages/create  //api de la ?ltima implementaci?n {/beta/}

unit uMakerAi.Chat.Claude;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  System.Threading, System.Variants, System.Net.Mime, System.IOUtils,
  System.Generics.Collections, System.NetEncoding, System.JSON,
  System.StrUtils, System.Net.URLClient, System.Net.HttpClient,
  System.Net.HttpClientComponent, REST.JSON, REST.Types, REST.Client,
{$IF CompilerVersion < 35}
  uJSONHelper,
{$ENDIF}
  uMakerAi.ParamsRegistry, uMakerAi.Chat, uMakerAi.Tools.Functions, uMakerAi.Core,
  uMakerAi.Utils.CodeExtractor, uMakerAi.Chat.Messages;

type

  // --- Clases para Gesti?n de Contexto (Context Editing) ---

  TClaudeContextTrigger = class
  public
    TriggerType: string; // Por defecto 'input_tokens'
    Value: Integer;
    constructor Create(aValue: Integer; aType: string = 'input_tokens');
  end;

  TClaudeContextEdit = class
  public
    EditType: string; // 'clear_tool_uses_20250919'
    Trigger: TClaudeContextTrigger;
    Keep_ToolUses: Integer;
    ClearAtLeast_InputTokens: Integer;
    constructor Create;
    destructor Destroy; override;
    function ToJSONObject: TJSONObject;
  end;

  TClaudeContextConfig = class
  private
    FEdits: TObjectList<TClaudeContextEdit>;
  public
    constructor Create;
    destructor Destroy; override;
    // Agrega una regla para limpiar herramientas cuando se alcanzan X tokens
    procedure AddRule_ClearTools(TriggerTokens: Integer; KeepCount: Integer = 0; ClearAtLeast: Integer = 0);
    function ToJSONObject: TJSONObject;
    function IsEmpty: Boolean;
    procedure Clear;
  end;

  // --- Clase auxiliar para procesar bloques en Streaming ---

  TClaudeStreamContentBlock = class
  public
    BlockType: string; // 'text', 'tool_use', 'thinking', 'redacted_thinking'
    TextContent: TStringBuilder;
    JsonContent: TStringBuilder; // Para acumular argumentos JSON parciales
    ToolFunction: TAiToolsFunction;
    Signature: TStringBuilder;
    CitationsBuffer: TJSonArray;
    ExtraData: TJSONObject;
    constructor Create;
    destructor Destroy; override;
  end;



  // --- Clase Principal del Chat Claude ---

  TAiClaudeChat = Class(TAiChat)
  Private
    FStreamResponseMsg: TAiChatMessage;
    // Cache del message_start del stream (ver el comentario en su lectura)
    FStreamCacheRead: Integer;
    FStreamCacheWrite: Integer;
    FStreamContentBlocks: TObjectDictionary<Integer, TClaudeStreamContentBlock>;
    FStreamBuffer: TStringBuilder;
    FStreamLastEventType: string;

    // Nuevas funcionalidades
    FEnableMemory: Boolean;
    FEnableThinking: Boolean;
    FThinkingBudget: Integer;
    FThinkingDisplay: string;
    FContextConfig: TClaudeContextConfig;
    FCacheSystemPrompt: Boolean;
    FCacheTTL: String;
    // Fase ago 2026
    FFastMode: Boolean;             // speed:"fast" — solo opus-5/fable-5-2/mythos-5-2
    FWebSearchBasic: Boolean;       // web_search_20250305 tambien en 4.6+ (sin code_execution inyectado)
    FEnableCompaction: Boolean;     // compaction server-side (beta)
    FRefusalFallbackModel: string;  // fallbacks server-side ante refusal
    // Bloques compaction recibidos, por mensaje assistant: deben reenviarse
    // integros para que el API reemplace el historial compactado
    FCompactionBlocks: TDictionary<TAiChatMessage, string>;
    FCacheCount: Integer; // breakpoints cache_control usados en el request actual (max 4 en la API)
    FCacheCtxActive: Boolean; // cacheo de contexto activo en este request (system/tools/ultimo turno)
    FServiceTier: String;

    function GetToolJson(aToolFormat: TToolFormat): TJSonArray;
    function GetDynamicHeaders: TNetHeaders; // Construye headers Beta din?micamente
    function GetFileHeaders: TNetHeaders;
    procedure ClearStreamState;
    procedure ProcessStreamChunk(const AChunk: string);

    procedure SetEnableMemory(const Value: Boolean);
    procedure SetEnableThinking(const Value: Boolean);
    procedure SetThinkingBudget(const Value: Integer);

  Protected
    Procedure OnInternalReceiveData(const Sender: TObject; AContentLength, AReadCount: Int64; var AAbort: Boolean); Override;
    Function InternalAddMessage(aMsg: TAiChatMessage): TAiChatMessage; Overload; Override;

    Function InitChatCompletions: String; Override;
    Procedure ParseChat(jObj: TJSONObject; ResMsg: TAiChatMessage); Override;
    Function InternalRunCompletions(ResMsg, AskMsg: TAiChatMessage): String; Override;

    Function ExtractToolCallFromJson(jChoices: TJSonArray): TAiToolsFunctions; Override;
    procedure DoCallFunction(ToolCall: TAiToolsFunction); Override;

    function ExtractToolCallJson(jChoices: TJSonArray): TJSonArray;

  Public
    Constructor Create(Sender: TComponent); Override;
    Destructor Destroy; Override;

    Class Function GetModels(aApiKey: String; aUrl: String = ''): TStringList; Override;
    Function GetMessages: TJSonArray; Override;

    // --- Gesti?n de Archivos (File API) ---
    Function UploadFile(aMediaFile: TAiMediaFile): String; Override;
    Function DownLoadFile(aMediaFile: TAiMediaFile): String; Override;
    Function CheckFileState(aMediaFile: TAiMediaFile): String; Override;
    Function DeleteFile(aMediaFile: TAiMediaFile): String; Override;
    function RetrieveFile(aFileId: string): TAiMediaFile; Override;
    function RetrieveFileList: TAiMediaFiles; Override;
    Function UploadFileToCache(aMediaFile: TAiMediaFile; aTTL_Seconds: Integer = 3600): String; Override;
    function CreateMessageBatch(InputFileId: string): string; // Permite procesar los archivos subidos

    class function GetDriverName: string; Override;
    class procedure RegisterDefaultParams(Params: TStrings); Override;
    class function CreateInstance(Sender: TComponent): TAiChat; Override;

    // M?todo f?cil para configurar la limpieza autom?tica de contexto
    // TriggerTokens: A partir de cu?ntos tokens de entrada se activa la limpieza (ej. 20000)
    // KeepLast: Cu?ntas interacciones de herramientas recientes conservar (ej. 3)
    procedure ConfigureAutoContextClearing(TriggerTokens: Integer; KeepLast: Integer = 3);

    // Acceso a la configuraci?n de contexto
    property ContextConfig: TClaudeContextConfig read FContextConfig;

    // Permite cachear el System Prompt para ahorrar costos en instrucciones largas
    property CacheSystemPrompt: Boolean read FCacheSystemPrompt write FCacheSystemPrompt;
    property CacheTTL: String read FCacheTTL write FCacheTTL;

  Published
    property EnableMemory: Boolean read FEnableMemory write SetEnableMemory default False;
    property EnableThinking: Boolean read FEnableThinking write SetEnableThinking default False;
    property ThinkingBudget: Integer read FThinkingBudget write SetThinkingBudget default 1024;
    // thinking.display en el camino adaptativo (4.6+, familia 5): 'summarized' (por defecto) devuelve un
    // resumen del razonamiento en ReasoningContent; 'omitted' o '' (no se manda) lo dejan vacio en los modelos
    // donde omitted es el default (4.7+, familia 5, Haiku 5.5). El razonamiento se cobra igual en todos los casos.
    property ThinkingDisplay: string read FThinkingDisplay write FThinkingDisplay;
    Property ServiceTier: String read FServiceTier write FServiceTier;
    // Fast mode (research preview): ~2.5x mas tokens/segundo a 2x precio.
    // Solo claude-opus-5 / opus-5-5 / fable-5-2 / mythos-5-2 (en otros se ignora)
    property FastMode: Boolean read FFastMode write FFastMode default False;
    // Busqueda web BASICA (web_search_20250305) tambien en la familia 4.6+.
    // La dinamica (web_search_20260209) filtra resultados con codigo y por eso
    // Anthropic le suma su code_execution: ~6.000 tokens de entrada en CADA
    // llamada aunque no se busque nada. La basica no arrastra esa carga.
    property WebSearchBasic: Boolean read FWebSearchBasic write FWebSearchBasic default False;
    // Compaction server-side (beta): al acercarse al limite de contexto el
    // API resume el historial antiguo automaticamente. El driver preserva y
    // reenvia los bloques compaction en los turnos siguientes
    property EnableCompaction: Boolean read FEnableCompaction
      write FEnableCompaction default False;
    // Si los clasificadores declinan (stop_reason refusal en opus-5/fable),
    // el API reintenta la MISMA peticion en este modelo dentro de la misma
    // llamada (ej: 'claude-opus-4-8'). Vacio = sin fallback
    property RefusalFallbackModel: string read FRefusalFallbackModel
      write FRefusalFallbackModel;
  End;

procedure Register;

implementation

uses
  uMakerAi.Localization;

// Miembros de computer_toolset_20260801 (definida mas abajo; ParseChat la usa para
// decidir si un lote de tool calls va en serie)
function IsClaudeComputerToolName(const AName: string): Boolean; forward;

Const
  GlAIUrl = 'https://api.anthropic.com/v1/';
  CLAUDE_API_VERSION = '2023-06-01';

  // --- HEADERS BETA ACTUALIZADOS ---
  // Herramientas generales (se mantiene)
  BETA_HDR_TOOLS = 'tools-2024-05-16';
  // API de Archivos (se mantiene)
  BETA_HDR_FILES = 'files-api-2025-04-14';
  // Gesti?n de Contexto / Memoria (se mantiene)
  BETA_HDR_MEMORY = 'context-management-2025-06-27';
  // Thinking (se mantiene)
  BETA_HDR_THINKING = 'interleaved-thinking-2025-05-14';
  // Fase ago 2026
  BETA_HDR_FASTMODE = 'fast-mode-2026-02-01';             // speed:"fast" (opus-5/4.8, research preview)
  BETA_HDR_COMPACT  = 'compact-2026-01-12';               // compaction server-side
  BETA_HDR_FALLBACK = 'server-side-fallback-2026-06-01';  // fallbacks ante refusal
  // Code Execution (Actualizado seg?n lista de headers de la doc)
  BETA_HDR_CODE = 'code-execution-2025-05-22';
  // Computer Use: OBSOLETO. El tool actual es computer_toolset_20260801, que no
  // necesita beta header (el API acepta este y lo ignora). El anterior,
  // computer_20251124, ya no existe: el API lo rechaza para todos los modelos.
  // La constante se conserva por compatibilidad de codigo externo; no se envia.
  BETA_HDR_COMPUTER = 'computer-use-2025-11-24';
  // PDFs (Nuevo: Para asegurar soporte nativo si se env?a base64)
  BETA_HDR_PDFS = 'pdfs-2024-09-25';
  // Header para Structured Outputs (JSON Schema & Strict Tools)
  BETA_HDR_STRUCTURED_OUTPUTS = 'structured-outputs-2025-11-13';

procedure Register;
begin
  RegisterComponents('MakerAI', [TAiClaudeChat]);
end;


// =============================================================================
// Context Management Helper Classes
// =============================================================================

constructor TClaudeContextTrigger.Create(aValue: Integer; aType: string);
begin
  Value := aValue;
  TriggerType := aType;
end;

constructor TClaudeContextEdit.Create;
begin
  EditType := 'clear_tool_uses_20250919';
  Trigger := nil;
  Keep_ToolUses := 0;
  ClearAtLeast_InputTokens := 0;
end;

destructor TClaudeContextEdit.Destroy;
begin
  Trigger.Free;
  inherited;
end;

function TClaudeContextEdit.ToJSONObject: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('type', EditType);

  if Assigned(Trigger) then
  begin
    var
    jTrigger := TJSONObject.Create;
    jTrigger.AddPair('type', Trigger.TriggerType);
    jTrigger.AddPair('value', TJSONNumber.Create(Trigger.Value));
    Result.AddPair('trigger', jTrigger);
  end;

  if Keep_ToolUses > 0 then
  begin
    var
    jKeep := TJSONObject.Create;
    jKeep.AddPair('type', 'tool_uses');
    jKeep.AddPair('value', TJSONNumber.Create(Keep_ToolUses));
    Result.AddPair('keep', jKeep);
  end;

  if ClearAtLeast_InputTokens > 0 then
  begin
    var
    jClear := TJSONObject.Create;
    jClear.AddPair('type', 'input_tokens');
    jClear.AddPair('value', TJSONNumber.Create(ClearAtLeast_InputTokens));
    Result.AddPair('clear_at_least', jClear);
  end;
end;

procedure TClaudeContextConfig.Clear;
begin
  FEdits.Clear;
end;

constructor TClaudeContextConfig.Create;
begin
  FEdits := TObjectList<TClaudeContextEdit>.Create(True);
end;

destructor TClaudeContextConfig.Destroy;
begin
  FEdits.Free;
  inherited;
end;

procedure TClaudeContextConfig.AddRule_ClearTools(TriggerTokens: Integer; KeepCount: Integer; ClearAtLeast: Integer);
var
  Rule: TClaudeContextEdit;
begin
  Rule := TClaudeContextEdit.Create;
  Rule.Trigger := TClaudeContextTrigger.Create(TriggerTokens);
  Rule.Keep_ToolUses := KeepCount;
  Rule.ClearAtLeast_InputTokens := ClearAtLeast;
  FEdits.Add(Rule);
end;

function TClaudeContextConfig.IsEmpty: Boolean;
begin
  Result := FEdits.Count = 0;
end;

function TClaudeContextConfig.ToJSONObject: TJSONObject;
var
  jArr: TJSonArray;
  Edit: TClaudeContextEdit;
begin
  if IsEmpty then
    Exit(nil);

  Result := TJSONObject.Create;
  jArr := TJSonArray.Create;
  for Edit in FEdits do
    jArr.Add(Edit.ToJSONObject);

  Result.AddPair('edits', jArr);
end;

// =============================================================================
// Streaming Helper Classes
// =============================================================================

constructor TClaudeStreamContentBlock.Create;
begin
  TextContent := TStringBuilder.Create;
  JsonContent := TStringBuilder.Create;
  Signature := TStringBuilder.Create;
  CitationsBuffer := TJSonArray.Create;
  ExtraData := TJSONObject.Create;
  ToolFunction := nil;
end;

destructor TClaudeStreamContentBlock.Destroy;
begin
  TextContent.Free;
  JsonContent.Free;
  ToolFunction.Free;
  Signature.Free;
  CitationsBuffer.Free;
  ExtraData.Free;
  inherited;
end;


// =============================================================================
// TAiClaudeChat Implementation
// =============================================================================

class function TAiClaudeChat.GetDriverName: string;
Begin
  Result := 'Claude';
End;

class procedure TAiClaudeChat.RegisterDefaultParams(Params: TStrings);
Begin
  Params.Clear;
  Params.Add('ApiKey=@CLAUDE_API_KEY');
  Params.Add('Model=claude-haiku-5-5');
  Params.Add('Max_Tokens=16000');
  Params.Add('URL=https://api.anthropic.com/v1/');
End;

class function TAiClaudeChat.CreateInstance(Sender: TComponent): TAiChat;
Begin
  Result := TAiClaudeChat.Create(Sender);
End;

function TAiClaudeChat.CreateMessageBatch(InputFileId: string): string;
var
  Client: TNetHTTPClient;
  Headers: TNetHeaders;
  ReqStream: TStringStream;
  Res: IHTTPResponse;
  jReq, jRes: TJSONObject;
begin
  if InputFileId.IsEmpty then
    raise Exception.Create(AiStr('chat.input_file_id_required'));

  Client := TNetHTTPClient.Create(Nil);
  try
    // Headers espec?ficos para Batches
    Headers := [TNetHeader.Create('x-api-key', ApiKey), TNetHeader.Create('anthropic-version', CLAUDE_API_VERSION), TNetHeader.Create('anthropic-beta', 'message-batches-2024-09-24'), // Header obligatorio para Batches
    TNetHeader.Create('content-type', 'application/json')];

    // Construir el body
    jReq := TJSONObject.Create;
    try
      jReq.AddPair('input_file_id', InputFileId);
      jReq.AddPair('endpoint', '/v1/messages');

      ReqStream := TStringStream.Create(jReq.ToJSON, TEncoding.UTF8);
    finally
      jReq.Free;
    end;

    try
      Res := Client.Post(Url + 'messages/batches', ReqStream, nil, Headers);

      if Res.StatusCode = 200 then
      begin
        jRes := TJSONObject.ParseJSONValue(Res.ContentAsString) as TJSONObject;
        try
          Result := jRes.GetValue<string>('id'); // Guardar este ID para consultar estado luego
        finally
          jRes.Free;
        end;
      end
      else
        raise Exception.CreateFmt(AiStr('chat.batch_create_error'), [Res.StatusCode, Res.ContentAsString]);
    finally
      ReqStream.Free;
    end;
  finally
    Client.Free;
  end;
end;

constructor TAiClaudeChat.Create(Sender: TComponent);
begin
  inherited;
  ApiKey := '@CLAUDE_API_KEY';
  // OnReceiveData lo asigna la base (TAiChat.ClientReceiveData -> OnInternalReceiveData
  // virtual); reasignarlo aqui saltaba la marca de peticion en vuelo del destructor
  // Vía propiedad (no FClient directo) para que FResponseTimeOut quede consistente.
  // 300s: con code_execution nativo Anthropic ejecuta server-side y no envía ni un
  // byte hasta terminar (generar un Office tarda 50-70s; 60s cortaba a la mitad).
  ResponseTimeOut := 300000;

  FStreamContentBlocks := TObjectDictionary<Integer, TClaudeStreamContentBlock>.Create([doOwnsValues]);
  FStreamBuffer := TStringBuilder.Create;
  FStreamResponseMsg := nil;
  FContextConfig := TClaudeContextConfig.Create;
  FCompactionBlocks := TDictionary<TAiChatMessage, string>.Create;

  // Valores por defecto
  // claude-haiku-5-5 desde v4.1.1 (antes claude-haiku-4-5-20251001): 10x mas
  // barato ($0.10/$0.50) y 1M de contexto. Razona por defecto (effort medium)
  // y el razonamiento cuenta en max_tokens: 16000, igual que el registro
  // (con 4096 una respuesta larga podia quedarse sin texto).
  Model := 'claude-haiku-5-5';
  Max_tokens := 16000;
  Url := GlAIUrl;
  FEnableMemory := False;
  FEnableThinking := False;
  FThinkingBudget := 1024;
  FThinkingDisplay := 'summarized';

  FCacheSystemPrompt := False;

end;

destructor TAiClaudeChat.Destroy;
begin
  ClearStreamState;
  FStreamContentBlocks.Free;
  FStreamBuffer.Free;
  FContextConfig.Free;
  FCompactionBlocks.Free;
  inherited;
end;

// --- Property Setters ---

procedure TAiClaudeChat.SetEnableMemory(const Value: Boolean);
begin
  FEnableMemory := Value;
  // Solo si cambia: asignar ModelCaps lo fija (UserFields) aunque sea igual
  if Value <> (cap_Memory in ModelConfig.ModelCaps) then
    if Value then
      ModelConfig.ModelCaps := ModelConfig.ModelCaps + [cap_Memory]
    else
      ModelConfig.ModelCaps := ModelConfig.ModelCaps - [cap_Memory];
end;

procedure TAiClaudeChat.SetEnableThinking(const Value: Boolean);
begin
  FEnableThinking := Value;
end;

procedure TAiClaudeChat.SetThinkingBudget(const Value: Integer);
begin
  FThinkingBudget := Value;
end;

// --- Header Generation ---

// Familias de modelos segun la superficie de thinking del API (ago 2026):
// - Adaptive-only (opus 4.7/4.8, familia 5: opus/sonnet/fable/mythos):
//   budget_tokens y temperature/top_p/top_k devuelven 400. Thinking se pide
//   con {type:"adaptive"} y la profundidad con output_config.effort.
// - 4.6 (opus/sonnet): adaptive recomendado (budget deprecado pero funcional),
//   sampling permitido, effort GA.
// - Legacy (<=4.5, haiku): thinking {enabled, budget_tokens} clasico.
function IsClaudeAdaptiveOnly(const AModel: string): Boolean;
begin
  Result := AModel.StartsWith('claude-opus-4-7') or
            AModel.StartsWith('claude-opus-4-8') or
            AModel.StartsWith('claude-opus-5') or
            AModel.StartsWith('claude-sonnet-5') or
            AModel.StartsWith('claude-fable') or
            AModel.StartsWith('claude-mythos') or
            AModel.StartsWith('claude-haiku-5');
end;

function IsClaude46(const AModel: string): Boolean;
begin
  Result := AModel.StartsWith('claude-opus-4-6') or
            AModel.StartsWith('claude-sonnet-4-6');
end;

// Fast mode (speed:"fast"): opus-5 (y 5.5) y, desde nov 2026, fable-5-2 /
// mythos-5-2 (GA, sin beta; aceptan igual el header que manda el driver).
// En fable-5-1 y anteriores no existe. opus-4-8 lo perdio el 2026-11-30: desde
// entonces speed da 400 ("does not support the `speed` parameter", verificado
// dic 12/2026), asi que ya no se manda y el modelo corre a velocidad normal.
function IsClaudeFastCapable(const AModel: string): Boolean;
begin
  Result := AModel.StartsWith('claude-opus-5') or
            AModel.StartsWith('claude-fable-5-2') or
            AModel.StartsWith('claude-mythos-5-2');
end;

// Mensajes {role:"system"} dentro de messages[] (mid-conversation, preservan
// el prompt cache): opus-5 (y 5.5), opus-4-8, fable, mythos, sonnet-5-5 y
// haiku-5-5. NO sonnet-5 a secas.
function IsClaudeMidSystemCapable(const AModel: string): Boolean;
begin
  Result := AModel.StartsWith('claude-opus-5') or
            AModel.StartsWith('claude-opus-4-8') or
            AModel.StartsWith('claude-fable') or
            AModel.StartsWith('claude-mythos') or
            AModel.StartsWith('claude-sonnet-5-5') or
            AModel.StartsWith('claude-haiku-5');
end;

// Haiku 5.5 tiene clasificadores (refusal) pero NO fallback server-side: una
// lista de fallbacks devuelve 400. Ahi se omite el parametro y su beta.
function IsClaudeFallbackCapable(const AModel: string): Boolean;
begin
  Result := not AModel.StartsWith('claude-haiku-5');
end;

// Haiku 5.5 SI acepta thinking {type:"disabled"} (con effort high o menor; sin
// effort va en medium). Opus 5.5, Sonnet 5.5 y Fable lo rechazan con 400. Sin
// esto "none" se pedia como effort low y Haiku razonaba ~900 tokens por
// llamada para devolver un JSON de 250 (NER del anonimizador, oct 2026).
function IsClaudeThinkingOffCapable(const AModel: string): Boolean;
begin
  Result := AModel.StartsWith('claude-haiku-5');
end;

// Forzar una tool (tool_choice "any" o {type:"tool"}) devuelve 400 en la
// generacion de sep 2026: opus-5-5, sonnet-5-5, fable-5-1 y mythos-5-1, y en
// fable-5-2 / mythos-5-2 (nov 2026).
// Ahi se manda "auto" (el modelo sigue pudiendo llamarla) en lugar del error.
function IsClaudeNoForcedTool(const AModel: string): Boolean;
begin
  Result := AModel.StartsWith('claude-opus-5-5') or
            AModel.StartsWith('claude-sonnet-5-5') or
            AModel.StartsWith('claude-fable-5-1') or
            AModel.StartsWith('claude-mythos-5-1') or
            AModel.StartsWith('claude-fable-5-2') or
            AModel.StartsWith('claude-mythos-5-2');
end;

function TAiClaudeChat.GetDynamicHeaders: TNetHeaders;
var
  BetaFeatures: TList<string>;
begin
  // Headers base obligatorios
  Result := [TNetHeader.Create('x-api-key', ApiKey), TNetHeader.Create('anthropic-version', CLAUDE_API_VERSION), TNetHeader.Create('content-type', 'application/json')];

  BetaFeatures := TList<string>.Create;
  try
    // 1. Tools (General) - Se a?ade si hay herramientas activas
    if Tool_Active then
      BetaFeatures.Add(BETA_HDR_TOOLS);

    // 2. Memory & Context
    if FEnableMemory or (not FContextConfig.IsEmpty) then
      BetaFeatures.Add(BETA_HDR_MEMORY);

    // 3. Code Interpreter (Code Execution)
    if cap_CodeInterpreter in ModelConfig.ModelCaps then
      BetaFeatures.Add(BETA_HDR_CODE);

    // 4. Computer Use: computer_toolset_20260801 ya no requiere header beta.
    //    El antiguo 'computer-use-2025-11-24' se sigue aceptando pero se ignora.

    // 5. Thinking: el header interleaved-thinking solo aplica al camino legacy
    // con budget_tokens (<=4.5). En 4.6+ el thinking adaptativo integra el
    // interleaving automaticamente y el header sobra.
    var LBaseModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);
    if (FEnableThinking or (ModelConfig.ThinkingLevel <> tlDefault)) and
       (not IsClaudeAdaptiveOnly(LBaseModel)) and (not IsClaude46(LBaseModel)) then
      BetaFeatures.Add(BETA_HDR_THINKING);

    // 5b. Fase ago 2026: fast mode, compaction y fallbacks (betas)
    if FFastMode and IsClaudeFastCapable(LBaseModel) then
      BetaFeatures.Add(BETA_HDR_FASTMODE);
    if FEnableCompaction then
      BetaFeatures.Add(BETA_HDR_COMPACT);
    if (FRefusalFallbackModel <> '') and IsClaudeFallbackCapable(LBaseModel) then
      BetaFeatures.Add(BETA_HDR_FALLBACK);

    // 6. Prompt Caching: GA, ya no requiere beta header (antes 'prompt-caching-2024-07-31').

    // 7. PDFs
    // Agregamos soporte expl?cito para PDFs
    if (cap_Pdf in ModelConfig.ModelCaps) then
      BetaFeatures.Add(BETA_HDR_PDFS);

    // 8. Files API (CR?TICO)
    // Siempre anunciamos soporte de Files para el Auto-Upload
    BetaFeatures.Add(BETA_HDR_FILES);

    // Structured Outputs: Se activa si pedimos JSON Schema expl?cito
    // Opcionalmente tambi?n si Tool_Active es true para permitir "strict: true" en tools.
    if (Response_format = tiaChatRfJsonSchema) or Tool_Active then
      BetaFeatures.Add(BETA_HDR_STRUCTURED_OUTPUTS);

    // Construir header acumulado separando por comas
    if BetaFeatures.Count > 0 then
    begin
      // Eliminar duplicados por si acaso
      var
      UniqueBetas := TStringList.Create;
      try
        UniqueBetas.Duplicates := dupIgnore;
        UniqueBetas.Sorted := True;
        for var Beta in BetaFeatures do
          UniqueBetas.Add(Beta);

        var
        HeaderVal := string.Join(',', UniqueBetas.ToStringArray);
        Result := Result + [TNetHeader.Create('anthropic-beta', HeaderVal)];
      finally
        UniqueBetas.Free;
      end;
    end;

  finally
    BetaFeatures.Free;
  end;
end;

function TAiClaudeChat.GetFileHeaders: TNetHeaders;
begin
  Result := [TNetHeader.Create('x-api-key', ApiKey), TNetHeader.Create('anthropic-version', CLAUDE_API_VERSION), TNetHeader.Create('anthropic-beta', 'files-api-2025-04-14')];
end;


// --- Payload Construction ---

function TAiClaudeChat.InitChatCompletions: String;
Var
  AJSONObject, jToolChoice: TJSONObject;
  jArrTools, jArrStop: TJSonArray;
  JTools: TJSONObject;
  Lista: TStringList;
  I: Integer;
  LAsincronico: Boolean;
  Res, LModel: String;
  LIsAdaptiveThinking: Boolean;
  SystemPrompt: String;

  // Variables para iteraci?n de mensajes (Auto-Upload)
  LMsg: TAiChatMessage;
  LMedia: TAiMediaFile;

  // Variables para nuevas funcionalidades
  jOutputFormat, jMetaData: TJSONObject;
  jSchemaParsed: TJSONValue;
  LOutputConfig: TJSONObject; // output_config: format (json_schema) y/o effort

  // Variables auxiliares para Thinking
  LActualThinkingBudget: Integer;
  LIs46: Boolean;
begin
  LActualThinkingBudget := 0;
  LOutputConfig := nil;
  if User = '' then
    User := 'user';

  // 1. AUTO-UPLOAD
  for LMsg in Self.Messages do
  begin
    if (LMsg.Role = 'user') and (LMsg.MediaFiles.Count > 0) then
    begin
      for LMedia in LMsg.MediaFiles do
      begin
        if LMedia.IdFile.IsEmpty then
        begin
          if (cap_CodeInterpreter in ModelConfig.ModelCaps) or (not(LMedia.FileCategory in [Tfc_Image, Tfc_pdf])) then
          begin
            try
              UploadFile(LMedia);
            except
              on E: Exception do LogDebug('Auto-Upload error: ' + E.Message);
            end;
          end;
        end;
      end;
    end;
  end;

  LModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);
  if LModel = '' then
    LModel := 'claude-haiku-5-5';

  // Clasificacion por familia (ver IsClaudeAdaptiveOnly / IsClaude46 arriba):
  // adaptive-only = 4.7/4.8/5 (budget y sampling devuelven 400); 4.6 = adaptive
  // recomendado; resto = camino legacy con budget_tokens.
  LIsAdaptiveThinking := IsClaudeAdaptiveOnly(LModel);
  LIs46 := IsClaude46(LModel);

  // ---------------------------------------------------------------------------
  // 2. C?LCULO DE THINKING BUDGET (solo camino legacy <=4.5)
  // ---------------------------------------------------------------------------
  if ModelConfig.ThinkingLevel <> tlDefault then
    FEnableThinking := True;

  if FEnableThinking and (not LIsAdaptiveThinking) and (not LIs46) then
  begin
    // Asignar presupuesto seg?n el nivel elegido o usar el manual
    case ModelConfig.ThinkingLevel of
      tlLow:
        LActualThinkingBudget := 2048; // R?pido, poco profundo
      tlMedium:
        LActualThinkingBudget := 8192; // Est?ndar razonable
      tlHigh:
        LActualThinkingBudget := 16384; // Profundo (Cuidado con costos)
    else
      LActualThinkingBudget := FThinkingBudget; // Valor manual
    end;

    // Validaci?n de m?nimos API (1024)
    if LActualThinkingBudget < 1024 then
      LActualThinkingBudget := 1024;

    // Validaci?n de MaxTokens: Debe ser estrictamente mayor que el budget
    // Le damos un margen para que pueda escribir la respuesta final
    if Max_tokens <= LActualThinkingBudget then
      Max_tokens := LActualThinkingBudget + 4096;
  end;

  LAsincronico := Self.Asynchronous;
  FClient.Asynchronous := LAsincronico;

  AJSONObject := TJSONObject.Create;
  Lista := TStringList.Create;
  Try
    AJSONObject.AddPair('model', LModel);

    // 3. SYSTEM PROMPT
    // Contador de breakpoints cache_control para este request (la API permite max 4).
    // Orden de prefijo: tools -> system -> messages. Reservamos los slots de system y
    // tools antes de construir messages para que tengan prioridad sobre los mensajes.
    FCacheCount := 0;
    // Caching del contexto estable activo si el usuario puso CacheSystemPrompt (Claude)
    // o el flag portable CacheContext (base).
    var
    LDoCache: Boolean := FCacheSystemPrompt or CacheContext;
    FCacheCtxActive := LDoCache; // visible para GetMessages (auto-cache del ultimo turno)
    SystemPrompt := Self.PrepareSystemMsg;
    if SystemPrompt <> '' then
    begin
      if LDoCache then
      begin
        var
        jSysArr := TJSonArray.Create;
        var
        jSysBlock := TJSONObject.Create;
        jSysBlock.AddPair('type', 'text');
        jSysBlock.AddPair('text', SystemPrompt);

        var
        jCache := TJSONObject.Create;
        jCache.AddPair('type', 'ephemeral');
        if FCacheTTL <> '' then
          jCache.AddPair('ttl', FCacheTTL);
        jSysBlock.AddPair('cache_control', jCache);
        Inc(FCacheCount); // breakpoint de system (cachea tools+system por el orden de prefijo)

        jSysArr.Add(jSysBlock);
        AJSONObject.AddPair('system', jSysArr);
      end
      else
        AJSONObject.AddPair('system', SystemPrompt);
    end;

    // Reserva del slot de tools: si el cacheo esta activo, las definiciones de tools
    // se cachean (breakpoint en el ultimo tool, mas abajo). Se reserva aqui para que
    // los mensajes no consuman ese slot.
    if LDoCache then
      Inc(FCacheCount);

    AJSONObject.AddPair('max_tokens', TJSONNumber.Create(Max_tokens));
    AJSONObject.AddPair('messages', GetMessages);

    // 4. JSON OUTPUT (STRUCTURED OUTPUTS)
    if (Response_format = tiaChatRfJsonSchema) then
    begin
      if (JsonSchema.Text <> '') then
      begin
        try
          var
          sShema := StringReplace(JsonSchema.Text, '\n', ' ', [rfReplaceAll]);
          jSchemaParsed := TJSONObject.ParseJSONValue(sShema);
          if Assigned(jSchemaParsed) and (jSchemaParsed is TJSONObject) then
          begin
            var
            jRootSchema := jSchemaParsed as TJSONObject;

            // --- CORRECCI?N AUTOM?TICA PARA CLAUDE ---
            // Claude exige "additionalProperties": false en el nivel ra?z si es type object.
            // Verificamos si es type object y si falta la propiedad, la agregamos.
            if (jRootSchema.GetValue<string>('type') = 'object') and (jRootSchema.GetValue('additionalProperties') = nil) then
            begin
              jRootSchema.AddPair('additionalProperties', TJSONBool.Create(False));
            end;
            // -----------------------------------------

            jOutputFormat := TJSONObject.Create;
            jOutputFormat.AddPair('type', 'json_schema');
            jOutputFormat.AddPair('schema', jRootSchema); // Usamos el objeto ya modificado
            // output_format (top-level) esta deprecado API-wide: el canonico
            // es output_config.format (se agrega al final junto con effort)
            LOutputConfig := TJSONObject.Create;
            LOutputConfig.AddPair('format', jOutputFormat);
          end
          else if Assigned(jSchemaParsed) then
            jSchemaParsed.Free;
        except
          on E: Exception do LogDebug('JSON Schema parse error: ' + E.Message);
        end;
      end;
    end;

    // -------------------------------------------------------------------------
    // 5. THINKING PARAMETERS por familia de modelo
    // -------------------------------------------------------------------------
    if LIsAdaptiveThinking or LIs46 then
    begin
      // Familia 4.6+ : thinking adaptativo (auto-interleaved, sin beta header).
      // La profundidad se pide con output_config.effort (GA desde 4.6).
      // En opus-5/fable el thinking ya viene activo por defecto; enviar
      // {type:"adaptive"} explicito es equivalente e inofensivo.
      if (ModelConfig.ThinkingLevel = tlNone) and IsClaudeThinkingOffCapable(LModel) then
      begin
        var
        jThink := TJSONObject.Create;
        jThink.AddPair('type', 'disabled');
        AJSONObject.AddPair('thinking', jThink);
      end
      else if FEnableThinking then
      begin
        var
        jThink := TJSONObject.Create;
        jThink.AddPair('type', 'adaptive');
        // Sin display, 4.7+ / familia 5 / Haiku 5.5 devuelven los bloques thinking con el texto vacio
        // ("omitted" es su default): ReasoningContent llegaba vacio aunque se pidiera thinking (nov 2026).
        if FThinkingDisplay <> '' then
          jThink.AddPair('display', FThinkingDisplay);
        AJSONObject.AddPair('thinking', jThink);
      end;

      if (ModelConfig.ThinkingLevel <> tlDefault) and
         not ((ModelConfig.ThinkingLevel = tlNone) and IsClaudeThinkingOffCapable(LModel)) then
      begin
        if not Assigned(LOutputConfig) then
          LOutputConfig := TJSONObject.Create;
        // Escalera ampliada (v3.8): xhigh existe desde opus-4-7 (en 4.6 no:
        // se lleva a high) y max desde 4.6. minimal/none no existen en
        // Claude: se piden como low (Opus/Sonnet 5.5 no se pueden apagar;
        // Haiku 5.5 con none se apaga arriba y no llega aqui).
        case ModelConfig.ThinkingLevel of
          tlLow, tlMinimal, tlNone:
            LOutputConfig.AddPair('effort', 'low');
          tlMedium:
            LOutputConfig.AddPair('effort', 'medium');
          tlHigh:
            LOutputConfig.AddPair('effort', 'high');
          tlXHigh:
            if LIsAdaptiveThinking then
              LOutputConfig.AddPair('effort', 'xhigh')
            else
              LOutputConfig.AddPair('effort', 'high');
          tlMax:
            LOutputConfig.AddPair('effort', 'max');
        end;
      end;

      // Sampling: en 4.7+/5 temperature/top_p/top_k devuelven 400 — nunca se
      // envian. En 4.6 siguen permitidos, pero solo sin thinking activo.
      if LIs46 and (not LIsAdaptiveThinking) and (not FEnableThinking) then
      begin
        if Self.Temperature > 0 then
          AJSONObject.AddPair('temperature', TJSONNumber.Create(Self.Temperature))
        Else if Top_p > 0 then
          AJSONObject.AddPair('top_p', TJSONNumber.Create(Top_p));
        if K > 0 then
          AJSONObject.AddPair('top_k', TJSONNumber.Create(K));
      end;
    end
    else if FEnableThinking then
    begin
      // Camino legacy (<=4.5): thinking manual con budget_tokens
      var
      jThink := TJSONObject.Create;
      jThink.AddPair('type', 'enabled');
      jThink.AddPair('budget_tokens', TJSONNumber.Create(LActualThinkingBudget));
      AJSONObject.AddPair('thinking', jThink);

      // Temperatura Forzada a 1.0 (Requisito API para thinking)
      AJSONObject.AddPair('temperature', TJSONNumber.Create(1.0));
    end
    else
    begin
      // Modo Est?ndar legacy
      if Self.Temperature > 0 then
        AJSONObject.AddPair('temperature', TJSONNumber.Create(Self.Temperature))
      Else if Top_p > 0 then
        AJSONObject.AddPair('top_p', TJSONNumber.Create(Top_p));

      if K > 0 then
        AJSONObject.AddPair('top_k', TJSONNumber.Create(K));
    end;

    // output_config acumulado (format de structured outputs y/o effort)
    if Assigned(LOutputConfig) then
      AJSONObject.AddPair('output_config', LOutputConfig);

    // 6. METADATA & SERVICE TIER
    if (Self.User <> '') and (Self.User <> 'user') then
    begin
      jMetaData := TJSONObject.Create;
      jMetaData.AddPair('user_id', Self.User);
      AJSONObject.AddPair('metadata', jMetaData);
    end;

    if (FServiceTier <> '') then
      AJSONObject.AddPair('service_tier', FServiceTier);

    // context_management: configuracion del usuario (FContextConfig) y/o
    // compaction server-side (edits.compact_20260112)
    var jContext: TJSONObject := nil;
    if not FContextConfig.IsEmpty then
      jContext := FContextConfig.ToJSONObject;
    if FEnableCompaction then
    begin
      if not Assigned(jContext) then
        jContext := TJSONObject.Create;
      var jEdits: TJSonArray := nil;
      jContext.TryGetValue<TJSonArray>('edits', jEdits);
      if not Assigned(jEdits) then
      begin
        jEdits := TJSonArray.Create;
        jContext.AddPair('edits', jEdits);
      end;
      var jCompact := TJSONObject.Create;
      jCompact.AddPair('type', 'compact_20260112');
      jEdits.Add(jCompact);
    end;
    if Assigned(jContext) then
      AJSONObject.AddPair('context_management', jContext);

    // Fast mode: solo opus-5/opus-5-5/fable-5-2/mythos-5-2; en otros se ignora
    if FFastMode then
    begin
      if IsClaudeFastCapable(LModel) then
        AJSONObject.AddPair('speed', 'fast')
      else
        LogDebug('FastMode ignorado: ' + LModel + ' no lo soporta');
    end;

    // Fallbacks server-side: si los clasificadores declinan, el API reintenta
    // la misma peticion en el modelo indicado dentro de la misma llamada
    if (FRefusalFallbackModel <> '') and not IsClaudeFallbackCapable(LModel) then
      LogDebug('RefusalFallbackModel ignorado: ' + LModel + ' no admite fallbacks')
    else if FRefusalFallbackModel <> '' then
    begin
      var jFallbacks := TJSonArray.Create;
      var jFb := TJSONObject.Create;
      jFb.AddPair('model', FRefusalFallbackModel);
      jFallbacks.Add(jFb);
      AJSONObject.AddPair('fallbacks', jFallbacks);
    end;

    // 7. TOOLS
    jArrTools := TJSonArray.Create;

    if Tool_Active and (Trim(GetTools(TToolFormat.tfClaude).Text) <> '') then
    begin
      var
      jUserTools := GetToolJson(TToolFormat.tfClaude);
      if Assigned(jUserTools) then
      begin
        for var Val in jUserTools do
          jArrTools.Add(Val.Clone as TJSONObject);
        jUserTools.Free;
      end;
    end;

    // El filtrado dinamico de web_search_20260209 se ejecuta con codigo, asi que
    // Anthropic AUTO-INYECTA su propio 'code_execution' cuando esa variante esta
    // presente. Si ademas lo declaramos nosotros, rechaza la peticion entera con
    // 'Auto-injecting tools would conflict with existing tool names:
    // [''code_execution'']'. Se anota aqui para no declararlo dos veces.
    var LAutoInjectsCodeExec := False;

    if cap_WebSearch in ModelConfig.ModelCaps then
    begin
      JTools := TJSONObject.Create;
      // Desde la familia 4.6 existe web_search_20260209 con filtrado dinamico
      // (el modelo filtra resultados con codigo antes de que entren al
      // contexto); los modelos previos siguen con la variante basica
      if (LIsAdaptiveThinking or LIs46) and not FWebSearchBasic then
      begin
        JTools.AddPair('type', 'web_search_20260209');
        LAutoInjectsCodeExec := True;
      end
      else
        JTools.AddPair('type', 'web_search_20250305');
      JTools.AddPair('name', 'web_search');
      jArrTools.Add(JTools);
    end;

    // Solo se declara si nadie lo va a auto-inyectar. Cuando se omite por eso,
    // la capacidad NO se pierde: la tool que inyecta Anthropic es un
    // code_execution real y la cabecera beta se sigue enviando igual.
    if (cap_CodeInterpreter in ModelConfig.ModelCaps) and (not LAutoInjectsCodeExec) then
    begin
      JTools := TJSONObject.Create;
      JTools.AddPair('type', 'code_execution_20250522');
      JTools.AddPair('name', 'code_execution');
      jArrTools.Add(JTools);
    end;

    if FEnableMemory then
    begin
      JTools := TJSONObject.Create;
      JTools.AddPair('type', 'memory_20250818');
      JTools.AddPair('name', 'memory');
      jArrTools.Add(JTools);
    end;

    if cap_TextEditor in ModelConfig.ModelCaps then
    begin
      JTools := TJSONObject.Create;
      JTools.AddPair('type', 'text_editor_20250728');
      JTools.AddPair('name', 'str_replace_based_edit_tool');
      jArrTools.Add(JTools);
    end;

    if cap_ComputerUse in ModelConfig.ModelCaps then
    begin
      // computer_toolset_20260801 (ago 2026) reemplaza a computer_20251124,
      // que el API ya rechaza. Es una entrada de tipo 'toolset': NO admite
      // 'name' ni 'display_width_px'/'display_height_px' ni 'enable_zoom'
      // (responde "Extra inputs are not permitted"). El modelo deduce las
      // dimensiones del propio screenshot; ScreenWidth/ScreenHeight del
      // TAiComputerUseTool siguen usandose, pero solo en local, para
      // normalizar a 0-999 las coordenadas en pixeles que devuelve Claude.
      // El toolset sirve 17 herramientas con nombre propio (left_click, key,
      // scroll, zoom, screenshot...) en vez de un unico tool 'computer' con
      // campo 'action': el despacho se hace en DoCallFunction por ToolCall.Name.
      // Nota: zoom ahora esta siempre disponible, ya no depende de EnableZoom.
      JTools := TJSONObject.Create;
      JTools.AddPair('type', 'computer_toolset_20260801');
      jArrTools.Add(JTools);
    end;

    if cap_Shell in ModelConfig.ModelCaps then
    begin
      JTools := TJSONObject.Create;
      JTools.AddPair('type', 'bash_20250124');
      JTools.AddPair('name', 'bash');
      jArrTools.Add(JTools);
    end;

    if jArrTools.Count > 0 then
    begin
      AJSONObject.AddPair('tools', jArrTools);

      // Cache de las definiciones de tools: cache_control en el ultimo tool cachea
      // todo el bloque de tools (orden de prefijo tools->system->messages). El slot
      // ya fue reservado en FCacheCount junto al system.
      if LDoCache then
      begin
        var
        jToolCache := TJSONObject.Create;
        jToolCache.AddPair('type', 'ephemeral');
        if FCacheTTL <> '' then
          jToolCache.AddPair('ttl', FCacheTTL);
        (jArrTools.Items[jArrTools.Count - 1] as TJSONObject).AddPair('cache_control', jToolCache);
      end;

      if (Trim(Tool_choice) <> '') then
      begin
        // Anthropic exige tool_choice como OBJETO: {"type":"auto"|"any"|"none"}
        // o {"type":"tool","name":"x"}. La propiedad suele llegar en formato
        // OpenAI: "auto"/"none"/"required" (a veces JSON-quoted como '"auto"')
        // o {"type":"function","function":{"name":"x"}} — aqu? se traduce.
        // Enviarla cruda produce 400 "tool_choice: Input should be an object".
        var LChoiceObj: TJSONObject := nil;
        var LRaw := Trim(Tool_choice);
        var LVal := TJSONObject.ParseJSONValue(LRaw);
        try
          if LVal is TJSONObject then
          begin
            var LType := TJSONObject(LVal).GetValue<string>('type', '');
            if SameText(LType, 'function') then
            begin
              // Formato OpenAI con funci?n espec?fica → {"type":"tool","name":...}
              var LName := '';
              var LFn := TJSONObject(LVal).GetValue<TJSONObject>('function', nil);
              if Assigned(LFn) then
                LName := LFn.GetValue<string>('name', '');
              if LName <> '' then
              begin
                LChoiceObj := TJSONObject.Create;
                LChoiceObj.AddPair('type', 'tool');
                LChoiceObj.AddPair('name', LName);
              end;
            end
            else
              LChoiceObj := TJSONObject(LVal.Clone); // ya viene en formato Anthropic
          end
          else
          begin
            // String simple (con o sin comillas JSON): auto | none | required
            var LWord := LRaw.Replace('"', '').Trim.ToLower;
            if LWord = 'required' then
              LWord := 'any';
            if (LWord = 'auto') or (LWord = 'any') or (LWord = 'none') then
            begin
              LChoiceObj := TJSONObject.Create;
              LChoiceObj.AddPair('type', LWord);
            end;
          end;
        finally
          LVal.Free;
        end;
        // Los modelos de sep 2026 rechazan forzar una tool: se degrada a auto
        if Assigned(LChoiceObj) and IsClaudeNoForcedTool(LModel) then
        begin
          var LForced := LChoiceObj.GetValue<string>('type', '');
          if SameText(LForced, 'any') or SameText(LForced, 'tool') then
          begin
            LogDebug('tool_choice "' + LForced + '" no admitido por ' + LModel + ': se envia "auto"');
            LChoiceObj.Free;
            LChoiceObj := TJSONObject.Create;
            LChoiceObj.AddPair('type', 'auto');
          end;
        end;
        if Assigned(LChoiceObj) then
          AJSONObject.AddPair('tool_choice', LChoiceObj);
      end;
    end
    else
      jArrTools.Free;

    // 8. FINALIZACI?N
    Lista.CommaText := Stop;
    if Lista.Count > 0 then
    begin
      jArrStop := TJSonArray.Create;
      for I := 0 to Lista.Count - 1 do
        jArrStop.Add(Lista[I]);
      AJSONObject.AddPair('stop_sequences', jArrStop);
    end;

    AJSONObject.AddPair('stream', TJSONBool.Create(LAsincronico));

    ApplyExtraBodyParams(AJSONObject);
    Res := UTF8ToString(UTF8Encode(AJSONObject.ToJSON));
    Res := StringReplace(Res, '\/', '/', [rfReplaceAll]);
    Result := StringReplace(Res, '\r\n', '', [rfReplaceAll]);

  Finally
    AJSONObject.Free;
    Lista.Free;
  End;
end;


// --- Request Execution ---

Function TAiClaudeChat.InternalRunCompletions(ResMsg, AskMsg: TAiChatMessage): String;
Var
  ABody: String;
  sUrl: String;
  Res: IHTTPResponse;
  St: TStringStream;
  FHeaders: TNetHeaders;
  jObj: TJSONObject;
begin
  FBusy := True;
  FAbort := False;
  FLastError := '';
  FLastContent := '';
  FLastPrompt := '';
  ClearStreamState;

  sUrl := Url + 'messages';

  try
    DoStateChange(acsConnecting, AiStr('state.sending'));

    FHeaders := GetDynamicHeaders;
    FClient.ContentType := 'application/json';
    FClient.Asynchronous := Self.Asynchronous;

    if FClient.Asynchronous then
    begin
      // ISSUE #105/#118: el mensaje del assistant se acumula en FStreamResponseMsg durante
      // el stream y se archiva en FMessages al cerrar (message_stop, ver OnInternalReceiveData).
      // En async RunNew libera su propio ResMsg tras el POST, por lo que NO lo referenciamos.
      FStreamResponseMsg := TAiChatMessage.Create('', 'assistant');
    end;

    ABody := InitChatCompletions;

    LogDebug('-- Request body --');
    LogDebug(ABody);

    St := TStringStream.Create(ABody, TEncoding.UTF8);
    try
      St.Position := 0;
{$IFDEF APIDEBUG}
      St.SaveToFile('c:\temp\claude_req.json');
      St.Position := 0;
{$ENDIF}
      FResponse.Clear;

      Res := FClient.Post(sUrl, St, FResponse, FHeaders);

      if not Assigned(Res) then
        raise Exception.CreateFmt(AiStr('core.connection_failed'), [sUrl]);

      if not FClient.Asynchronous then
      begin

        LogDebug('-- Response Sinchronous  --');
        LogDebug(Res.ContentAsString);

        if Res.StatusCode = 200 then
        begin
          jObj := TJSONObject.ParseJSONValue(Res.ContentAsString) as TJSONObject;
          try
            ParseChat(jObj, ResMsg);
            Result := FLastContent;
          finally
            jObj.Free;
          end;
        end
        else
          raise EAiHttpError.CreateStatus(Res.StatusCode, Res.ContentAsString);
      end
      else
      begin
        Result := '';
      end;
    finally
      if not FClient.Asynchronous then
        St.Free
      else
      begin
        if Assigned(FCurrentPostStream) then
          FreeAndNil(FCurrentPostStream);
        FCurrentPostStream := St;
      end;
    end;
  finally
    if not FClient.Asynchronous then
      FBusy := False;
  end;
End;

// --- Synchronous Response Parsing ---

procedure TAiClaudeChat.ParseChat(jObj: TJSONObject; ResMsg: TAiChatMessage);
Var
  choices: TJSonArray;
  jContentItem: TJSONObject;
  JVal: TJSONValue;
  uso: TJSONObject;
  // Variables de conteo
  aPrompt_tokens, aCompletion_tokens, aTotal_tokens, aCached_tokens: Integer;
  Role, Respuesta, StopR: String;
  LFunciones: TAiToolsFunctions;
  ToolCall: TAiToolsFunction;
  ToolMsg, AskMsg: TAiChatMessage;
  TaskList: array of ITask;
  I, NumTasks: Integer;
  Clave, sToolCalls, LModel, cType: String;
  code: TMarkdownCodeExtractor;
  CodeFiles: TCodeFileList;
  MF: TAiMediaFile;
  St: TStringStream;

  jCitationsArr: TJSonArray;
  jCitVal: TJSONValue;
  jCitObj: TJSONObject;
  SearchItem: TAiWebSearchItem;

  // Variables para Navegaci?n de Archivos (Code Execution)
  jInnerContent, jResultContent: TJSONObject;
  jResultArray: TJSonArray;
  NewFile: TAiMediaFile;
  ToolUseID, FoundFileName: string;
  ScanItem: TJSONValue;
  ScanObj, InputObj: TJSONObject;

  // Subrutina local: garantiza captura independiente por valor en Delphi 10.4+
  procedure _CreateTask(TC: TAiToolsFunction; AIdx: Integer);
  begin
    TaskList[AIdx] := TTask.Create(
      procedure
      begin
        try
          DoCallFunction(TC);
        except
          on E: Exception do
          begin
            var LErrorMsg := 'Error en herramienta "' + TC.Name + '": ' + E.Message;
            TC.Response := '{"error": "' + E.Message.Replace('"', '''') + '"}';
            TThread.Queue(nil,
              procedure
              begin
                DoError(LErrorMsg, nil);
              end);
          end;
        end;
      end);
    TaskList[AIdx].Start;
  end;

begin
  AskMsg := GetLastMessage;

  // 1. Parse Metadata
  LModel := jObj.GetValue<string>('model', '');
  Role := jObj.GetValue<string>('role', 'assistant');
  StopR := jObj.GetValue<string>('stop_reason', '');

  ResMsg.StopReason := StopR;
  if StopR = 'refusal' then
  begin
    // Los clasificadores de seguridad (opus-5/fable-5) declinan con HTTP 200 +
    // stop_reason:"refusal" y un objeto stop_details {category, explanation}.
    // El content puede venir vacio (pre-output) o parcial (mid-stream).
    ResMsg.IsRefusal := True;
    var LRefusalMsg := 'La peticion fue declinada por los clasificadores de seguridad del modelo';
    var jStopDetails: TJSONObject := nil;
    jObj.TryGetValue<TJSONObject>('stop_details', jStopDetails);
    if Assigned(jStopDetails) then
    begin
      var LCategory := jStopDetails.GetValue<string>('category', '');
      var LExplanation := jStopDetails.GetValue<string>('explanation', '');
      if LCategory <> '' then
        LRefusalMsg := LRefusalMsg + ' (categoria: ' + LCategory + ')';
      if LExplanation <> '' then
        LRefusalMsg := LRefusalMsg + ': ' + LExplanation;
    end;
    DoError(LRefusalMsg, nil);
  end;

  // 2. Parse Usage (CORREGIDO)
  aPrompt_tokens := 0;
  aCompletion_tokens := 0;
  aTotal_tokens := 0;
  aCached_tokens := 0;

  if jObj.TryGetValue<TJSONObject>('usage', uso) then
  begin
    aPrompt_tokens := uso.GetValue<Integer>('input_tokens', 0);
    aCompletion_tokens := uso.GetValue<Integer>('output_tokens', 0);

    // Captura de tokens cacheados (Beta Prompt Caching)
    aCached_tokens := uso.GetValue<Integer>('cache_read_input_tokens', 0);
    ResMsg.Cache_write_tokens := uso.GetValue<Integer>('cache_creation_input_tokens', 0);

    // OJO: input_tokens, cache_read_input_tokens y cache_creation_input_tokens
    // son DISJUNTOS en la API de Anthropic — los cacheados NO estan incluidos en
    // input_tokens (el comentario anterior afirmaba lo contrario y es falso).
    // El prompt real del turno es la suma de los tres; quien facture debe sumarlos.
    aTotal_tokens := aPrompt_tokens + aCompletion_tokens
                   + aCached_tokens + ResMsg.Cache_write_tokens;
  end;

  // 3. Parse Content (Interleaved Blocks)
  if jObj.TryGetValue<TJSonArray>('content', choices) then
  begin
    for JVal in choices do
    begin
      if not(JVal is TJSONObject) then
        Continue;

      jContentItem := TJSONObject(JVal);
      cType := jContentItem.GetValue<string>('type');

      // A. Texto Normal
      if cType = 'text' then
        Respuesta := Respuesta + jContentItem.GetValue<string>('text') + sLineBreak;

      // B. Thinking (Razonamiento Extendido)
      if cType = 'thinking' then
      begin
        Var
        sThinkingContent := jContentItem.GetValue<string>('thinking');

        ResMsg.ReasoningContent := ResMsg.ReasoningContent + jContentItem.GetValue<string>('thinking');
        if jContentItem.TryGetValue<string>('signature', Clave) then
          ResMsg.ThinkingSignature := Clave;

        // Disparar evento para UI
        if Assigned(OnReceiveThinking) then
          OnReceiveThinking(Self, ResMsg, jObj, 'assistant', sThinkingContent);

      end;

      // C. Citations (B?squeda Web / RAG / Documentos)
      if jContentItem.TryGetValue<TJSonArray>('citations', jCitationsArr) then
      begin
        for jCitVal in jCitationsArr do
        begin
          jCitObj := jCitVal as TJSONObject;
          var citType := jCitObj.GetValue<string>('type', '');

          // --- Citations de documentos -> TAiMsgCitation ---
          if (citType = 'char_location') or (citType = 'page_location')
             or (citType = 'content_block_location') then
          begin
            var LCitation := TAiMsgCitation.Create;
            LCitation.Text := jCitObj.GetValue<string>('cited_text', '');

            var LSource := TAiCitationSource.Create;
            LSource.SourceType := cstDocument;
            LSource.DataSource.Title := jCitObj.GetValue<string>('document_title', '');
            LSource.DataSource.Id := jCitObj.GetValue<Integer>('document_index', 0).ToString;

            if citType = 'char_location' then
            begin
              LCitation.StartIndex := jCitObj.GetValue<Integer>('start_char_index', 0);
              LCitation.EndIndex := jCitObj.GetValue<Integer>('end_char_index', 0);
            end
            else if citType = 'page_location' then
            begin
              LCitation.StartIndex := jCitObj.GetValue<Integer>('start_page_number', 0);
              LCitation.EndIndex := jCitObj.GetValue<Integer>('end_page_number', 0);
            end
            else if citType = 'content_block_location' then
            begin
              LCitation.StartIndex := jCitObj.GetValue<Integer>('start_block_index', 0);
              LCitation.EndIndex := jCitObj.GetValue<Integer>('end_block_index', 0);
            end;

            LCitation.Sources.Add(LSource);
            ResMsg.Citations.Add(LCitation);
          end

          // --- Citations web (compatibilidad existente) ---
          else if citType = 'web_search_result_location' then
          begin
            if not Assigned(ResMsg.WebSearchResponse) then
              ResMsg.WebSearchResponse := TAiWebSearch.Create;

            SearchItem := TAiWebSearchItem.Create;
            SearchItem.&type := 'web_search_result_location';
            SearchItem.Title := jCitObj.GetValue<string>('title', '');
            SearchItem.Url := jCitObj.GetValue<string>('url', '');
            ResMsg.WebSearchResponse.annotations.Add(SearchItem);

            // Tambi?n agregar a Citations para unificaci?n
            var LCitation := TAiMsgCitation.Create;
            LCitation.Text := jCitObj.GetValue<string>('cited_text', '');
            var LSource := TAiCitationSource.Create;
            LSource.SourceType := cstWeb;
            LSource.DataSource.Title := jCitObj.GetValue<string>('title', '');
            LSource.DataSource.Url := jCitObj.GetValue<string>('url', '');
            LCitation.Sources.Add(LSource);
            ResMsg.Citations.Add(LCitation);
          end;
        end;
      end;

      // C2. Bloque de compaction (beta compact-2026-01-12): se guarda integro
      // asociado al mensaje de respuesta; GetMessages lo reenvia en los
      // turnos siguientes para que el API reemplace el historial compactado
      if cType = 'compaction' then
        FCompactionBlocks.AddOrSetValue(ResMsg, jContentItem.ToJSON);

      // D. Code Execution Output
      if (cType = 'tool_result') or (cType = 'code_execution_tool_result') then
      begin

        if jContentItem.TryGetValue<TJSONObject>('content', jInnerContent) then
        begin
          // Verificamos que sea un resultado de ejecuci?n de c?digo
          if jInnerContent.GetValue<string>('type') = 'code_execution_result' then
          begin
            // 2. Buscamos el array interno 'content' que contiene los outputs (archivos)
            if jInnerContent.TryGetValue<TJSonArray>('content', jResultArray) then
            begin
              for var valRes in jResultArray do
              begin
                jResultContent := valRes as TJSONObject;

                // 3. Verificamos si hay un file_id
                if jResultContent.TryGetValue<string>('file_id', Clave) then
                begin
                  // --- L?GICA DE RECUPERACI?N DE NOMBRE ---
                  FoundFileName := 'generated_file_' + Copy(Clave, 1, 8) + '.bin';
                  ToolUseID := jContentItem.GetValue<string>('tool_use_id', '');

                  if ToolUseID <> '' then
                  begin
                    // Escanear hacia atr?s para encontrar el input y deducir el nombre
                    for ScanItem in choices do
                    begin
                      if not(ScanItem is TJSONObject) then
                        Continue;
                      ScanObj := ScanItem as TJSONObject;

                      var
                        sId: String;
                      if ScanObj.TryGetValue<string>('id', sId) and (sId = ToolUseID) then
                      begin
                        if ScanObj.TryGetValue<TJSONObject>('input', InputObj) then
                        begin
                          // Buscamos en el c?digo Python el nombre del archivo generado
                          var
                          CodeStr := InputObj.GetValue<string>('code', '');

                          // Heur?stica simple: buscar 'output_path = ...' o strings con extensiones
                          // Esto es m?s complejo en Python que en Bash, pero intentamos algo b?sico
                          // Si el c?digo define output_path = ... 'archivo.wav'
                          var
                          PosExt := Pos('.wav', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.csv', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.png', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.pdf', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.mp3', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.json', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.xlsx', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.xls', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.zip', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.txt', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.html', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.xml', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.jpg', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.jpeg', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.gif', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.mp4', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.py', CodeStr);
                          if PosExt = 0 then
                            PosExt := Pos('.js', CodeStr);

                          if PosExt > 0 then
                          begin
                            // Intentar extraer el nombre buscando hacia atr?s desde la extensi?n
                            var
                            StartPos := LastDelimiter('''"', Copy(CodeStr, 1, PosExt));
                            if StartPos > 0 then
                            begin
                              // Calcular longitud real de la extensi?n (avanzar desde el punto)
                              var
                              EndPos := PosExt + 1;
                              while (EndPos <= Length(CodeStr)) and CharInSet(CodeStr[EndPos], ['a'..'z','A'..'Z','0'..'9']) do
                                Inc(EndPos);
                              var
                              ExtLen := EndPos - PosExt;
                              var
                              Candidate := Copy(CodeStr, StartPos + 1, (PosExt - StartPos) + ExtLen - 1);
                              if (Length(Candidate) > 0) and (Length(Candidate) < 50) then
                                FoundFileName := Candidate;
                            end;
                          end;
                        end;
                        Break;
                      end;
                    end;
                  end;
                  // ----------------------------------------

                  NewFile := TAiMediaFile.Create;
                  NewFile.IdFile := Clave;
                  NewFile.FileName := FoundFileName;

                  try
                    DownLoadFile(NewFile);
                    ResMsg.MediaFiles.Add(NewFile);
                  except
                    NewFile.Free;
                  end;
                end;
              end;
            end;
          end;
        end

      end;
    end;
  end;

  Respuesta := Trim(Respuesta);

  // 4. Parse Tools
  var
  JToolCallArray := ExtractToolCallJson(choices);
  if JToolCallArray.Count > 0 then
    sToolCalls := JToolCallArray.Format;
  JToolCallArray.Free;

  LFunciones := ExtractToolCallFromJson(choices);

  // 5. Update Component State & Response Message (AQU? EST? LA CORRECCI?N)
  Self.FLastContent := Respuesta;

  // Actualizar contadores globales del componente.
  // Los de cache se acumulan IGUAL que los de input/output: en un bucle de tool
  // calling cada ronda es una llamada facturable y el consumidor solo ve el
  // ultimo mensaje, asi que sin acumular aqui se perdian las rondas 1..N-1.
  Self.Prompt_tokens := Self.Prompt_tokens + aPrompt_tokens;
  Self.Completion_tokens := Self.Completion_tokens + aCompletion_tokens;
  Self.Total_tokens := Self.Total_tokens + aTotal_tokens;
  Self.Cached_tokens := Self.Cached_tokens + aCached_tokens;
  Self.Cache_write_tokens := Self.Cache_write_tokens + ResMsg.Cache_write_tokens;

  // Actualizar contadores del Mensaje de Respuesta
  ResMsg.Prompt_tokens := aPrompt_tokens;
  ResMsg.Completion_tokens := aCompletion_tokens;
  ResMsg.Total_tokens := aTotal_tokens;
  ResMsg.Cached_tokens := aCached_tokens; // Nuevo: Soporte de cach?

  if sToolCalls.IsEmpty then
  begin
    ResMsg.Role := Role;
    ResMsg.Model := LModel;
    ResMsg.Tool_calls := sToolCalls;
    ResMsg.Prompt := ResMsg.Prompt + Respuesta;

    DoProcessResponse(AskMsg, ResMsg, Respuesta);
  end
  else
  begin
    var
    Msg := TAiChatMessage.Create(Respuesta, Role);
    Msg.Tool_calls := sToolCalls;
    Msg.ReasoningContent := ResMsg.ReasoningContent;
    Msg.ThinkingSignature := ResMsg.ThinkingSignature;
    // Los contadores DEBEN copiarse: este mensaje temporal es el que devuelve
    // GetLastMessage cuando la respuesta trae tool_calls, y es de ahi de donde
    // el consumidor (broker/facturacion) lee el usage del turno. Sin esto, toda
    // llamada que termina en tool_calls se facturaba con cache_read/cache_write
    // en cero aunque Anthropic los hubiera reportado.
    Msg.Prompt_tokens := aPrompt_tokens;
    Msg.Completion_tokens := aCompletion_tokens;
    Msg.Total_tokens := aTotal_tokens;
    Msg.Cached_tokens := aCached_tokens;
    Msg.Cache_write_tokens := ResMsg.Cache_write_tokens;
    Msg.Id := FMessages.Count + 1;
    FMessages.Add(Msg);
  end;

  // 6. Ejecuci?n de Herramientas
  try
    if LFunciones.Count > 0 then
    begin
      // Orden de llegada de los tool_use (LFunciones es un TDictionary: sus Keys no
      // conservan el orden). Las respuestas se archivan en este mismo orden.
      var LStopLoop := False;
      var LOrden := TList<string>.Create;
      try
        for JVal in choices do
          if (JVal.GetValue<string>('type', '') = 'tool_use') and
             LFunciones.ContainsKey(JVal.GetValue<string>('id', '')) then
            LOrden.Add(JVal.GetValue<string>('id'));
        if LOrden.Count <> LFunciones.Count then
        begin
          LOrden.Clear;
          for Clave in LFunciones.Keys do
            LOrden.Add(Clave);
        end;

        // Computer Use: el modelo manda varias acciones por turno (clic, teclear,
        // captura...) que son PASOS de una misma secuencia sobre una pantalla. En
        // paralelo se pisan: dos 'type' a la vez mezclan sus letras en el campo con
        // foco y el clic del campo siguiente cae antes de que termine el anterior
        // (verificado con claude-sonnet-5-5 sobre Xvfb: "iltoeal sa5Rs io NHSOu.i").
        // Con una accion de pantalla en el lote, TODO el lote va en serie y en orden.
        var LSecuencial := False;
        for Clave in LFunciones.Keys do
          if IsClaudeComputerToolName(LFunciones[Clave].Name) and
             (cap_ComputerUse in ModelConfig.ModelCaps) and
             Assigned(ChatTools.ComputerUseTool) then
          begin
            LSecuencial := True;
            Break;
          end;

        if LSecuencial then
        begin
          for Clave in LOrden do
          begin
            ToolCall := LFunciones[Clave];
            ToolCall.ResMsg := ResMsg;
            ToolCall.AskMsg := AskMsg;
            try
              DoCallFunction(ToolCall);
            except
              on E: Exception do
              begin
                ToolCall.Response := '{"error": "' + E.Message.Replace('"', '''') + '"}';
                DoError(AiFmt('chat.err.tool_named', [ToolCall.Name, E.Message]), nil);
              end;
            end;
          end;
        end
        else
        begin
          NumTasks := LFunciones.Count;
          SetLength(TaskList, NumTasks);
          I := 0;
          for Clave in LOrden do
          begin
            ToolCall := LFunciones[Clave];
            ToolCall.ResMsg := ResMsg;
            ToolCall.AskMsg := AskMsg;

            _CreateTask(ToolCall, I); // subrutina local garantiza captura por valor
            Inc(I);
          end;
          // Bombear Synchronize/Queue mientras se espera, para no colgar la app si un
          // tool call accede a la VCL/FMX via TThread.Synchronize (issue #103).
          // OJO: CheckSynchronize SOLO es valido en el hilo principal; en hilos
          // secundarios (workers Indy de un servicio headless, TTask de agentes)
          // LANZA excepcion "CheckSynchronize called from thread X". Fuera del main
          // thread solo esperamos. Mismo criterio que TMCPClientSSE.WaitForInitialization.
          while not TTask.WaitForAll(TaskList, 10) do
            if TThread.CurrentThread.ThreadID = MainThreadID then
              CheckSynchronize(0)
            else
              TThread.Sleep(10);
        end;

      LStopLoop := False;
      for Clave in LOrden do
      begin
        ToolCall := LFunciones[Clave];
        ToolMsg := TAiChatMessage.Create(ToolCall.Response, 'user', ToolCall.Id, ToolCall.Name);
        for var LMF in ToolCall.MediaFiles do
          ToolMsg.AddMediaFile(LMF);
        ToolCall.MediaFiles.OwnsObjects := False;
        ToolMsg.Id := FMessages.Count + 1;
        FMessages.Add(ToolMsg);
        LStopLoop := LStopLoop or ToolCall.StopAgenticLoop;
      end;
      finally
        LOrden.Free;
      end;

      if LStopLoop then
      begin
        // Un handler pidi? detener el loop agentico (tool passthrough: lo
        // ejecuta el cliente final). Se finaliza el turno con los tool_calls
        // en ResMsg en vez de reenviar el resultado sint?tico al modelo.
        ResMsg.Tool_calls := sToolCalls;
        DoProcessResponse(AskMsg, ResMsg, Respuesta);
        FBusy := False;
        DoStateChange(acsFinished, AiStr('state.done'));
        if Assigned(FOnReceiveDataEnd) then
          FOnReceiveDataEnd(Self, ResMsg, jObj, Role, Respuesta);
      end
      else
      begin
        // ISSUE #100: en async este ParseChat corre DENTRO del callback de recepción
        // (OnInternalReceiveData -> message_stop). Reentrar con Self.Run inicia un POST
        // nuevo cuyo finally libera el FCurrentPostStream de la petición aún en vuelo -> AV
        // en THTTPClient.ExecuteHTTPInternal. Se difiere la continuación a
        // OnRequestCompletedEvent (base), que corre cuando la petición ya liberó su stream.
        if FClient.Asynchronous then
          FPendingToolRun := True
        else
          Self.Run(Nil, ResMsg);
      end;
    end
    else
    begin
      if cap_ExtractCode in ModelConfig.SessionCaps then
      begin
        code := TMarkdownCodeExtractor.Create;
        try
          CodeFiles := code.ExtractCodeFiles(Respuesta);
          for var CodeFile in CodeFiles do
          begin
            St := TStringStream.Create(CodeFile.code);
            try
              St.Position := 0;
              MF := TAiMediaFile.Create;
              MF.LoadFromStream('file.' + CodeFile.FileType, St);
              ResMsg.MediaFiles.Add(MF);
            finally
              St.Free;
            end;
          end;
        finally
          code.Free;
        end;
      end;

      DoProcessResponse(AskMsg, ResMsg, Respuesta);
      ResMsg.Prompt := Respuesta;
      FBusy := False;
      DoStateChange(acsFinished, AiStr('state.done'));

      if Assigned(FOnReceiveDataEnd) then
        FOnReceiveDataEnd(Self, ResMsg, jObj, Role, Respuesta);
    end;
  finally
    LFunciones.Free;
  end;
end;



// --- Streaming Parser (Async) ---

procedure TAiClaudeChat.OnInternalReceiveData(const Sender: TObject; AContentLength, AReadCount: Int64; var AAbort: Boolean);
var
  line, Chunk: string;
begin

  if not FClient.Asynchronous then
    Exit;

  LogDebug('-- OnInternalReceiveData--');

  // ISSUE #124 (extiende #108): FResponse acumula bytes TCP crudos en UTF-8; si un
  // chunk parte un caracter multibyte, DataString lanza EEncodingError. Se decodifica
  // una sola vez ANTES de limpiar: si falla, los bytes parciales quedan en FResponse
  // (sin Clear) y el proximo chunk completa el caracter.
  try
    Chunk := FResponse.DataString;
  except
    on EEncodingError do
    begin
      LogDebug('[chunk UTF-8 parcial - reintento con el proximo chunk]');
      Chunk := '';
    end;
  end;

  LogDebug(Chunk);

  AAbort := FAbort;
  if FAbort then
  begin
    FBusy := False;
    FPendingToolRun := False;
    if Assigned(FOnReceiveDataEnd) then
      FOnReceiveDataEnd(Self, nil, nil, 'system', 'abort');
    ClearStreamState;
    Exit;
  end;

  if Chunk <> '' then
  begin
    FStreamBuffer.Append(Chunk);
    FResponse.Clear;
  end;

  var
  bufferContent := FStreamBuffer.ToString;
  var
  lastLF := LastDelimiter(#10, bufferContent);

  if lastLF > 0 then
  begin
    var
    processableContent := Copy(bufferContent, 1, lastLF);
    FStreamBuffer.Remove(0, lastLF);

    for line in processableContent.Split([#10]) do
    begin
      var
      line1 := Trim(line);
      if not line1.IsEmpty then
        ProcessStreamChunk(line1);
    end;
  end;
end;

procedure TAiClaudeChat.ProcessStreamChunk(const AChunk: string);
var
  jData, jDelta, jBlock, jMessage: TJSONObject;
  eventType, textDelta, jsonDelta, StopReason: string;
  blockIndex: Integer;
  streamBlock: TClaudeStreamContentBlock;
begin
  // 1. Procesar l?nea de evento (event: ...)
  if AChunk.StartsWith('event:') then
  begin
    FStreamLastEventType := Trim(Copy(AChunk, 7, Length(AChunk)));
    Exit;
  end;

  // 2. Procesar l?nea de datos (data: ...)
  if AChunk.StartsWith('data:') then
  begin
    if FStreamLastEventType = '' then
      Exit;

    var
    jsonDataStr := Trim(Copy(AChunk, 6, Length(AChunk)));
    if jsonDataStr.IsEmpty then
      Exit;

    jData := TJSONObject.ParseJSONValue(jsonDataStr) as TJSONObject;
    if not Assigned(jData) then
      Exit;

    try
      eventType := jData.GetValue<string>('type');

      // =======================================================================
      // EVENTO: message_start
      // Inicio de un nuevo mensaje del asistente
      // =======================================================================
      If AnsiLowerCase(eventType) = 'message_start' then
      begin
        if Assigned(FStreamResponseMsg) then
        begin
          jMessage := jData.GetValue<TJSONObject>('message');
          FStreamResponseMsg.ToolCallId := jMessage.GetValue<string>('id'); // ID del mensaje de Claude
          FStreamResponseMsg.Model := jMessage.GetValue<string>('model');
          FStreamResponseMsg.Role := jMessage.GetValue<string>('role');

          // Leer input_tokens desde message_start (Claude streaming no incluye usage en message_stop).
          // Y los de cache: en streaming input_tokens es SOLO lo no cacheado
          // (con un prefijo de 4.681 tokens cacheados llega input_tokens=6), asi
          // que sin cache_read/cache_creation el usage del cierre sintetico
          // decia 6 tokens de entrada y ParseChat no veia ni un token de cache
          // (medido en MKAIServer el 2026-09-05: prompt_tokens=6 sin details).
          var jStartUsage: TJSONObject;
          if jMessage.TryGetValue<TJSONObject>('usage', jStartUsage) then
          begin
            Self.Prompt_tokens := jStartUsage.GetValue<Integer>('input_tokens', 0);
            FStreamCacheRead   := jStartUsage.GetValue<Integer>('cache_read_input_tokens', 0);
            FStreamCacheWrite  := jStartUsage.GetValue<Integer>('cache_creation_input_tokens', 0);
          end;

          // Notificar inicio de recepci?n
          if Assigned(OnReceiveData) then
            OnReceiveData(Self, FStreamResponseMsg, jData, 'assistant', '');
        end;
      end

      // =======================================================================
      // EVENTO: content_block_start
      // Inicio de un bloque (Texto, Tool Use, Thinking)
      // =======================================================================
      Else If AnsiLowerCase(eventType) = 'content_block_start' then
      begin
        blockIndex := jData.GetValue<Integer>('index');
        jBlock := jData.GetValue<TJSONObject>('content_block');

        streamBlock := TClaudeStreamContentBlock.Create;
        streamBlock.BlockType := jBlock.GetValue<string>('type');

        for var Pair in jBlock do
        begin
          // Evitamos duplicar 'type' que ya guardamos
          if Pair.JsonString.Value <> 'type' then
            streamBlock.ExtraData.AddPair(Pair.JsonString.Value, Pair.JsonValue.Clone as TJSONValue);
        end;

        // Si es una herramienta, inicializamos la estructura
        if streamBlock.BlockType = 'tool_use' then
        begin
          streamBlock.ToolFunction := TAiToolsFunction.Create;
          streamBlock.ToolFunction.Id := jBlock.GetValue<string>('id');
          streamBlock.ToolFunction.Name := jBlock.GetValue<string>('name');
          streamBlock.ToolFunction.&Type := 'function';
        end;

        FStreamContentBlocks.Add(blockIndex, streamBlock);
      end

      // =======================================================================
      // EVENTO: content_block_delta
      // Datos incrementales para un bloque existente
      // =======================================================================
      Else If AnsiLowerCase(eventType) = 'content_block_delta' then
      begin
        blockIndex := jData.GetValue<Integer>('index');
        if FStreamContentBlocks.TryGetValue(blockIndex, streamBlock) then
        begin
          jDelta := jData.GetValue<TJSONObject>('delta');
          var
          deltaType := jDelta.GetValue<string>('type');

          // Delta de Texto
          if deltaType = 'text_delta' then
          begin
            textDelta := jDelta.GetValue<string>('text');
            streamBlock.TextContent.Append(textDelta);

            // Solo agregamos al contenido principal si es un bloque de texto visible
            if streamBlock.BlockType = 'text' then
            begin
              FLastContent := FLastContent + textDelta;
              if Assigned(OnReceiveData) then
                OnReceiveData(Self, FStreamResponseMsg, jData, 'assistant', textDelta);
            end;
          end

          else if deltaType = 'citations_delta' then
          begin
            var jCitation: TJSONObject;
            if jDelta.TryGetValue<TJSONObject>('citation', jCitation) then
              streamBlock.CitationsBuffer.Add(jCitation.Clone as TJSONObject);
          end

          // Delta de JSON (Argumentos de Tool)
          else if deltaType = 'input_json_delta' then
          begin
            jsonDelta := jDelta.GetValue<string>('partial_json');
            streamBlock.JsonContent.Append(jsonDelta);
          end
          // Delta de Thinking (Pensamiento Extendido)
          else if deltaType = 'thinking_delta' then
          begin
            textDelta := jDelta.GetValue<string>('thinking');
            streamBlock.TextContent.Append(textDelta);

            if Assigned(OnReceiveThinking) then
              OnReceiveThinking(Self, FStreamResponseMsg, jData, 'assistant', textDelta);
          end
          // Delta de Firma (Signature para Thinking)
          else if deltaType = 'signature_delta' then
          begin
            var
            sig := jDelta.GetValue<string>('signature');
            streamBlock.Signature.Append(sig);
          end;
        end;
      end

      // =======================================================================
      // EVENTO: content_block_stop
      // Fin de un bloque espec?fico
      // =======================================================================
      Else If AnsiLowerCase(eventType) = 'content_block_stop' then
      begin
        blockIndex := jData.GetValue<Integer>('index');
        if FStreamContentBlocks.TryGetValue(blockIndex, streamBlock) then
        begin
          // Si termin? un bloque de herramienta, parseamos los argumentos JSON acumulados
          if streamBlock.BlockType = 'tool_use' then
          begin
            try
              var
              jInput := TJSONObject.ParseJSONValue(streamBlock.JsonContent.ToString) as TJSONObject;
              if Assigned(jInput) then
              begin
                streamBlock.ToolFunction.Arguments := jInput.Format;
                jInput.Free;
              end;
            except
              // Ignorar error de parseo JSON en este punto, se manejar? globalmente si falla
            end;
          end;
        end;
      end

      // =======================================================================
      // EVENTO: message_delta
      // Cambios a nivel de mensaje (Stop Reason, Usage)
      // =======================================================================
      Else If AnsiLowerCase(eventType) = 'message_delta' then
      begin
        jDelta := jData.GetValue<TJSONObject>('delta');
        if Assigned(jDelta) then
        begin
          StopReason := jDelta.GetValue<string>('stop_reason', '');
          if StopReason <> '' then
            FStreamResponseMsg.StopReason := StopReason;
        end;

        var
        jUsage := jData.GetValue<TJSONObject>('usage');
        if Assigned(jUsage) then
          FStreamResponseMsg.Completion_tokens := jUsage.GetValue<Integer>('output_tokens');
      end

      // =======================================================================
      // EVENTO: message_stop
      // Fin del mensaje completo. Reconstrucci?n y ejecuci?n.
      // =======================================================================
      Else If AnsiLowerCase(eventType) = 'message_stop' then
      begin
        if Assigned(FStreamResponseMsg) then
        begin
          // 1. Guardamos referencia local para trabajar con seguridad.
          var
            MsgToProcess: TAiChatMessage := FStreamResponseMsg;

            // 2. IMPORTANTE: Desvinculamos la variable global ANTES de llamar a ParseChat.
            // Esto es vital porque ParseChat puede disparar recursividad (DoCallFunction -> Run)
            // y 'Run' crear? un NUEVO FStreamResponseMsg. Si hacemos el nil despu?s,
            // borrar?amos ese nuevo objeto creado por la recursividad.
          FStreamResponseMsg := nil;

          var
          jSyntheticResponse := TJSONObject.Create;
          try
            // Usamos la variable local MsgToProcess en lugar de FStreamResponseMsg
            jSyntheticResponse.AddPair('id', MsgToProcess.ToolCallId);
            jSyntheticResponse.AddPair('type', 'message');
            jSyntheticResponse.AddPair('role', 'assistant');
            jSyntheticResponse.AddPair('model', MsgToProcess.Model);

            if MsgToProcess.StopReason <> '' then
              jSyntheticResponse.AddPair('stop_reason', MsgToProcess.StopReason)
            else
              jSyntheticResponse.AddPair('stop_reason', TJSONNull.Create);

            var
            jUsage := TJSONObject.Create;
            jUsage.AddPair('input_tokens', TJSONNumber.Create(Prompt_tokens));
            jUsage.AddPair('output_tokens', TJSONNumber.Create(MsgToProcess.Completion_tokens));
            // Cache del message_start, con los mismos nombres que la API real:
            // asi ParseChat los lee por el camino de siempre y los acumula.
            if FStreamCacheRead > 0 then
              jUsage.AddPair('cache_read_input_tokens', TJSONNumber.Create(FStreamCacheRead));
            if FStreamCacheWrite > 0 then
              jUsage.AddPair('cache_creation_input_tokens', TJSONNumber.Create(FStreamCacheWrite));
            FStreamCacheRead  := 0;
            FStreamCacheWrite := 0;
            jSyntheticResponse.AddPair('usage', jUsage);

            var
            jContentArr := TJSonArray.Create;
            // Ordenamos los bloques para mantener la secuencia correcta
            var
            SortedKeys := TList<Integer>.Create(FStreamContentBlocks.Keys);
            try
              SortedKeys.Sort;
              for var Key in SortedKeys do
              begin
                streamBlock := FStreamContentBlocks[Key];
                var
                jBlockObj := TJSONObject.Create;

                // --- CASO 1: TEXTO ( + Citations) ---
                if (streamBlock.BlockType = 'text') then
                begin
                  jBlockObj.AddPair('type', 'text');
                  jBlockObj.AddPair('text', streamBlock.TextContent.ToString);

                  // Inyectar citas acumuladas (RAG / Web Search)
                  if streamBlock.CitationsBuffer.Count > 0 then
                    jBlockObj.AddPair('citations', streamBlock.CitationsBuffer.Clone as TJSonArray);

                  jContentArr.Add(jBlockObj);
                end

                // --- CASO 2: USO DE HERRAMIENTAS (Tool Use) ---
                else if (streamBlock.BlockType = 'tool_use') and Assigned(streamBlock.ToolFunction) then
                begin
                  jBlockObj.AddPair('type', 'tool_use');
                  jBlockObj.AddPair('id', streamBlock.ToolFunction.Id);
                  jBlockObj.AddPair('name', streamBlock.ToolFunction.Name);

                  var
                  sArgs := streamBlock.JsonContent.ToString;
                  if sArgs.IsEmpty then
                    sArgs := '{}';

                  try
                    var
                    jInputObj := TJSONObject.ParseJSONValue(sArgs);
                    if Assigned(jInputObj) then
                      jBlockObj.AddPair('input', jInputObj)
                    else
                      jBlockObj.AddPair('input', TJSONObject.Create);
                  except
                    jBlockObj.AddPair('input', TJSONObject.Create);
                  end;
                  jContentArr.Add(jBlockObj);
                end

                // --- CASO 3: THINKING (Claude 4.5 / 3.7) ---
                else if (streamBlock.BlockType = 'thinking') then
                begin
                  jBlockObj.AddPair('type', 'thinking');
                  jBlockObj.AddPair('thinking', streamBlock.TextContent.ToString);
                  if streamBlock.Signature.Length > 0 then
                    jBlockObj.AddPair('signature', streamBlock.Signature.ToString);
                  jContentArr.Add(jBlockObj);
                end

                // --- CASO 4: BLOQUES GEN?RICOS (Code Execution Results, etc.) ---
                // Captura 'bash_code_execution_tool_result' donde viene el file_id
                else
                begin
                  jBlockObj.AddPair('type', streamBlock.BlockType);

                  // A. Restaurar metadatos (ej: tool_use_id) capturados en content_block_start
                  if Assigned(streamBlock.ExtraData) and (streamBlock.ExtraData.Count > 0) then
                  begin
                    for var Pair in streamBlock.ExtraData do
                      jBlockObj.AddPair(Pair.JsonString.Value, Pair.JsonValue.Clone as TJSONValue);
                  end;

                  // B. Restaurar contenido acumulado (JSON del resultado)
                  if streamBlock.JsonContent.Length > 0 then
                  begin
                    try
                      var
                      jCont := TJSONObject.ParseJSONValue(streamBlock.JsonContent.ToString);
                      if Assigned(jCont) then
                        jBlockObj.AddPair('content', jCont); // Generalmente es un objeto o array
                    except
                      // Fallback si no es JSON v?lido
                    end;
                  end;

                  jContentArr.Add(jBlockObj);
                end;
              end;
              jSyntheticResponse.AddPair('content', jContentArr);
            finally
              SortedKeys.Free;
            end;

            // 3. Llamamos a ParseChat con la referencia local.
            // Si esto dispara un nuevo Run, FStreamResponseMsg (Global) ya estar? libre.
            ParseChat(jSyntheticResponse, MsgToProcess);

          finally
            jSyntheticResponse.Free;

            // ISSUE #105/#118: en async, TAiChat.RunNew LIBERA su ResMsg justo despues de
            // disparar el POST (ver rama "if FClient.Asynchronous then ResMsg.Free" en
            // uMakerAi.Chat.pas) y NO lo deja en FMessages. Por eso el intento previo de
            // reconciliar con FAsyncResMsg nunca funcionaba: apuntaba a un objeto ya
            // liberado. El mensaje del assistant se construye AQUI en MsgToProcess, asi
            // que lo archivamos directamente cuando es la respuesta FINAL (sin tool-loop
            // en curso: FBusy=False y sin tool_calls). Mismo patron que TAiChat/TAiOpenChat.
            // Si hubo tool_use, ParseChat ya agrego su propio mensaje (assistant + tool),
            // por lo que aqui MsgToProcess es descartable. Fix propuesto por @martijntonies.
            if Assigned(MsgToProcess) and (FMessages.IndexOf(MsgToProcess) = -1) then
            begin
              if (not FBusy) and (MsgToProcess.Tool_calls = '') then
              begin
                MsgToProcess.Id := FMessages.Count + 1;
                FMessages.Add(MsgToProcess);
                MsgToProcess := nil; // propiedad transferida a FMessages; no liberar abajo
              end;
              if Assigned(MsgToProcess) then
                MsgToProcess.Free;
            end;

            // Si ParseChat disparó un Run recursivo por tool calls, FBusy quedó True
            // (puesto por el InternalRunCompletions del nuevo round) y ya llamó
            // ClearStreamState antes de iniciar la nueva petición HTTP.
            // Limpiar aquí en ese caso crea una race con los callbacks del nuevo round.
            // Solo limpiamos cuando NO hay un run recursivo en curso (FBusy=False,
            // que es lo que hace el path sin tools en ParseChat antes de retornar).
            if not FBusy then
            begin
              FStreamBuffer.Clear;
              FStreamContentBlocks.Clear;
              FStreamLastEventType := '';
            end;
          end;
        end;
      end

      // =======================================================================
      // EVENTO: Error
      // =======================================================================
      Else If AnsiLowerCase(eventType) = 'error' then
      begin
        var
        jError := jData.GetValue<TJSONObject>('error');
        var
        ErrMsg := 'Unknown Error';
        if Assigned(jError) then
          ErrMsg := jError.GetValue<string>('message', 'Unknown');

        DoError(AiFmt('chat.err.claude_stream', [ErrMsg]), nil);
        ClearStreamState;
        FBusy := False;
        FPendingToolRun := False;
      end;

    finally
      jData.Free;
      FStreamLastEventType := '';
    end;
  end;
end;

procedure TAiClaudeChat.ClearStreamState;
begin
  FStreamBuffer.Clear;
  FStreamContentBlocks.Clear;
  FreeAndNil(FStreamResponseMsg);
  FStreamLastEventType := '';
end;

procedure TAiClaudeChat.ConfigureAutoContextClearing(TriggerTokens: Integer; KeepLast: Integer);
begin
  // Limpia configuraciones previas para evitar duplicados
  FContextConfig.Clear;

  // Agregar la regla de limpieza de herramientas
  // TriggerTokens: Cuando el prompt supere este tama?o
  // KeepLast: Mantener los ?ltimos N usos de herramientas (para no perder contexto inmediato)
  // ClearAtLeast: 0 (Default, deja que Claude decida cu?nto borrar)
  FContextConfig.AddRule_ClearTools(TriggerTokens, KeepLast, 0);
end;

// --- Internal Overrides ---

function TAiClaudeChat.InternalAddMessage(aMsg: TAiChatMessage): TAiChatMessage;
Var
  Respuesta: String;
  MF: TAiMediaFile;
  Procesado: Boolean;
begin
  Try

    // Adiciona el mensaje a la lista
    aMsg.Id := FMessages.Count + 1;
    FMessages.Add(aMsg);

    If Assigned(FOnAddMessage) then
    Begin
      FOnAddMessage(Self, aMsg, Nil, aMsg.Role, aMsg.Prompt);
    End;

    // Procesamiento de archivos adjuntos (MediaFiles)
    // Si hay archivos que requieren pre-procesamiento (ej: OCR local, conversi?n), se hace aqu?.
    For MF in aMsg.MediaFiles do
    Begin
      Procesado := False;
      DoProcessMediaFile(aMsg.Prompt, MF, Respuesta, Procesado); // Env?a el archivo por si lo quiere procesar otra AI especializada
      MF.Procesado := Procesado;
      MF.Transcription := Respuesta;
      // Guarda las transcripciones en los MediaFile
    End;

    FLastPrompt := aMsg.Prompt; // Actualiza el ?ltimo prompt registrado

    If Assigned(FOnBeforeSendMessage) then
      FOnBeforeSendMessage(Self, aMsg);

    Result := aMsg;

  Except
    on E: Exception do
      raise Exception.CreateFmt(AiStr('chat.add_message_error'), [E.Message]);
  End;
end;

function TAiClaudeChat.GetMessages: TJSonArray;
var
  LMessage: TAiChatMessage;
  LMessageObj, LPartObj, LSourceObj, LThinkingObj: TJSONObject;
  LContentArray: TJSonArray;
  LMediaFile: TAiMediaFile;
  MediaArr: TAiMediaFilesArray;
  bHasContent: Boolean;
  IsCodeExecutionEnabled: Boolean;
  TargetCategories: TAiFileCategories;
  LLastContent: TJSonArray;
  LSupportsMidSystem: Boolean;
begin
  Result := TJSonArray.Create;
  LLastContent := nil; // contenido del ultimo mensaje emitido (auto-cache del ultimo turno)

  // Mensajes {role:"system"} dentro del historial (mid-conversation): solo
  // opus-5/4.8/fable/mythos. En modelos sin soporte se degradan a un turno
  // user envuelto en <system-reminder> (mismo perfil de cache, sin 400)
  LSupportsMidSystem := IsClaudeMidSystemCapable(
    TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model));

  // Verificamos si el Code Interpreter est? activo
  IsCodeExecutionEnabled := cap_CodeInterpreter in ModelConfig.ModelCaps;

  // --- L?GICA DE FILTRADO DIN?MICO ---
  if IsCodeExecutionEnabled then
    // Si hay Code Execution, permitimos TODO (Excel, Zip, Code, etc.)
    // Construimos un set con todos los valores posibles del enum
    TargetCategories := [Low(TAiFileCategory) .. High(TAiFileCategory)]
  else
    // Si no, somos estrictos y solo permitimos lo que el componente diga (Vision, PDF)
    TargetCategories := Self.GetModelInputFileTypes;

  for LMessage in Self.Messages do
  begin
    LMessageObj := TJSONObject.Create;
    // Anthropic no acepta role 'tool' (convenci?n OpenAI usada por historiales
    // externos): los tool_result van dentro de un mensaje 'user'.
    if SameText(LMessage.Role, 'tool') then
      LMessageObj.AddPair('role', 'user')
    else if SameText(LMessage.Role, 'system') and (not LSupportsMidSystem) then
      LMessageObj.AddPair('role', 'user') // fallback <system-reminder> (caso 3)
    else
      LMessageObj.AddPair('role', LMessage.Role);
    LContentArray := TJSonArray.Create;

    // -------------------------------------------------------------------------
    // CASO 1: Resultado de Herramienta (Role: User o 'tool' estilo OpenAI)
    // -------------------------------------------------------------------------
    if ((LMessage.Role = 'user') or SameText(LMessage.Role, 'tool')) and (not LMessage.ToolCallId.IsEmpty) then
    begin
      LPartObj := TJSONObject.Create;
      LPartObj.AddPair('type', 'tool_result');
      LPartObj.AddPair('tool_use_id', LMessage.ToolCallId);

      MediaArr := LMessage.MediaFiles.GetMediaList([Tfc_Image, Tfc_pdf], False);
      if Length(MediaArr) = 0 then
      begin
        // Sin archivos adjuntos: content como string simple
        LPartObj.AddPair('content', LMessage.Prompt);
      end
      else
      begin
        // Con archivos adjuntos: content como array [text, image/document, ...]
        var LToolContent := TJSonArray.Create;
        var LTextBlock := TJSONObject.Create;
        LTextBlock.AddPair('type', 'text');
        LTextBlock.AddPair('text', LMessage.Prompt);
        LToolContent.Add(LTextBlock);
        for LMediaFile in MediaArr do
        begin
          var LFileBlock := TJSONObject.Create;
          if LMediaFile.FileCategory = Tfc_pdf then
          begin
            // Documento PDF
            LFileBlock.AddPair('type', 'document');
            var LDocSource := TJSONObject.Create;
            LDocSource.AddPair('type', 'base64');
            LDocSource.AddPair('media_type', LMediaFile.MimeType);
            LDocSource.AddPair('data', LMediaFile.Base64);
            LFileBlock.AddPair('source', LDocSource);
          end
          else
          begin
            // Imagen
            LFileBlock.AddPair('type', 'image');
            LSourceObj := TJSONObject.Create;
            LSourceObj.AddPair('type', 'base64');
            LSourceObj.AddPair('media_type', LMediaFile.MimeType);
            LSourceObj.AddPair('data', LMediaFile.Base64);
            LFileBlock.AddPair('source', LSourceObj);
          end;
          LToolContent.Add(LFileBlock);
        end;
        LPartObj.AddPair('content', LToolContent);
      end;

      LContentArray.Add(LPartObj);

      // Un archivo de datos que trae la herramienta (Excel, Word, CSV...) entra
      // al contenedor de code_execution: container_upload en el mismo mensaje
      // 'user' del tool_result. Ya va subido (auto-upload de los mensajes user).
      // Sin esto un programa no podia abrir un archivo que una herramienta le
      // acababa de traer (p. ej. del Drive de la persona).
      if IsCodeExecutionEnabled then
        for LMediaFile in LMessage.MediaFiles do
          if (not LMediaFile.IdFile.IsEmpty) and
             not (LMediaFile.FileCategory in [Tfc_Image, Tfc_pdf]) then
          begin
            var LUpload := TJSONObject.Create;
            LUpload.AddPair('type', 'container_upload');
            LUpload.AddPair('file_id', LMediaFile.IdFile);
            LContentArray.Add(LUpload);
          end;
    end

    // -------------------------------------------------------------------------
    // CASO 2: Mensaje del Asistente (Texto / Thinking / Tool Request)
    // -------------------------------------------------------------------------
    else if (LMessage.Role = 'assistant') then
    begin
      // 0. Bloque de compaction preservado (si este turno lo trajo): debe ir
      // primero — el API lo usa para reemplazar el historial compactado
      var LCompactRaw: string;
      if FCompactionBlocks.TryGetValue(LMessage, LCompactRaw) then
      begin
        var LCompactVal := TJSONObject.ParseJSONValue(LCompactRaw);
        if LCompactVal is TJSONObject then
          LContentArray.Add(TJSONObject(LCompactVal))
        else
          LCompactVal.Free;
      end;

      // A. Thinking Block
      if (FEnableThinking) and (LMessage.ReasoningContent <> '') and (LMessage.ThinkingSignature <> '') then
      begin
        LThinkingObj := TJSONObject.Create;
        LThinkingObj.AddPair('type', 'thinking');
        LThinkingObj.AddPair('thinking', LMessage.ReasoningContent);
        LThinkingObj.AddPair('signature', LMessage.ThinkingSignature);
        LContentArray.Add(LThinkingObj);
      end;

      // B. Texto visible
      if not LMessage.Prompt.IsEmpty then
      begin
        LPartObj := TJSONObject.Create;
        LPartObj.AddPair('type', 'text');
        LPartObj.AddPair('text', LMessage.Prompt);

        if (LMessage.CacheControl) and (FCacheCount < 4) then
        begin
          var
          jCache := TJSONObject.Create;
          jCache.AddPair('type', 'ephemeral');
          if FCacheTTL <> '' then
            jCache.AddPair('ttl', FCacheTTL);
          LPartObj.AddPair('cache_control', jCache);
          Inc(FCacheCount);
        end;

        LContentArray.Add(LPartObj);
      end;

      // C. Tool Use Blocks
      if LMessage.Tool_calls <> '' then
      begin
        try

{$IF CompilerVersion < 35}
          var
          LToolUseArray := TJSONUtils.ParseAsArray(LMessage.Tool_calls) as TJSonArray;
{$ELSE}
          var
          LToolUseArray := TJSonArray.ParseJSONValue(LMessage.Tool_calls) as TJSonArray;
{$ENDIF}
          if Assigned(LToolUseArray) then
          begin
            for var Val in LToolUseArray do
            begin
              var JTC := Val as TJSONObject;
              if SameText(JTC.GetValue<string>('type', ''), 'function') then
              begin
                // Formato OpenAI {"type":"function","function":{name,arguments}}
                // (historiales multi-turn externos) → bloque tool_use Anthropic.
                var JUse := TJSONObject.Create;
                JUse.AddPair('type', 'tool_use');
                JUse.AddPair('id', JTC.GetValue<string>('id', ''));
                var JFn := JTC.GetValue<TJSONObject>('function', nil);
                if Assigned(JFn) then
                begin
                  JUse.AddPair('name', JFn.GetValue<string>('name', ''));
                  var JArgs := TJSONObject.ParseJSONValue(JFn.GetValue<string>('arguments', '{}'));
                  if JArgs is TJSONObject then
                    JUse.AddPair('input', JArgs)
                  else
                  begin
                    JArgs.Free;
                    JUse.AddPair('input', TJSONObject.Create);
                  end;
                end;
                LContentArray.Add(JUse);
              end
              else
                LContentArray.Add(Val.Clone as TJSONObject);
            end;
            LToolUseArray.Free;
          end;
        except
          on E: Exception do LogDebug('Tool calls parse error: ' + E.Message);
        end;
      end;
    end

    // -------------------------------------------------------------------------
    // CASO 3: Mensaje Est?ndar de Usuario (Texto + Archivos)
    // -------------------------------------------------------------------------
    else
    begin
      bHasContent := False;

      // A. Texto
      if not LMessage.Prompt.IsEmpty then
      begin
        LPartObj := TJSONObject.Create;
        LPartObj.AddPair('type', 'text');
        // Mensaje system en modelo sin soporte mid-conversation: degradar a
        // turno user con envoltura <system-reminder> (fallback documentado)
        if SameText(LMessage.Role, 'system') and (not LSupportsMidSystem) then
          LPartObj.AddPair('text', '<system-reminder>' + sLineBreak +
            LMessage.Prompt + sLineBreak + '</system-reminder>')
        else
          LPartObj.AddPair('text', LMessage.Prompt);

        if (LMessage.CacheControl) and (FCacheCount < 4) then
        begin
          var
          jCache := TJSONObject.Create;
          jCache.AddPair('type', 'ephemeral');
          if FCacheTTL <> '' then
            jCache.AddPair('ttl', FCacheTTL);
          LPartObj.AddPair('cache_control', jCache);
          Inc(FCacheCount);
        end;

        LContentArray.Add(LPartObj);
        bHasContent := True;
      end;

      // B. Archivos (MediaFiles) - USANDO EL FILTRO DIN?MICO
      MediaArr := LMessage.MediaFiles.GetMediaList(TargetCategories, False);

      for LMediaFile in MediaArr do
      begin
        LPartObj := TJSONObject.Create;

        // --- SUB-CASO 3.1: IM?GENES ---
        if LMediaFile.FileCategory = Tfc_Image then
        begin
          LPartObj.AddPair('type', 'image');
          LSourceObj := TJSONObject.Create;

          if not LMediaFile.IdFile.IsEmpty then
          begin
            LSourceObj.AddPair('type', 'file');
            LSourceObj.AddPair('file_id', LMediaFile.IdFile);
          end
          else
          begin
            LSourceObj.AddPair('type', 'base64');
            // Detecci?n autom?tica de MimeType (Como corregimos antes)
            var
              RealMime: string := LMediaFile.MimeType;
            var
              B64Head: string := Copy(LMediaFile.Base64, 1, 15);
            if StartsStr('iVBORw', B64Head) then
              RealMime := 'image/png'
            else if StartsStr('/9j/', B64Head) then
              RealMime := 'image/jpeg'
            else if StartsStr('R0lGOD', B64Head) then
              RealMime := 'image/gif'
            else if StartsStr('UklGR', B64Head) then
              RealMime := 'image/webp';

            LSourceObj.AddPair('media_type', RealMime);
            LSourceObj.AddPair('data', LMediaFile.Base64);
          end;
          LPartObj.AddPair('source', LSourceObj);
        end

        // --- SUB-CASO 3.2: CONTAINER UPLOAD (Code Interpreter + Data Files) ---
        // Aqu? entrar? el Excel, CSV, etc.
        else if IsCodeExecutionEnabled and (not LMediaFile.IdFile.IsEmpty) then
        begin
          LPartObj.AddPair('type', 'container_upload');
          LPartObj.AddPair('file_id', LMediaFile.IdFile);
        end

        // --- SUB-CASO 3.3: DOCUMENTOS (PDFs para visi?n) ---
        else
        begin
          LPartObj.AddPair('type', 'document');
          LSourceObj := TJSONObject.Create;

          if not LMediaFile.IdFile.IsEmpty then
          begin
            LSourceObj.AddPair('type', 'file');
            LSourceObj.AddPair('file_id', LMediaFile.IdFile);
          end
          else if not LMediaFile.UrlMedia.IsEmpty then
          begin
            // URL directa — Claude descarga el documento sin necesidad de subida previa
            LSourceObj.AddPair('type', 'url');
            LSourceObj.AddPair('url', LMediaFile.UrlMedia);
          end
          else if LMediaFile.FileCategory = Tfc_Text then
          begin
            // Texto plano — enviar decodificado, no como base64
            var LBytes := TNetEncoding.Base64.DecodeStringToBytes(LMediaFile.Base64);
            LSourceObj.AddPair('type', 'text');
            LSourceObj.AddPair('data', TEncoding.UTF8.GetString(LBytes));
          end
          else
          begin
            LSourceObj.AddPair('type', 'base64');
            LSourceObj.AddPair('media_type', LMediaFile.MimeType);
            LSourceObj.AddPair('data', LMediaFile.Base64);
          end;

          LPartObj.AddPair('source', LSourceObj);

          // Title: priorizar LMediaFile.Title, fallback a FileName
          if not LMediaFile.Title.IsEmpty then
            LPartObj.AddPair('title', LMediaFile.Title)
          else if not LMediaFile.FileName.IsEmpty then
            LPartObj.AddPair('title', LMediaFile.FileName);

          // Context
          if not LMediaFile.Context.IsEmpty then
            LPartObj.AddPair('context', LMediaFile.Context);

          // Citations (RAG Nativo)
          if LMediaFile.EnableCitations then
          begin
            var jCit := TJSONObject.Create;
            jCit.AddPair('enabled', TJSONBool.Create(True));
            LPartObj.AddPair('citations', jCit);
          end;
        end;

        if (LMediaFile.CacheControl) and (FCacheCount < 4) then
        begin
          var
          jCache := TJSONObject.Create;
          jCache.AddPair('type', 'ephemeral');
          if FCacheTTL <> '' then
            jCache.AddPair('ttl', FCacheTTL);
          LPartObj.AddPair('cache_control', jCache);
          Inc(FCacheCount);
        end;

        LContentArray.Add(LPartObj);
        bHasContent := True;
      end;

      if not bHasContent then
      begin
        LPartObj := TJSONObject.Create;
        LPartObj.AddPair('type', 'text');
        LPartObj.AddPair('text', ' ');
        LContentArray.Add(LPartObj);
      end;
    end;

    LMessageObj.AddPair('content', LContentArray);
    Result.Add(LMessageObj);
    LLastContent := LContentArray; // referencia al contenido del ultimo mensaje emitido
  end;

  // Conveniencia multi-turn: cachea el ultimo turno (su ultimo bloque) para que el
  // siguiente request lea TODO el historial previo desde cache. Solo si el cacheo de
  // contexto esta activo, queda presupuesto (<4 breakpoints) y el bloque no fue marcado
  // manualmente (CacheControl) para no duplicar el breakpoint.
  if FCacheCtxActive and (FCacheCount < 4) and Assigned(LLastContent) and (LLastContent.Count > 0) then
  begin
    var
    LLastBlock := LLastContent.Items[LLastContent.Count - 1] as TJSONObject;
    if LLastBlock.GetValue('cache_control') = nil then
    begin
      var
      jCacheLT := TJSONObject.Create;
      jCacheLT.AddPair('type', 'ephemeral');
      if FCacheTTL <> '' then
        jCacheLT.AddPair('ttl', FCacheTTL);
      LLastBlock.AddPair('cache_control', jCacheLT);
      Inc(FCacheCount);
    end;
  end;
end;

class function TAiClaudeChat.GetModels(aApiKey, aUrl: String): TStringList;
var
  Client: TNetHTTPClient;
  Headers: TNetHeaders;
  Res: IHTTPResponse;
  sUrl, EndPointUrl, sModel: string;
  jRes: TJSONObject;
  jArr: TJSonArray;
  JVal: TJSONValue;
  CustomModels: TArray<string>;
  I: Integer;
begin
  Result := TStringList.Create;
  try // ISSUE #114: si el cuerpo lanza, liberar Result para no fugarlo

  // 1. Determinar la URL base
  if aUrl <> '' then
    EndPointUrl := aUrl
  else
    EndPointUrl := GlAIUrl;

  sUrl := EndPointUrl + 'models';

  Client := TNetHTTPClient.Create(Nil);
  try
    // 2. Configurar Headers espec?ficos de Claude
    // Nota: Claude requiere 'x-api-key' en lugar de Bearer token, y la versi?n de la API
    Headers := [TNetHeader.Create('x-api-key', aApiKey), TNetHeader.Create('anthropic-version', CLAUDE_API_VERSION), TNetHeader.Create('content-type', 'application/json')];

    // 3. Ejecutar Petici?n GET
    Res := Client.Get(sUrl, nil, Headers);

    if Res.StatusCode = 200 then
    begin
      jRes := TJSONObject.ParseJSONValue(Res.ContentAsString) as TJSONObject;
      if Assigned(jRes) then
        try
          // 4. Parsear la respuesta JSON
          // La estructura es: { "data": [ {"id": "...", ...}, ... ] }
          if jRes.TryGetValue<TJSonArray>('data', jArr) then
          begin
            for JVal in jArr do
            begin
              if JVal is TJSONObject then
              begin
                // Extraer el ID del modelo (ej: "claude-sonnet-4-5-20250514")
                sModel := (JVal as TJSONObject).GetValue<string>('id', '');
                if sModel <> '' then
                  Result.Add(sModel);
              end;
            end;
          end;
        finally
          jRes.Free;
        end;

      // 5. Agregar modelos personalizados registrados localmente (si existen)
      // Esto es ?til si la API no devuelve modelos finetuned o nuevos que a?n no lista
      CustomModels := TAiChatFactory.Instance.GetCustomModels(GetDriverName);
      for I := Low(CustomModels) to High(CustomModels) do
      begin
        if Result.IndexOf(CustomModels[I]) = -1 then
          Result.Add(CustomModels[I]);
      end;

    end
    else
    begin
      // Manejo de errores HTTP
      raise Exception.CreateFmt(AiStr('chat.claude.models_error'), [Res.StatusCode, Res.ContentAsString(TEncoding.UTF8)]);
    end;

  finally
    Client.Free;
  end;
  except // ISSUE #114: el camino de error no debe dejar huerfano el Result
    Result.Free;
    raise;
  end;
end;

function TAiClaudeChat.GetToolJson(aToolFormat: TToolFormat): TJSonArray;
begin
  Result := Nil;
  var
  JsonStr := Trim(inherited GetTools(tfClaude).Text);
  if (JsonStr = '') or (not Tool_Active) then
    Exit;
  Result := TJSONObject.ParseJSONValue(JsonStr) as TJSonArray;
end;

function TAiClaudeChat.ExtractToolCallFromJson(jChoices: TJSonArray): TAiToolsFunctions;
Var
  Arg: TJSONObject;
  JVal1: TJSONValue;
  Fun: TAiToolsFunction;
begin
  Result := TAiToolsFunctions.Create;
  For JVal1 in jChoices do
  Begin
    if JVal1.GetValue<String>('type') = 'tool_use' then
    begin
      Fun := TAiToolsFunction.Create;
      Fun.Id := JVal1.GetValue<String>('id');
      Fun.&Type := 'function';
      Fun.Name := JVal1.GetValue<String>('name');
      if JVal1.TryGetValue<TJSONObject>('input', Arg) then
      begin
        Fun.Arguments := Arg.Format;
      end;
      Result.Add(Fun.Id, Fun);
    end;
  End;
end;

function TAiClaudeChat.ExtractToolCallJson(jChoices: TJSonArray): TJSonArray;
Var
  jObj, Arg: TJSONObject;
  JVal1: TJSONValue;
begin
  Result := TJSonArray.Create;
  For JVal1 in jChoices do
  Begin
    if JVal1.GetValue<String>('type') = 'tool_use' then
    begin
      jObj := TJSONObject.Create;
      jObj.AddPair('type', 'tool_use');
      jObj.AddPair('id', JVal1.GetValue<String>('id'));
      jObj.AddPair('name', JVal1.GetValue<String>('name'));
      if JVal1.TryGetValue<TJSONObject>('input', Arg) then
        jObj.AddPair('input', TJSONObject(Arg.Clone));
      Result.Add(jObj);
    end;
  End;
end;

// --- File Management Implementation ---

function TAiClaudeChat.UploadFile(aMediaFile: TAiMediaFile): String;
var
  Client: TNetHTTPClient;
  Headers: TNetHeaders;
  Body: TMultipartFormData;
  ResponseStream: TMemoryStream;
  Res: IHTTPResponse;
  jObj: TJSONObject;
  TempStream: TMemoryStream;
begin
  Result := '';
  if not Assigned(aMediaFile) or (aMediaFile.Content.Size = 0) then
    raise Exception.Create(AiStr('chat.empty_file_content'));

  Client := TNetHTTPClient.Create(Nil);
  ResponseStream := TMemoryStream.Create;
  Body := TMultipartFormData.Create;
  TempStream := TMemoryStream.Create;
  try
    Headers := GetFileHeaders;
    aMediaFile.Content.Position := 0;
    TempStream.LoadFromStream(aMediaFile.Content);
    TempStream.Position := 0;

{$IF CompilerVersion >= 36}
    Body.AddStream('file', TempStream, False, aMediaFile.FileName, aMediaFile.MimeType);
{$ELSE}
    Body.AddStream('file', TempStream, aMediaFile.FileName, aMediaFile.MimeType);
{$ENDIF}
    Body.AddField('purpose', 'assistants'); // Claude usually infers, but good practice

    Res := Client.Post(Url + 'files', Body, ResponseStream, Headers);

    if Res.StatusCode = 200 then
    begin
      jObj := TJSONObject.ParseJSONValue(Res.ContentAsString) as TJSONObject;
      try
        Result := jObj.GetValue<string>('id');
        aMediaFile.IdFile := Result;
      finally
        jObj.Free;
      end;
    end
    else
      raise Exception.CreateFmt(AiStr('chat.upload_error'), [Res.StatusCode, Res.ContentAsString]);
  finally
    Body.Free;
    ResponseStream.Free;
    Client.Free;
    TempStream.Free;
  end;
end;

function TAiClaudeChat.RetrieveFile(aFileId: string): TAiMediaFile;
var
  Client: TNetHTTPClient;
  Res: IHTTPResponse;
  jObj: TJSONObject;
begin
  if aFileId.IsEmpty then
    Exit(nil);
  Client := TNetHTTPClient.Create(Nil);
  try
    Res := Client.Get(Url + 'files/' + aFileId, nil, GetFileHeaders);
    if Res.StatusCode = 200 then
    begin
      jObj := TJSONObject.ParseJSONValue(Res.ContentAsString) as TJSONObject;
      try
        Result := TAiMediaFile.Create;
        Result.IdFile := jObj.GetValue<string>('id');
        Result.FileName := jObj.GetValue<string>('filename');
      finally
        jObj.Free;
      end;
    end
    else
      raise Exception.Create(AiStr('chat.retrieve_file_error'));
  finally
    Client.Free;
  end;
end;

function TAiClaudeChat.RetrieveFileList: TAiMediaFiles;
var
  Client: TNetHTTPClient;
  Res: IHTTPResponse;
  jRes: TJSONObject;
  jArr: TJSonArray;
  JVal: TJSONValue;
  MF: TAiMediaFile;
begin
  Result := TAiMediaFiles.Create;
  Client := TNetHTTPClient.Create(Nil);
  try
    Res := Client.Get(Url + 'files', nil, GetFileHeaders);
    if Res.StatusCode = 200 then
    begin
      jRes := TJSONObject.ParseJSONValue(Res.ContentAsString) as TJSONObject;
      if Assigned(jRes) then
      try
        if jRes.TryGetValue<TJSonArray>('data', jArr) then
          for JVal in jArr do
            if JVal is TJSONObject then
            begin
              MF := TAiMediaFile.Create;
              MF.IdFile := (JVal as TJSONObject).GetValue<string>('id', '');
              MF.FileName := (JVal as TJSONObject).GetValue<string>('filename', '');
              Result.Add(MF);
            end;
      finally
        jRes.Free;
      end;
    end
    else
      raise Exception.CreateFmt(AiStr('chat.file_list_error'),
        [Res.StatusCode, Res.ContentAsString]);
  finally
    Client.Free;
  end;
end;

function IsClaudeComputerToolName(const AName: string): Boolean;
// Miembros de computer_toolset_20260801. El toolset sustituyo al tool unico
// 'computer' (que discriminaba por el campo 'action') por 17 herramientas con
// nombre propio. Se acepta ademas 'computer' para historiales anteriores.
const
  CComputerTools: array [0 .. 17] of string = ('computer', 'left_click',
    'right_click', 'middle_click', 'double_click', 'triple_click',
    'left_click_drag', 'left_mouse_down', 'left_mouse_up', 'mouse_move',
    'cursor_position', 'key', 'hold_key', 'type', 'scroll', 'wait',
    'screenshot', 'zoom');
var
  I: Integer;
begin
  Result := False;
  for I := Low(CComputerTools) to High(CComputerTools) do
    if SameText(AName, CComputerTools[I]) then
      Exit(True);
end;

procedure TAiClaudeChat.DoCallFunction(ToolCall: TAiToolsFunction);
var
  LScreenshot: TAiMediaFile;
begin
  // 0. Computer Use nativo de Claude. Con computer_toolset_20260801 el nombre del
  //    tool ES la accion (left_click, key, scroll, zoom...), asi que se despacha
  //    por nombre. Se exige cap_ComputerUse para que nombres genericos como 'type'
  //    o 'wait' no secuestren funciones de usuario con el mismo nombre.
  if IsClaudeComputerToolName(ToolCall.Name) and
     (cap_ComputerUse in ModelConfig.ModelCaps) and
     Assigned(ChatTools.ComputerUseTool) then
  begin
    if Assigned(FOnCallToolFunction) then
      FOnCallToolFunction(Self, ToolCall);

    if ToolCall.Response = '' then
    begin
      LScreenshot := nil;
      try
        ChatTools.ComputerUseTool.TranslateClaudeToolCall(ToolCall);
        ToolCall.Response := ChatTools.ComputerUseTool.ProcessToolCall(ToolCall, LScreenshot);
        if Assigned(LScreenshot) then
          // El screenshot debe ir en ToolCall.MediaFiles: ParseChat lo copia al
          // ToolMsg ('user' + tool_use_id) que se serializa como tool_result con
          // bloque image. (Antes iba a ResMsg —mensaje del assistant— y nunca
          // llegaba al modelo, dejando a Claude "ciego".)
          ToolCall.MediaFiles.Add(LScreenshot);
      except
        on E: Exception do
        begin
          FreeAndNil(LScreenshot);
          ToolCall.Response := Format('{"output":"error: %s","url":"%s"}',
            [E.Message, ChatTools.ComputerUseTool.CurrentUrl]);
        end;
      end;
    end;
    Exit;
  end;

  // ---------------------------------------------------------------------------
  // 1. Interceptar Herramienta BASH / SHELL
  // ---------------------------------------------------------------------------
  if (ToolCall.Name = 'bash') then
  begin
    // A. Prioridad: Evento de Usuario (OnCallToolFunction)
    // Permite al programador interceptar, modificar o bloquear el comando antes de ejecutarlo.
    if Assigned(FOnCallToolFunction) then
      FOnCallToolFunction(Self, ToolCall);

    // B. Ejecuci?n Autom?tica (Componente TAiShell)
    // Si el usuario no llen? la respuesta en el evento anterior y tenemos el componente:
    if (ToolCall.Response = '') and Assigned(ChatTools.ShellTool) then
    begin
      // Asegurar que est? activo
      if not ChatTools.ShellTool.Active then
        ChatTools.ShellTool.Active := True;

      // Ejecutar el comando en la sesi?n persistente
      ToolCall.Response := ChatTools.ShellTool.Execute(ToolCall.Id, ToolCall.Arguments);
    end;

    // Si no hay componente ni evento, Claude recibir? una respuesta vac?a o error,
    // lo cual est? bien, pero idealmente ChatTools.ShellTool deber?a estar asignado.
    Exit;
  end;

  // 2. Interceptar Herramienta de Edici?n Nativa
  if ((ToolCall.Name = 'str_replace_based_edit_tool') or (ToolCall.Name = 'str_replace_editor')) and Assigned(ChatTools.TextEditorTool) then
  begin
    ToolCall.Response := ChatTools.TextEditorTool.Execute(ToolCall.Arguments);
    Exit;
  end;

  // 3. Verificar Componente Externo (AiFunctions)
  if Assigned(AiFunctions) and AiFunctions.DoCallFunction(ToolCall) then
  begin
    Exit;
  end;

  // 4. Evento de Usuario
  if Assigned(FOnCallToolFunction) then
    FOnCallToolFunction(Self, ToolCall);
end;

function TAiClaudeChat.DownLoadFile(aMediaFile: TAiMediaFile): String;
var
  Client: TNetHTTPClient;
  Res: IHTTPResponse;
  Headers: TNetHeaders;
  MemStream: TMemoryStream;
begin
  Result := '';
  if (not Assigned(aMediaFile)) or (aMediaFile.IdFile.IsEmpty) then
    raise Exception.Create(AiStr('chat.file_id_missing'));

  Client := TNetHTTPClient.Create(Nil);
  MemStream := TMemoryStream.Create;
  try
    // Usamos GetFileHeaders que ya incluye 'anthropic-beta: files-api-2025-04-14'
    Headers := GetFileHeaders;

    // Endpoint: https://api.anthropic.com/v1/files/{file_id}/content
    Res := Client.Get(Url + 'files/' + aMediaFile.IdFile + '/content', MemStream, Headers);

    if Res.StatusCode = 200 then
    begin
      // Guardar en el objeto MediaFile
      MemStream.Position := 0;
      aMediaFile.Content.CopyFrom(MemStream, 0);
      aMediaFile.Content.Position := 0;

      // El nombre REAL que el codigo le dio al archivo esta en los metadatos
      // (GET files/{id} -> "filename"). La heuristica que lo deduce del codigo
      // Python falla a menudo y deja "generated_file_<id>.ext". Un GET extra
      // por archivo es despreciable frente a la ejecucion; si falla, queda la
      // heuristica y el fallback por Content-Type de abajo.
      try
        var MetaRes := Client.Get(Url + 'files/' + aMediaFile.IdFile, nil, Headers);
        if MetaRes.StatusCode = 200 then
        begin
          var jMeta := TJSONObject.ParseJSONValue(MetaRes.ContentAsString) as TJSONObject;
          if Assigned(jMeta) then
          try
            var RealName := jMeta.GetValue<string>('filename', '');
            // Solo el nombre: nunca una ruta del sandbox.
            var SlashPos := RealName.LastDelimiter('/\');
            if SlashPos >= 0 then
              RealName := RealName.Substring(SlashPos + 1);
            if RealName <> '' then
              aMediaFile.FileName := RealName;
          finally
            jMeta.Free;
          end;
        end;
      except
        // sin metadatos: se conserva el nombre heuristico
      end;

      // Use HTTP Content-Type header to fix extension when filename is a .bin fallback
      var ContentType := Res.GetHeaderValue('Content-Type');
      // Strip charset/boundary suffix: "audio/wav; charset=utf-8" → "audio/wav"
      var SemiPos := Pos(';', ContentType);
      if SemiPos > 0 then
        ContentType := Trim(Copy(ContentType, 1, SemiPos - 1));
      if (ContentType <> '') and
         (not SameText(ContentType, 'application/octet-stream')) and
         (aMediaFile.FileName.EndsWith('.bin') or aMediaFile.FileName.IsEmpty) then
      begin
        var Ext := GetFileExtensionFromMimeType(ContentType);
        if Ext <> '' then
        begin
          if aMediaFile.FileName.IsEmpty then
            aMediaFile.FileName := aMediaFile.IdFile + '.' + Ext
          else
            aMediaFile.FileName := ChangeFileExt(aMediaFile.FileName, '.' + Ext);
        end;
      end;

      if aMediaFile.FileName.IsEmpty then
        aMediaFile.FileName := aMediaFile.IdFile + '.bin'; // Default

      Result := aMediaFile.IdFile;
    end
    else
      raise Exception.CreateFmt(AiStr('chat.download_error'), [Res.StatusCode, Res.ContentAsString]);
  finally
    MemStream.Free;
    Client.Free;
  end;
end;

function TAiClaudeChat.DeleteFile(aMediaFile: TAiMediaFile): String;
var
  Client: TNetHTTPClient;
  Res: IHTTPResponse;
  jObj: TJSONObject;
begin
  Client := TNetHTTPClient.Create(Nil);
  try
    Res := Client.Delete(Url + 'files/' + aMediaFile.IdFile, nil, GetFileHeaders);
    if Res.StatusCode = 200 then
    begin
      jObj := TJSONObject.ParseJSONValue(Res.ContentAsString) as TJSONObject;
      Result := jObj.GetValue<string>('id');
      jObj.Free;
    end;
  finally
    Client.Free;
  end;
end;

function TAiClaudeChat.CheckFileState(aMediaFile: TAiMediaFile): String;
var
  Tmp: TAiMediaFile;
begin
  Tmp := RetrieveFile(aMediaFile.IdFile);
  if Assigned(Tmp) then
  begin
    Result := Tmp.IdFile;
    Tmp.Free;
  end
  else
    Result := '';
end;

function TAiClaudeChat.UploadFileToCache(aMediaFile: TAiMediaFile; aTTL_Seconds: Integer): String;
begin
  Result := UploadFile(aMediaFile);
end;

initialization

TAiChatFactory.Instance.RegisterDriver(TAiClaudeChat);

end.
