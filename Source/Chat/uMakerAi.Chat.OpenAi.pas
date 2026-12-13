unit uMakerAi.Chat.OpenAi;

// MIT License
//
// Copyright (c) 2013 Gustavo Enr?quez - CimaMaker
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
// - Telegram: +57 3128441700
// - LinkedIn: https://www.linkedin.com/in/gustavo-enriquez-3937654a/
// - Youtube: https://www.youtube.com/@cimamaker3945
// - GitHub: https://github.com/gustavoeenriquez/

// La documentaci?n de esta librer?a se encuentra en
// https://platform.openai.com/docs/guides/migrate-to-responses

// no se ha implemtnado FileSearch, Retrieval, Mcp Remote ni DeepResearch directamente de la plataforma de openai
// https://platform.openai.com/docs/guides/tools-file-search

interface

uses
  System.SysUtils, System.Classes, System.Threading, System.Generics.Collections, System.IOUtils,
  System.NetEncoding, System.Net.URLClient, System.Net.HttpClient, System.StrUtils, System.Math,
  System.Net.Mime, System.Net.HttpClientComponent, System.JSON, Rest.JSON,
{$IF CompilerVersion < 35}
  uJSONHelper,
{$ENDIF}
  uMakerAi.ParamsRegistry, uMakerAi.Chat, uMakerAi.Core,
  uMakerAi.Tools.Functions, uMakerAi.Utils.CodeExtractor, uMakerAi.Utils.Process, uMakerAi.Chat.Messages,
  uMakerAi.Telemetry;

type

  // Evento para manejar manualmente la herramienta apply_patch.
  // Par?metros:
  // - OperationType: 'create_file', 'update_file', 'delete_file'.
  // - Path: Ruta del archivo objetivo.
  // - Diff: El contenido del parche (V4A diff).
  // - CallId: ID ?nico de la llamada.
  // - aStatus: Variable de retorno. Debe ser 'completed' o 'failed'.
  // - aOutput: Variable de retorno. Mensaje de ?xito o descripci?n del error.
  TAiApplyPatchEvent = procedure(Sender: TObject; const OperationType, Path, Diff: string; const CallId: string; var aStatus, aOutput: string) of object;

  // Evento para manejar comandos de shell.
  // Si Handled es True, el componente asume que el usuario llen? StdOut/StdErr/ExitCode.
  // Si Handled es False, el componente intentar? ejecutarlo autom?ticamente (si est? configurado).
  TAiShellCommandEvent = procedure(Sender: TObject; const Command: string; const CallId: string; var StdOut, StdErr: string; var ExitCode: Integer; var Handled: Boolean) of object;

  TAiReasoningSummary = (rsmDefault, rsmAuto, rsmConcise, rsmDetailed);

  TAiOpenChat = class(TAiChat)
  private
    FStore: Boolean;
    FTruncation: String;
    FParallel_ToolCalls: Boolean;
    FVerbosity: String;

    // Estado interno del endpoint Responses
    FResponseId: String;
    FResponseStatus: String; // completed, failed, in_progress, incomplete
    FOnApplyPatch: TAiApplyPatchEvent;
    FOnShellCommand: TAiShellCommandEvent;
    FAllowAutoShell: Boolean;
    FReasoningSummary: TAiReasoningSummary;
    FRecursionNeeded: Boolean;
    // Mensaje 'assistant' donde se va acumulando el texto del stream. Se
    // fija en 'response.created' porque al cerrar el turno el ultimo
    // mensaje del historial puede NO ser este (p.ej. un computer_call
    // crudo delegado), y volcar ahi FLastContent lo destruiria.
    FStreamTextMsg: TAiChatMessage;
    // Ultimo effort que se le mando al servidor en ESTA conversacion. Sirve
    // para decidir si hay que emitir un 'configuration_update' en vez de
    // cambiar el reasoning a nivel de peticion, que rompe el prefijo cacheado.
    FLastEffortSent: TAiThinkingLevel;
    // prompt_cache_options.mode (GPT-5.6+): '' = no se envia (default del
    // proveedor, que es 'implicit'), 'implicit' o 'explicit'.
    FPromptCacheMode: String;

    procedure SetStore(const Value: Boolean);
    procedure SetTruncation(const Value: String);
    procedure SetParallel_ToolCalls(const Value: Boolean);
    procedure SetVerbosity(const Value: String);

  protected
    // Sobrescritura de métodos del Core para adaptar al nuevo API
    procedure OnInternalReceiveData(const Sender: TObject; AContentLength, AReadCount: Int64; var AAbort: Boolean); Override;
    Procedure ParseChat(jObj: TJSonObject; ResMsg: TAiChatMessage); Override;
    Function InitChatCompletions: String; Override;
    Function GetTools(Funcion: TAiFunctions): TJSonArray; Reintroduce;

    // M?todos internos
    procedure UpdateResponseStatus(aStatus: String);
    procedure DoCallFunction(ToolCall: TAiToolsFunction); Override;

    // Métodos heredados que se mantienen igual o se adaptan ligeramente
    Function InternalRunCompletions(ResMsg, AskMsg: TAiChatMessage): String; Override;
    function InternalRunNativeSpeechGeneration(ResMsg, AskMsg: TAiChatMessage): String; Override;
    function InternalRunNativeImageGeneration(ResMsg, AskMsg: TAiChatMessage): String; Override;
    function InternalRunNativeTranscription(aMediaFile: TAiMediaFile; ResMsg, AskMsg: TAiChatMessage): String; Override;

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    // Factory
    class function GetDriverName: string; Override;
    /// <summary>
    /// The model for a media endpoint (speech, images, transcription): the session model if
    /// its base name contains one of AMarkers, otherwise ADefault.
    /// </summary>
    function MediaModel(const AMarkers: array of string; const ADefault: string): string;
    class procedure RegisterDefaultParams(Params: TStrings); Override;
    class function CreateInstance(Sender: TComponent): TAiChat; Override;

    Function UploadFileToCache(aMediaFile: TAiMediaFile; aTTL_Seconds: Integer = 3600): String; Override;
    Function DeleteFile(aMediaFile: TAiMediaFile): String; Override;
    function DownLoadFile(aMediaFile: TAiMediaFile): String; Override;
    function DeleteAllUploadedFiles: Integer; // Borra todos los archivos subidos durante la conversaci?n de lo contrario seguir?n en el repositorio de OpenAi
    Procedure NewChat; Override;
    function InternalRunImageVideoGeneration(ResMsg, AskMsg: TAiChatMessage): String; Override;

  published
    // Propiedades específicas mapeadas
    property Store: Boolean read FStore write SetStore default True;
    property Truncation: String read FTruncation write SetTruncation;
    property Parallel_ToolCalls: Boolean read FParallel_ToolCalls write SetParallel_ToolCalls default True;

    // Nuevas propiedades de GPT-5 / Responses API
    property Verbosity: String read FVerbosity write SetVerbosity; // low, medium, high
    property OnApplyPatch: TAiApplyPatchEvent read FOnApplyPatch write FOnApplyPatch;
    property OnShellCommand: TAiShellCommandEvent read FOnShellCommand write FOnShellCommand;
    property AllowAutoShell: Boolean read FAllowAutoShell write FAllowAutoShell default False;
    property ReasoningSummary: TAiReasoningSummary read FReasoningSummary write FReasoningSummary default rsmDefault;
    // Cache de prompt de GPT-5.6+. En modo 'implicit' (el del proveedor si no
    // se manda nada) cada peticion ESCRIBE en cache todo el prompt hasta el
    // ultimo mensaje de usuario y esa escritura cuesta 1.25x la entrada. Para
    // llamadas de una sola vuelta con contenido distinto cada vez (RAG, NER
    // por trozos) nunca se reutiliza: 'explicit' sin breakpoints desactiva la
    // cache y la entrada se paga a 1x. Solo se emite para gpt-5.6+/gpt-6.
    property PromptCacheMode: String read FPromptCacheMode write FPromptCacheMode;
  end;

procedure Register;

implementation

uses
  uMakerAi.Localization,
  System.Generics.Defaults, uMakerAi.Utils.DiffUpdater;

Const
  GlOpenAIUrl = 'https://api.openai.com/v1/';

// reasoning.effort que se envia. La familia GPT-6 NO acepta minimal (la 5.x
// si): ahi tlMinimal se pide como low para no provocar un 400. Tampoco
// aceptan 'none' gpt-6-astra ni gpt-6.1-sol (verificado contra el API oct
// 27/2026: 400 unsupported_value); gpt-6-sol, gpt-6-luna y gpt-6.1-terra si.
function OpenAiEffort(const AModel: string; ALevel: TAiThinkingLevel): string;
var
  LModel: string;
begin
  Result := ThinkingLevelToStr(ALevel);
  LModel := AModel.ToLower;
  if (ALevel = tlMinimal) and LModel.StartsWith('gpt-6') then
    Result := 'low'
  // Sin 'none' (400 "Supported values are: low, medium, high, xhigh, and max",
  // verificado contra el API): gpt-6-astra, gpt-6.1-sol y toda la 6.2/6.3
  // (sol y astra, dic 12/2026). Se pide como low.
  else if (ALevel = tlNone) and
          (LModel.StartsWith('gpt-6-astra') or LModel.StartsWith('gpt-6.1-sol') or
           LModel.StartsWith('gpt-6.2') or LModel.StartsWith('gpt-6.3')) then
    Result := 'low';
  // gpt-5.x-pro (5.2/5.4/5.5) solo acepta medium/high/xhigh: lo de abajo se
  // sube a medium y max se baja a xhigh (verificado oct 27/2026).
  if LModel.StartsWith('gpt-5') and LModel.Contains('-pro') then
  begin
    if ALevel in [tlNone, tlMinimal, tlLow] then
      Result := 'medium'
    else if ALevel = tlMax then
      Result := 'xhigh';
  end;
end;

procedure Register;
begin
  RegisterComponents('MakerAI', [TAiOpenChat]);
end;

{ TAiOpenChat }

constructor TAiOpenChat.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  // Configuraci?n por defecto
  FStore := True;
  FTruncation := 'disabled';
  FParallel_ToolCalls := True;
  FVerbosity := '';
  FResponseId := '';
  FResponseStatus := '';
  FLastEffortSent := tlDefault;
  // URL y ApiKey por defecto
  if ApiKey = '' then
    ApiKey := '@OPENAI_API_KEY';
  if Url = '' then
    Url := GlOpenAIUrl;
  // gpt-6.2-sol desde v4.1.1 (antes gpt-6-sol, desde v3.8): mismo precio
  // ($2/$10), pero no acepta effort none/minimal (OpenAiEffort pide low).
  // Se asigna SIEMPRE: el constructor de TAiChat deja 'gpt-5', asi que el
  // antiguo "if Model = ''" nunca se cumplia y un TAiOpenChat creado
  // directamente usaba gpt-5 (apagado el 11 dic 2026).
  Model := 'gpt-6.2-sol';

  FReasoningSummary := rsmDefault;
  // Capacidades configuradas via Initializations.pas (ModelConfig.ModelCaps/SessionCaps)
end;

function TAiOpenChat.DeleteAllUploadedFiles: Integer;
var
  I, K: Integer;
  Msg: TAiChatMessage;
  Media: TAiMediaFile;
begin
  Result := 0;

  // Recorremos todos los mensajes del historial
  for I := 0 to FMessages.Count - 1 do
  begin
    Msg := FMessages[I];

    // Recorremos los archivos adjuntos de cada mensaje
    for K := 0 to Msg.MediaFiles.Count - 1 do
    begin
      Media := Msg.MediaFiles[K];

      // Solo intentamos borrar si tiene un ID de nube asignado
      if Media.IdFile <> '' then
      begin
        try
          // Llamamos a nuestra funci?n DeleteFile
          // Nota: DeleteFile ya se encarga de limpiar la propiedad IdFile del objeto si tiene ?xito
          if DeleteFile(Media) = 'deleted' then
            Inc(Result);
        except
          // Capturamos excepciones silenciosamente para no detener el proceso
          // Si un archivo falla, intentamos con el siguiente.
        end;
      end;
    end;
  end;
end;

function TAiOpenChat.DeleteFile(aMediaFile: TAiMediaFile): String;
var
  LUrl: string;
  LResponse: IHTTPResponse;
  LHeaders: TNetHeaders;
  LJson: TJSonObject;
begin
  Result := '';
  if (aMediaFile = nil) or (aMediaFile.IdFile = '') then
    Exit;

  // Endpoint: DELETE https://api.openai.com/v1/files/{file_id}
  LUrl := Url;
  if not LUrl.EndsWith('/') then
    LUrl := LUrl + '/';
  LUrl := LUrl + 'files/' + aMediaFile.IdFile;

  LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];

  LResponse := FClient.Delete(LUrl, nil, LHeaders);

  if LResponse.StatusCode = 200 then
  begin
    LJson := TJSonObject.ParseJSONValue(LResponse.ContentAsString) as TJSonObject;
    try
      if Assigned(LJson) and LJson.GetValue<Boolean>('deleted') then
      begin
        Result := 'deleted';
        // Limpiamos los datos de nube del objeto
        aMediaFile.IdFile := '';
        aMediaFile.CloudState := '';
        aMediaFile.CacheName := '';
      end
      else
        Result := 'failed';
    finally
      LJson.Free;
    end;
  end
  else
    raise Exception.CreateFmt(AiStr('chat.openai.delete_file_error'), [LResponse.StatusCode, LResponse.ContentAsString]);
end;

destructor TAiOpenChat.Destroy;
begin
  inherited;
end;

class function TAiOpenChat.GetDriverName: string;
begin
  Result := 'OpenAi';
end;

class procedure TAiOpenChat.RegisterDefaultParams(Params: TStrings);
begin
  Params.Clear;
  Params.Add('ApiKey=@OPENAI_API_KEY');
  Params.Add('Model=gpt-6.2-sol');
  Params.Add('Url=https://api.openai.com/v1/');
end;

class function TAiOpenChat.CreateInstance(Sender: TComponent): TAiChat;
begin
  Result := TAiOpenChat.Create(Sender);
end;

{ #region Setters }
procedure TAiOpenChat.SetStore(const Value: Boolean);
begin
  FStore := Value;
end;

procedure TAiOpenChat.SetTruncation(const Value: String);
begin
  FTruncation := Value;
end;

procedure TAiOpenChat.SetParallel_ToolCalls(const Value: Boolean);
begin
  FParallel_ToolCalls := Value;
end;

procedure TAiOpenChat.SetVerbosity(const Value: String);
begin
  FVerbosity := Value;
end;
{ #endregion }

procedure TAiOpenChat.UpdateResponseStatus(aStatus: String);
begin
  FResponseStatus := aStatus;
end;

function TAiOpenChat.UploadFileToCache(aMediaFile: TAiMediaFile; aTTL_Seconds: Integer): String;
var
  LBody: TMultipartFormData;
  LResponse: IHTTPResponse;
  LHeaders: TNetHeaders;
  LUrl: string;
  LJson: TJSonObject;
  LFileName: string;
  OldAsync: Boolean;

const
  APurpose = 'user_data';

begin
  Result := '';

  // 1. Validaciones previas
  if not Assigned(aMediaFile) then
    raise Exception.Create(AiStr('chat.media_not_assigned'));

  // Si ya tiene ID, asumimos que ya est? en la nube y no lo subimos de nuevo
  if aMediaFile.IdFile <> '' then
    Exit(aMediaFile.IdFile);

  if (aMediaFile.Content.Size = 0) and (aMediaFile.Base64 = '') then
    raise Exception.Create(AiStr('chat.media_empty'));

  // 2. Preparar URL (asegurar endpoint /files)
  // Nota: Url suele ser 'https://api.openai.com/v1/'
  if Url.EndsWith('/') then
    LUrl := Url + 'files'
  else
    LUrl := Url + '/files';

  // 3. Preparar el contenido si viene solo en Base64
  if (aMediaFile.Content.Size = 0) and (aMediaFile.Base64 <> '') then
  begin
    // Asumimos que LoadFromBase64 llena el stream Content o decodificamos aqu?.
    // Si tu clase TAiMediaFile no lo hace autom?tico, aqu? deber?as decodificar.
    // Por seguridad, usaremos el m?todo nativo si existe, o asumiremos que Content est? listo.
  end;

  aMediaFile.Content.Position := 0;
  LFileName := aMediaFile.FileName;
  if LFileName = '' then
    LFileName := 'upload.pdf'; // Nombre fallback obligatorio

  LBody := TMultipartFormData.Create;
  try
    // 4. Par?metros para GPT-5 / Responses
    LBody.AddField('purpose', APurpose); // Por defecto 'user_data'

    // stream, nombre, content-type (opcional, autom?tico por extensi?n usualmente)
{$IF CompilerVersion < 36}
    LBody.AddStream('file', aMediaFile.Content, LFileName);
{$ELSE}
    LBody.AddStream('file', aMediaFile.Content, False, LFileName);
{$ENDIF}

    // 5. Ejecutar Request usando FClient (Hereda Proxies/Timeouts)
    LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];

    // Importante: No establecer ContentType, el cliente lo pone en multipart/form-data autom?ticamente

    // Los llamados a esta funci?n es sincr?nico por ahora
    OldAsync := FClient.Asynchronous;
    FClient.Asynchronous := False;
    Try
      LResponse := FClient.Post(LUrl, LBody, nil, LHeaders);
    Finally
      FClient.Asynchronous := OldAsync;
    End;

    // 6. Procesar Respuesta
    if LResponse.StatusCode = 200 then
    begin
      LJson := TJSonObject.ParseJSONValue(LResponse.ContentAsString) as TJSonObject;
      try
        if Assigned(LJson) then
        begin
          // Obtener ID
          if LJson.TryGetValue<string>('id', Result) then
          begin
            // 7. Actualizar el objeto MediaFile (como en la funci?n que encontraste)
            aMediaFile.IdFile := Result;

            // Guardamos metadatos ?tiles si existen
            if LJson.TryGetValue<string>('filename', LFileName) then
              aMediaFile.CloudName := LFileName;

            // Guardamos el estado (ej: "processed", "uploaded")
            var
              LStatus: string;
            if LJson.TryGetValue<string>('status', LStatus) then
              aMediaFile.CloudState := LStatus;
          end;
        end;
      finally
        LJson.Free;
      end;
    end
    else
    begin
      // Manejo de errores detallado
      raise Exception.CreateFmt(AiStr('chat.openai.upload_file_error'), [LResponse.StatusCode, LResponse.ContentAsString]);
    end;

  finally
    LBody.Free;
    // No liberamos AMediaFile.Content aqu?, el due?o es el objeto AMediaFile
  end;
end;

// -----------------------------------------------------------------------------
// TOOLS HELPERS
// -----------------------------------------------------------------------------

function TAiOpenChat.GetTools(Funcion: TAiFunctions): TJSonArray;
var
  ToolsString: string;
  JParsed: TJSONValue;
begin
  if Assigned(Funcion) then
  begin
    // CAMBIO IMPORTANTE:
    // Ahora solicitamos directamente el formato tfOpenAI.
    // La unidad ToolFunctions se encarga de generar la estructura plana y el strict: true.
    ToolsString := Funcion.GetTools(TToolFormat.tfOpenAIResponses);

    if ToolsString = '' then
      Exit(TJSonArray.Create);

    JParsed := TJSonObject.ParseJSONValue(ToolsString);

    // Verificamos que sea un array v?lido
    if JParsed is TJSonArray then
      Result := TJSonArray(JParsed)
    else
    begin
      if Assigned(JParsed) then
        JParsed.Free;
      Result := TJSonArray.Create;
    end;
  end
  else
    Result := TJSonArray.Create;
end;

// -----------------------------------------------------------------------------
// CONSTRUCCI?N DEL REQUEST (Mapping TAiChat -> Responses API JSON)
// -----------------------------------------------------------------------------
function TAiOpenChat.InitChatCompletions: String;
var
  JResult, JReasoning, JTextConfig, JFormatConfig: TJSonObject;
  JInputArray, JToolsArray: TJSonArray;
  JSystemMsg: String;
  ItemMsg: TAiChatMessage;
  I: Integer;
  LModel: String;
  DataFilesList: TStringList;
  StartIndex: Integer; // Variable nueva para control de historial
  LastMsg: TAiChatMessage;
  IsToolLoop: Boolean;
  LEffortAsConfigUpdate: Boolean; // el effort viaja como item, no a nivel de peticion
  JConfigUpd: TJSonObject;

  // Helper local (SIN CAMBIOS con respecto a la ?ltima correcci?n)
  procedure AddMessageToInput(Msg: TAiChatMessage; TargetArray: TJSonArray);
  var
    JUserObj, JTextObj, JImageObj, JDocObj, JToolOutObj: TJSonObject;
    JContentArr: TJSonArray;
    MediaFile: TAiMediaFile;
    MediaArr: TAiMediaFilesArray;
    K: Integer;
    JPreBuilt: TJSonObject;
    PromptText: String;
    ExtraFileRefs: String;
    IsSpecialAssistant: Boolean;
  begin
    IsSpecialAssistant := (Msg.Role = 'assistant') and Msg.Prompt.Trim.StartsWith('{') and (ContainsText(Msg.Prompt, '"type":"shell_call"') or ContainsText(Msg.Prompt, '"type":"apply_patch_call"') or ContainsText(Msg.Prompt, '"type":"computer_call"'));

    if (Msg.Role = 'tool') or IsSpecialAssistant then
    begin
      if Msg.Prompt.Trim.StartsWith('{') and (ContainsText(Msg.Prompt, '"type":"apply_patch_call_output"') or ContainsText(Msg.Prompt, '"type":"computer_call_output"') or ContainsText(Msg.Prompt, '"type":"computer_call"') or ContainsText(Msg.Prompt, '"type":"shell_call_output"') or ContainsText(Msg.Prompt, '"type":"shell_call"') or
        ContainsText(Msg.Prompt, '"type":"apply_patch_call"')) then
      begin
        JPreBuilt := TJSonObject.ParseJSONValue(Msg.Prompt) as TJSonObject;
        if Assigned(JPreBuilt) then
        begin
          TargetArray.Add(JPreBuilt);
          Exit;
        end;
      end;

      if (Msg.Role = 'tool') then
      begin
        JToolOutObj := TJSonObject.Create;
        JToolOutObj.AddPair('type', 'function_call_output');
        if Msg.ToolCallId <> '' then
          JToolOutObj.AddPair('call_id', Msg.ToolCallId)
        else
          JToolOutObj.AddPair('call_id', 'call_unknown_' + IntToStr(Msg.Id));
        JToolOutObj.AddPair('output', Msg.Prompt);
        TargetArray.Add(JToolOutObj);

        // Archivos adjuntos (imágenes/PDFs devueltos por el tool MCP)
        // La Responses API no admite binarios en function_call_output → van en un
        // mensaje user separado, inmediatamente después del tool result.
        var LMediaArr2 := Msg.MediaFiles.GetMediaList([Tfc_Image, Tfc_pdf], False);
        if Length(LMediaArr2) > 0 then
        begin
          var JExtraUser := TJSonObject.Create;
          JExtraUser.AddPair('role', 'user');
          var JExtraContent := TJSonArray.Create;
          for var LMF2 in LMediaArr2 do
          begin
            if LMF2.FileCategory = Tfc_Image then
            begin
              var JImg := TJSonObject.Create;
              JImg.AddPair('type', 'input_image');
              JImg.AddPair('image_url', 'data:' + LMF2.MimeType + ';base64,' + LMF2.Base64);
              JExtraContent.Add(JImg);
            end
            else
            begin
              var JDoc := TJSonObject.Create;
              JDoc.AddPair('type', 'input_file');
              if LMF2.FileName <> '' then
                JDoc.AddPair('filename', LMF2.FileName)
              else
                JDoc.AddPair('filename', 'document.pdf');
              JDoc.AddPair('file_data', 'data:' + LMF2.MimeType + ';base64,' + LMF2.Base64);
              JExtraContent.Add(JDoc);
            end;
          end;
          JExtraUser.AddPair('content', JExtraContent);
          TargetArray.Add(JExtraUser);
        end;

        Exit;
      end;
    end;

    JUserObj := TJSonObject.Create;

    if Msg.Role = 'system' then
      JUserObj.AddPair('role', 'developer')
    else
      JUserObj.AddPair('role', Msg.Role);

    if Msg.Role = 'assistant' then
    begin
      // Solo agregar el mensaje de texto si trae contenido (un assistant que
      // únicamente hizo tool_calls llega con Prompt vacío).
      if Msg.Prompt.Trim <> '' then
      begin
        JUserObj.AddPair('content', Msg.Prompt);
        TargetArray.Add(JUserObj);
      end
      else
        JUserObj.Free;

      // Historial pass-through de function calling (formato chat-completions:
      // assistant.tool_calls + mensajes role='tool'). La Responses API exige un
      // item function_call por cada llamada, con el mismo call_id que después
      // referencia el function_call_output — sin esto Azure/OpenAI rechazan el
      // request con "No tool call found for function call output".
      if Msg.Tool_calls <> '' then
      begin
        var JTCParsed := TJSonObject.ParseJSONValue(Msg.Tool_calls);
        try
          if JTCParsed is TJSonArray then
            for var JTCItem in TJSonArray(JTCParsed) do
              if JTCItem is TJSonObject then
              begin
                var JTC := TJSonObject(JTCItem);
                var JFunc: TJSonObject := nil;
                JTC.TryGetValue<TJSonObject>('function', JFunc);
                var JCall := TJSonObject.Create;
                JCall.AddPair('type', 'function_call');
                JCall.AddPair('call_id', JTC.GetValue<string>('id', ''));
                if Assigned(JFunc) then
                begin
                  JCall.AddPair('name', JFunc.GetValue<string>('name', ''));
                  JCall.AddPair('arguments', JFunc.GetValue<string>('arguments', '{}'));
                end
                else
                begin
                  JCall.AddPair('name', JTC.GetValue<string>('name', ''));
                  JCall.AddPair('arguments', JTC.GetValue<string>('arguments', '{}'));
                end;
                TargetArray.Add(JCall);
              end;
        finally
          JTCParsed.Free;
        end;
      end;
      Exit;
    end;

    MediaArr := Msg.MediaFiles.ToMediaFileArray;
    PromptText := Msg.Prompt;
    ExtraFileRefs := '';

    if (Length(MediaArr) = 0) then
    begin
      JUserObj.AddPair('content', Msg.Prompt);
    end
    else
    begin
      JContentArr := TJSonArray.Create;

      for K := 0 to Length(MediaArr) - 1 do
      begin
        MediaFile := MediaArr[K];
        if (MediaFile.IdFile = '') and (MediaFile.Content.Size > 0) then
        begin
          try
            UploadFileToCache(MediaFile);
          except
            on E: Exception do
              LogDebug('Error uploading file to cache: ' + E.Message);
          end;
        end;

        case MediaFile.FileCategory of
          Tfc_Image:
            begin
              if Msg.Role = 'user' then
              begin
                JImageObj := TJSonObject.Create;
                JImageObj.AddPair('type', 'input_image');
                if (MediaFile.UrlMedia <> '') and (not MediaFile.UrlMedia.StartsWith('data:', True)) then
                  JImageObj.AddPair('image_url', MediaFile.UrlMedia)
                else
                  JImageObj.AddPair('image_url', 'data:' + MediaFile.MimeType + ';base64,' + MediaFile.Base64);
                if MediaFile.Detail <> '' then
                  JImageObj.AddPair('detail', MediaFile.Detail);
                JContentArr.Add(JImageObj);
              end;
            end;
          Tfc_pdf:
            begin
              JDocObj := TJSonObject.Create;
              JDocObj.AddPair('type', 'input_file');
              if MediaFile.IdFile <> '' then
                JDocObj.AddPair('file_id', MediaFile.IdFile)
              else if (MediaFile.UrlMedia <> '') and (not MediaFile.UrlMedia.StartsWith('data:', True)) then
                JDocObj.AddPair('file_url', MediaFile.UrlMedia)
              else
              begin
                if MediaFile.FileName <> '' then
                  JDocObj.AddPair('filename', MediaFile.FileName)
                else
                  JDocObj.AddPair('filename', 'document.pdf');
                JDocObj.AddPair('file_data', 'data:' + MediaFile.MimeType + ';base64,' + MediaFile.Base64);
              end;
              JContentArr.Add(JDocObj);
            end;
        else
          begin
            if MediaFile.IdFile <> '' then
            begin
              DataFilesList.Add(MediaFile.IdFile);
              ExtraFileRefs := ExtraFileRefs + Format(#13#10'[Attached File available in Python Tool: Name="%s"]', [MediaFile.FileName]);
            end;
          end;
        end;
      end;

      if (PromptText <> '') or (ExtraFileRefs <> '') then
      begin
        JTextObj := TJSonObject.Create;
        JTextObj.AddPair('type', 'input_text'); // Usuario siempre es input_text
        JTextObj.AddPair('text', PromptText + ExtraFileRefs);
        JContentArr.Add(JTextObj);
      end;

      JUserObj.AddPair('content', JContentArr);
    end;

    TargetArray.Add(JUserObj);
  end;

begin
  JResult := TJSonObject.Create;
  JToolsArray := nil;
  DataFilesList := TStringList.Create;
  LModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);

  try
    JResult.AddPair('model', LModel);

    if FClient.Asynchronous then
      JResult.AddPair('stream', True);

    // 1. Instructions
    JSystemMsg := '';
    if (FMessages.Count > 0) and (FMessages[0].Role = 'system') then
      JSystemMsg := FMessages[0].Prompt
    else if SystemPrompt.Text <> '' then
      JSystemMsg := SystemPrompt.Text;

    if Memory.Count > 0 then
      JSystemMsg := JSystemMsg + sLineBreak + 'Memory context: ' + Memory.Text;

    if JSystemMsg <> '' then
      JResult.AddPair('instructions', JSystemMsg);

    // -------------------------------------------------------------------------
    // 2. INPUT (GESTI?N DE ESTADO OPTIMIZADA)
    // -------------------------------------------------------------------------
    JInputArray := TJSonArray.Create;
    StartIndex := 0;
    LEffortAsConfigUpdate := False;

    // Verificamos si tenemos un ID de respuesta del turno anterior v?lido.
    // Esto permite usar el cache/contexto del servidor y evitar reenviar historial.
    if (FResponseId <> '') and (FMessages.Count > 0) then
    begin
      JResult.AddPair('previous_response_id', FResponseId);

      LastMsg := FMessages[FMessages.Count - 1];

      // Detectamos si estamos en un bucle de herramientas (el ?ltimo mensaje es un output de tool)
      // Nota: Checkeamos 'tool' o mensajes especiales de assistant que contienen outputs (legacy)
      IsToolLoop := (LastMsg.Role = 'tool') or ((LastMsg.Role = 'assistant') and ContainsText(LastMsg.Prompt, '_output"'));

      if IsToolLoop then
      begin
        // ESTRATEGIA TOOL LOOP:
        // Si estamos enviando un resultado de herramienta, NO debemos enviar de nuevo el mensaje
        // del Usuario que provoc? la llamada, porque ese contexto ya vive en 'previous_response_id'.
        // Buscamos hacia atr?s hasta encontrar el mensaje de User o Assistant previo y cortamos ah?.
        for I := FMessages.Count - 1 downto 0 do
        begin
          if (FMessages[I].Role = 'user') or ((FMessages[I].Role = 'assistant') and (not ContainsText(FMessages[I].Prompt, '_output"'))) then
          begin
            StartIndex := I + 1; // Empezamos estrictamente DESPU?S del usuario
            Break;
          end;
        end;
      end
      else
      begin
        // ESTRATEGIA NORMAL (Turno de Usuario):
        // El ?ltimo mensaje es del usuario. Buscamos la ?ltima respuesta del asistente para enviar solo lo nuevo.
        for I := FMessages.Count - 1 downto 0 do
        begin
          if (FMessages[I].Role = 'assistant') and (not ContainsText(FMessages[I].Prompt, '_output"')) then
          begin
            StartIndex := I + 1;
            Break;
          end;
        end;
      end;
    end;

    // -------------------------------------------------------------------------
    // 2b. CAMBIO DE REASONING EFFORT A MITAD DE CONVERSACION
    // -------------------------------------------------------------------------
    // Cambiar 'reasoning.effort' a nivel de peticion altera el prefijo de la
    // conversacion y tira el prompt caching entero. El item
    // 'configuration_update' existe justamente para eso: aplica desde aqui en
    // adelante (hasta que otro lo sustituya) sin tocar el prefijo.
    //
    // Solo se emite cuando: (a) continuamos una conversacion viva, (b) el
    // effort es distinto del ultimo que mandamos y (c) el modelo lo entiende.
    // El gate (c) es por familia y a proposito: un 'configuration_update'
    // contra gpt-5.x devuelve 400. Si se da de alta una familia posterior,
    // hay que anadirla aqui.
    if (FResponseId <> '') and
       (ModelConfig.ThinkingLevel <> FLastEffortSent) and
       (ThinkingLevelToStr(ModelConfig.ThinkingLevel) <> '') and
       LModel.ToLower.StartsWith('gpt-6') then
    begin
      JConfigUpd := TJSonObject.Create;
      JConfigUpd.AddPair('type', 'configuration_update');
      JConfigUpd.AddPair('reasoning',
        TJSonObject.Create(TJSONPair.Create('effort', OpenAiEffort(LModel, ModelConfig.ThinkingLevel))));
      JInputArray.Add(JConfigUpd);
      LEffortAsConfigUpdate := True;
    end;
    FLastEffortSent := ModelConfig.ThinkingLevel;

    // Recorremos desde el punto calculado (0 si es nuevo, >0 si es continuaci?n)
    for I := StartIndex to FMessages.Count - 1 do
    begin
      ItemMsg := FMessages[I];
      if (ItemMsg.Role <> 'system') then
        AddMessageToInput(ItemMsg, JInputArray);
    end;
    // -------------------------------------------------------------------------

    if JInputArray.Count > 0 then
      JResult.AddPair('input', JInputArray)
    else
      JInputArray.Free; // Evitamos enviar input vac?o si no hay mensajes nuevos

    // 3. Par?metros de Configuraci?n
    JResult.AddPair('store', FStore);

    // prompt_cache_options solo existe desde GPT-5.6: a un modelo anterior no
    // se le manda (un fallback a gpt-5-nano/mini no debe romperse por esto).
    if (FPromptCacheMode <> '') and
       (LModel.ToLower.StartsWith('gpt-5.6') or LModel.ToLower.StartsWith('gpt-6')) then
      JResult.AddPair('prompt_cache_options',
        TJSonObject.Create(TJSONPair.Create('mode', FPromptCacheMode)));

    // Tope de salida. El Responses API lo llama max_output_tokens (e INCLUYE
    // los tokens de razonamiento). Hasta 2026-09-30 este driver no lo emitia
    // nunca y el Max_tokens del componente se ignoraba en silencio: un cliente
    // pidiendo max_tokens=200 recibia miles de tokens. Solo se emite con valor
    // explicito (>0): el comportamiento historico era "sin tope", y emitir el
    // default 3000 del componente cortaria a los razonadores a mitad de cadena
    // -- quien no quiera tope debe poner Max_tokens en 0.
    if Max_tokens > 0 then
      JResult.AddPair('max_output_tokens',
        TJSONNumber.Create(System.Math.Max(Max_tokens, 16)));
    if FTruncation <> 'disabled' then
      JResult.AddPair('truncation', FTruncation);

    // El effort va a nivel de peticion SALVO que estemos continuando una
    // conversacion y haya CAMBIADO: en ese caso viaja como item
    // 'configuration_update' dentro del input (ver mas arriba), que es lo que
    // permite subirlo o bajarlo sin invalidar el prefijo cacheado.
    if (not LEffortAsConfigUpdate) and
       ((ModelConfig.ThinkingLevel <> tlDefault) or (FReasoningSummary <> rsmDefault)) then
    begin
      JReasoning := TJSonObject.Create;
      // Escalera completa: none / minimal / low / medium / high / xhigh / max.
      // ThinkingLevelToStr devuelve '' para tlDefault, que es "no mandes nada".
      if ThinkingLevelToStr(ModelConfig.ThinkingLevel) <> '' then
        JReasoning.AddPair('effort', OpenAiEffort(LModel, ModelConfig.ThinkingLevel));
      case FReasoningSummary of
        rsmAuto:
          JReasoning.AddPair('summary', 'auto');
        rsmConcise:
          JReasoning.AddPair('summary', 'concise');
        rsmDetailed:
          JReasoning.AddPair('summary', 'detailed');
      end;
      JResult.AddPair('reasoning', JReasoning);
    end;


    JTextConfig := TJSonObject.Create;
    if FVerbosity <> '' then
      JTextConfig.AddPair('verbosity', FVerbosity);


    // 3 - Formato json -----------------------------------------


// 1. Configurar Salida Estructurada (JSON Schema)

JFormatConfig := Nil;
    if FResponse_format = tiaChatRfJsonSchema then
    begin
      // El Responses API exige name+schema al mismo nivel que type en text.format
      // (estructura aplanada, NO sub-objeto json_schema) — sin ellos el request
      // falla con 400. JsonSchema acepta el schema puro o el wrapper completo
      // {name, strict, schema}.
      var sSchemaName := 'structured_response';
      var bStrict := True;
      var JInnerSchema := ParseJsonSchemaProperty(sSchemaName, bStrict);

      // A. VALIDACI?N TIPO OBJECT (solo en modo strict, que exige
      // additionalProperties=false y todas las propiedades en 'required')
      var sSchemaType := '';
      if bStrict and JInnerSchema.TryGetValue<string>('type', sSchemaType) and (sSchemaType = 'object') then
      begin
         // 1. CORRECCI?N: additionalProperties: false es obligatorio
         if JInnerSchema.GetValue('additionalProperties') = nil then
           JInnerSchema.AddPair('additionalProperties', TJSONBool.Create(False));

         // 2. CORRECCI?N: OpenAI Strict exige que TODAS las propiedades est?n en 'required'
         var JProps: TJSONObject;
         if JInnerSchema.TryGetValue<TJSONObject>('properties', JProps) then
         begin
           var JReq: TJSonArray;
           // Obtener o crear array 'required'
           if not JInnerSchema.TryGetValue<TJSonArray>('required', JReq) then
           begin
             JReq := TJSonArray.Create;
             JInnerSchema.AddPair('required', JReq);
           end;

           // Recorrer todas las propiedades y asegurarse que est?n en 'required'
           for var I1 := 0 to JProps.Count - 1 do
           begin
             var PropName := JProps.Pairs[I1].JsonString.Value;
             var Found := False;

             for var K := 0 to JReq.Count - 1 do
             begin
               if JReq.Items[K].Value = PropName then
               begin
                 Found := True;
                 Break;
               end;
             end;

             // Si falta, lo agregamos para satisfacer a la API
             if not Found then
               JReq.Add(PropName);
           end;
         end;
      end;

      // B. CONFIGURACI?N FINAL (Flattened structure para Responses API)
      // Estos par?metros van al mismo nivel que "type", NO dentro de un sub-objeto json_schema
      JFormatConfig := TJSonObject.Create;
      JFormatConfig.AddPair('type', 'json_schema');
      JFormatConfig.AddPair('name', sSchemaName);
      JFormatConfig.AddPair('strict', TJSONBool.Create(bStrict));
      JFormatConfig.AddPair('schema', JInnerSchema);
    end
    // 2. Configurar JSON Simple (Para cuando no es Schema estricto)
    else if FResponse_format = tiaChatRfJson then
    begin
      JFormatConfig := TJSonObject.Create;
      JFormatConfig.AddPair('type', 'json_object');
    end;

    // 3. Conectar la configuraci?n de formato al objeto de Texto
    if Assigned(JFormatConfig) then
    begin
      // Asegurarnos de que JTextConfig exista (por si no se cre? con verbosity antes)
      if not Assigned(JTextConfig) then
        JTextConfig := TJSonObject.Create;

      JTextConfig.AddPair('format', JFormatConfig);
    end;

    // 4. Conectar el objeto de Texto a la Ra?z del Request (JResult)
    // Esto es lo que hace que aparezca en el JSON final enviado a la API
    if Assigned(JTextConfig) and (JTextConfig.Count > 0) then
    begin
      // Verificamos si ya existe 'text' (raro, pero por seguridad)
      if JResult.GetValue('text') = nil then
        JResult.AddPair('text', JTextConfig)
      else
        JTextConfig.Free;  // ya existe 'text', no se puede agregar
    end
    else
      FreeAndNil(JTextConfig);  // vacío, no se usa




    // ---- 4. TOOLS -----------------------------------------
    if Tool_Active and Assigned(AiFunctions) then
    begin
      JToolsArray := GetTools(AiFunctions);

      // 'async' solo lo entiende gpt-6-astra en adelante. El formateador de
      // Responses es el MISMO para toda la familia OpenAi, asi que sin esta
      // poda una tool declarada async contra un gpt-5.x se iria con un campo
      // que ese modelo rechaza. Se limpia aqui, que es el unico punto donde se
      // conoce el modelo de destino. Anadir aqui las familias posteriores.
      if Assigned(JToolsArray) and (not LModel.ToLower.StartsWith('gpt-6')) then
        for var LTIdx := 0 to JToolsArray.Count - 1 do
          if JToolsArray.Items[LTIdx] is TJSonObject then
            TJSonObject(JToolsArray.Items[LTIdx]).RemovePair('async').Free;
    end;

    if (cap_Shell in ModelConfig.ModelCaps) then
    begin
      if not Assigned(JToolsArray) then
        JToolsArray := TJSonArray.Create;
      var
      JShellTool := TJSonObject.Create;
      JShellTool.AddPair('type', 'shell');
      JToolsArray.Add(JShellTool);
    end;

    if (cap_ComputerUse in ModelConfig.ModelCaps) then
    begin
      if not Assigned(JToolsArray) then
        JToolsArray := TJSonArray.Create;
      // Tool 'computer' (gpt-6-astra, ago 2026). NO lleva parametros: ni
      // display_width/display_height ni environment (el API responde
      // "Unknown parameter"). El modelo deduce las dimensiones del propio
      // screenshot, asi que ScreenWidth/ScreenHeight del TAiComputerUseTool
      // solo se usan en local para normalizar las coordenadas de vuelta.
      // Sustituye a computer_use_preview, cuyo modelo dedicado se apago el
      // 23-jul-2026 y que astra ya rechaza.
      var
      JComputerTool := TJSonObject.Create;
      JComputerTool.AddPair('type', 'computer');
      JToolsArray.Add(JComputerTool);
    end;

    if (cap_GenImage in ModelConfig.ModelCaps) then
    begin
      if not Assigned(JToolsArray) then
        JToolsArray := TJSonArray.Create;
      var
      JImgTool := TJSonObject.Create;
      JImgTool.AddPair('type', 'image_generation');
      if ImageParams.Params.Count > 0 then
      begin
        if ImageParams.Params.Values['size'] <> '' then
          JImgTool.AddPair('size', ImageParams.Params.Values['size']);
        if ImageParams.Params.Values['quality'] <> '' then
          JImgTool.AddPair('quality', ImageParams.Params.Values['quality']);
      end;
      JToolsArray.Add(JImgTool);
    end;

    if (cap_CodeInterpreter in ModelConfig.ModelCaps) then
    begin
      if not Assigned(JToolsArray) then
        JToolsArray := TJSonArray.Create;
      var
      JCodeTool := TJSonObject.Create;
      JCodeTool.AddPair('type', 'code_interpreter');
      var
      JContainer := TJSonObject.Create;
      JContainer.AddPair('type', 'auto');
      if DataFilesList.Count > 0 then
      begin
        var
        JFileIdsArr := TJSonArray.Create;
        for var FID in DataFilesList do
          JFileIdsArr.Add(FID);
        JContainer.AddPair('file_ids', JFileIdsArr);
      end;
      JCodeTool.AddPair('container', JContainer);
      JToolsArray.Add(JCodeTool);
    end;

    if (cap_TextEditor in ModelConfig.ModelCaps) then
    begin
      if not Assigned(JToolsArray) then
        JToolsArray := TJSonArray.Create;

      var
      JPatchTool := TJSonObject.Create;
      JPatchTool.AddPair('type', 'apply_patch');
      JToolsArray.Add(JPatchTool);
    end;

    if (cap_WebSearch in ModelConfig.ModelCaps) then
    begin
      if not Assigned(JToolsArray) then
        JToolsArray := TJSonArray.Create;

      var
      JWebTool := TJSonObject.Create;
      JWebTool.AddPair('type', 'web_search');

      // Si el usuario configur? par?metros adicionales en WebSearchParams (ej: count=5)
      if (WebSearchParams.Params.Count > 0) then
      begin
        var
        JWebOptions := TJSonObject.Create;
        // Recorremos la lista clave=valor
        for var I1 := 0 to WebSearchParams.Params.Count - 1 do
        begin
          var
          Key := WebSearchParams.Params.Names[I1];
          var
          Val := WebSearchParams.Params.ValueFromIndex[I1];

          if Key <> '' then
          begin
            // Intentamos detectar si es un n?mero, booleano o string
            var
              IntVal: Integer;
            var
              BoolVal: Boolean;

            if TryStrToInt(Val, IntVal) then
              JWebOptions.AddPair(Key, TJSONNumber.Create(IntVal))
            else if TryStrToBool(Val, BoolVal) then
              JWebOptions.AddPair(Key, TJSONBool.Create(BoolVal))
            else
              JWebOptions.AddPair(Key, Val);
          end;
        end;

        // Solo a?adimos el objeto de opciones si realmente se agreg? algo
        if JWebOptions.Count > 0 then
          JWebTool.AddPair('web_search', JWebOptions)
        else
          JWebOptions.Free;
      end;

      JToolsArray.Add(JWebTool);
    end;

    if Assigned(JToolsArray) then
    begin
      if JToolsArray.Count > 0 then
      begin
        JResult.AddPair('tools', JToolsArray);
        if FParallel_ToolCalls then
          JResult.AddPair('parallel_tool_calls', True);
        if Tool_choice <> '' then
        begin
          if (Tool_choice = 'auto') or (Tool_choice = 'required') or (Tool_choice = 'none') then
            JResult.AddPair('tool_choice', Tool_choice)
          else
            JResult.AddPair('tool_choice', TJSonObject.ParseJSONValue(Tool_choice));
        end;
      end
      else
        JToolsArray.Free;
    end;

    ApplyExtraBodyParams(JResult);
    Result := JResult.ToString;
  finally
    JResult.Free;
    DataFilesList.Free;
  end;
end;



// -----------------------------------------------------------------------------
// PROCESAMIENTO DE RESPUESTA
// -----------------------------------------------------------------------------

procedure TAiOpenChat.ParseChat(jObj: TJSonObject; ResMsg: TAiChatMessage);
var
  JOutput, JContent, JAnnotations: TJSonArray;
  JItem, JContentItem, JAnno: TJSonObject;
  // Nuevas variables para captura de metadatos
  JUsage, JUsageDetails, JInputDetails, JIncomplete: TJSonObject;
  SType, SVal, SId, SCallId, SContainerId: String;
  I, K, A: Integer;
  ToolCalls: TObjectList<TAiToolsFunction>;
  ToolCall: TAiToolsFunction;
  TaskList: array of ITask;
  NewMsg: TAiChatMessage;
  GeneratedFile: TAiMediaFile;
  WebItem: TAiWebSearchItem;
  // Computer Use: astra suele emitir texto de comentario JUNTO con el
  // computer_call (phase='commentary'), asi que FLastContent no queda vacio y
  // la condicion normal de recursion no dispararia. Esta bandera fuerza el
  // siguiente ciclo para que la IA vea el screenshot resultante.
  LComputerCallDone: Boolean;
  // Variables auxiliares para valores num?ricos
  UnixDate: Int64;
  TokenCount: Int64;

  // Subrutina local: garantiza captura independiente por valor en Delphi 10.4+
  procedure _CreateTask(TC: TAiToolsFunction; AIdx: Integer);
  var
    LTraceParent: string;
  begin
    // Telemetria: la tarea corre en otro hilo; el span 'execute_tool' hereda el del turno
    LTraceParent := AiSpanTraceParent(FRunSpan);
    TaskList[AIdx] := TTask.Create(
      procedure
      var
        LCtx: TAiSpan;
      begin
        LCtx := AiTraceContextEnter(LTraceParent);
        try
          DoCallFunction(TC);
        except
          on E: Exception do
          begin
            TC.Response := '{"error": "' + StringReplace(E.Message, '"', '''', [rfReplaceAll]) + '"}';
            TThread.Queue(nil,
              procedure
              begin
                DoError(AiFmt('chat.err.function_exec', [TC.Name]), E);
              end);
          end;
        end;
        AiTraceContextLeave(LCtx);
      end);
    TaskList[AIdx].Start;
  end;

begin
  // 1. Actualizar estado global de la respuesta
  if jObj.TryGetValue<String>('id', SVal) then
    FResponseId := SVal;
  if jObj.TryGetValue<String>('status', SVal) then
    UpdateResponseStatus(SVal);

  // ---------------------------------------------------------------------------
  // BLOQUE NUEVO: Captura de Metadatos (Model, CreatedAt, Usage, FinishReason)
  // ---------------------------------------------------------------------------

  // A) FECHA DE CREACI?N
  if jObj.TryGetValue<Int64>('created_at', UnixDate) then
  begin
    // Requiere System.DateUtils en el uses
    // ResMsg.CreatedAt := TTimeZone.Local.ToLocalTime(UnixToDateTime(UnixDate));
  end;

  // B) MODELO EXACTO UTILIZADO
  if jObj.TryGetValue<String>('model', SVal) then
    ResMsg.Model := SVal;


  // C) INFORMACIÓN de finalización (Finish Reason / Incomplete Details)
  // incomplete_details puede venir como null en el JSON; usar TJSONValue evita
  // el fallo del typecast cuando el valor no es un objeto.
  var JVal: TJSONValue;
  JVal := jObj.GetValue('incomplete_details');
  if Assigned(JVal) and (JVal is TJSONObject) then
  begin
    JIncomplete := TJSONObject(JVal);
    if JIncomplete.TryGetValue<String>('reason', SVal) then
      ResMsg.FinishReason := SVal; // ej: "max_tokens", "safety"
  end
  else
  begin
    // incomplete_details ausente o null: si el estado es completed, finalización normal
    if FResponseStatus = 'completed' then
      ResMsg.FinishReason := 'stop';
  end;

  // D) USO DE TOKENS (Costos, Cach? y Razonamiento)
  if jObj.TryGetValue<TJSonObject>('usage', JUsage) then
  begin
    var LPrompt: Int64 := 0;
    var LCompletion: Int64 := 0;
    var LTotal: Int64 := 0;
    var LCached: Int64 := 0;
    var LCacheWrite: Int64 := 0;

    // Totales b?sicos
    if JUsage.TryGetValue<Int64>('input_tokens', TokenCount) then
    begin
      ResMsg.Prompt_tokens := TokenCount;
      LPrompt := TokenCount;
    end;

    if JUsage.TryGetValue<Int64>('output_tokens', TokenCount) then
    begin
      ResMsg.Completion_tokens := TokenCount;
      LCompletion := TokenCount;
    end;

    if JUsage.TryGetValue<Int64>('total_tokens', TokenCount) then
    begin
      ResMsg.Total_tokens := TokenCount;
      LTotal := TokenCount;
    end;

    // Detalles de Entrada: Tokens en Cach? (Ahorro)
    if JUsage.TryGetValue<TJSonObject>('input_tokens_details', JInputDetails) then
    begin
      if JInputDetails.TryGetValue<Int64>('cached_tokens', TokenCount) then
      begin
        ResMsg.cached_tokens := TokenCount;
        LCached := TokenCount;
      end;

      // Escritura de cache. Hasta GPT-5.5 era gratis y la Responses API no la
      // reportaba; desde GPT-5.6 cuesta 1.25x la entrada y llega en este mismo
      // objeto como 'cache_write_tokens'. Sin leerlo, quien factura ve cero
      // escrituras siempre y ese gasto no se cobra ni se registra.
      if JInputDetails.TryGetValue<Int64>('cache_write_tokens', TokenCount) then
      begin
        ResMsg.Cache_write_tokens := TokenCount;
        LCacheWrite := TokenCount;
      end;
    end;

    // Los tres contadores se dejan DISJUNTOS antes de salir de aqui.
    //
    // En la Responses API 'input_tokens' INCLUYE los cacheados y los de
    // escritura (medido contra la API: input_tokens 7613 = 3 nuevos + 7610 de
    // cache_write). Anthropic los reporta separados y TAiClaudeChat los expone
    // asi, de modo que quien factura SUMA los tres. Dejarlos solapados hace que
    // los tokens cacheados se cobren dos veces: una a tarifa de entrada
    // completa y otra a tarifa de cache.
    //
    // La resta solo se aplica si de verdad estan contenidos (prompt >= cache).
    // Si un proveedor ya los diera separados, la condicion no se cumple y no se
    // toca nada: la correccion no puede volverse en contra.
    if (LCached + LCacheWrite) > 0 then
    begin
      if LPrompt >= (LCached + LCacheWrite) then
      begin
        LPrompt := LPrompt - LCached - LCacheWrite;
        ResMsg.Prompt_tokens := LPrompt;
      end;
    end;

    // Detalles de Salida: Tokens de Razonamiento (Thinking)
    if JUsage.TryGetValue<TJSonObject>('output_tokens_details', JUsageDetails) then
    begin
      if JUsageDetails.TryGetValue<Int64>('reasoning_tokens', TokenCount) then
        ResMsg.Thinking_tokens := TokenCount;
    end;

    // Contadores del COMPONENTE. Este override solo alimentaba ResMsg, y quien
    // lee los tokens del componente (Prompt_tokens) recibia 0 con cualquier
    // modelo servido por este driver. La clase base (uMakerAi.Chat.pas, ParseChat)
    // y TAiClaudeChat.ParseChat si los acumulan; aqui faltaba.
    // Se ACUMULAN por ronda, como en esos dos, para que un bucle de tool calling
    // no pierda las rondas intermedias.
    Self.Prompt_tokens := Self.Prompt_tokens + Integer(LPrompt);
    Self.Completion_tokens := Self.Completion_tokens + Integer(LCompletion);
    Self.Total_tokens := Self.Total_tokens + Integer(LTotal);
    Self.Cached_tokens := Self.Cached_tokens + Integer(LCached);
    Self.Cache_write_tokens := Self.Cache_write_tokens + Integer(LCacheWrite);
  end;

  // ---------------------------------------------------------------------------
  // FIN BLOQUE NUEVO
  // ---------------------------------------------------------------------------

  FLastContent := '';
  ToolCalls := TObjectList<TAiToolsFunction>.Create;

  try
    LComputerCallDone := False;

    // 2. Iterar el array 'output' (Polimorfismo: Messages, Tools, Images)
    if jObj.TryGetValue<TJSonArray>('output', JOutput) then
    begin
      for I := 0 to JOutput.Count - 1 do
      begin
        JItem := TJSonObject(JOutput.Items[I]);
        if not JItem.TryGetValue<String>('type', SType) then
          Continue;

        // --- TIPO: MESSAGE ---
        if SType = 'message' then
        begin
          if JItem.TryGetValue<TJSonArray>('content', JContent) then
          begin
            for K := 0 to JContent.Count - 1 do
            begin
              JContentItem := TJSonObject(JContent.Items[K]);
              if JContentItem.TryGetValue<String>('type', SVal) then
              begin
                // A) TEXTO
                if (SVal = 'output_text') then
                begin
                  if JContentItem.TryGetValue<String>('text', SVal) then
                    FLastContent := FLastContent + SVal;

                  // B) ANNOTATIONS (Citas y Archivos)
                  if JContentItem.TryGetValue<TJSonArray>('annotations', JAnnotations) then
                  begin
                    for A := 0 to JAnnotations.Count - 1 do
                    begin
                      JAnno := JAnnotations.Items[A] as TJSonObject;
                      if not JAnno.TryGetValue<string>('type', SVal) then
                        Continue;

                      // 1. ARCHIVOS GENERADOS (Code Interpreter)
                      if SVal = 'container_file_citation' then
                      begin
                        GeneratedFile := TAiMediaFile.Create;

                        // Capturamos el file_id
                        if JAnno.TryGetValue<string>('file_id', SId) then
                          GeneratedFile.IdFile := SId;

                        // Capturamos el nombre
                        if JAnno.TryGetValue<string>('filename', SId) then
                          GeneratedFile.FileName := SId;

                        // CR?TICO: Capturamos el container_id y lo guardamos en CloudState
                        if JAnno.TryGetValue<string>('container_id', SContainerId) then
                          GeneratedFile.CloudState := SContainerId;

                        try
                          DownLoadFile(GeneratedFile);
                        except
                          on E: Exception do
                            LogDebug('Error downloading container file: ' + E.Message);
                        end;

                        // A?adir al mensaje de respuesta
                        ResMsg.MediaFiles.Add(GeneratedFile);
                      end

                      // -- Citas Web (Web Search) --
                      else if SVal = 'url_citation' then
                      begin
                        if not Assigned(ResMsg.WebSearchResponse) then
                        begin
                          ResMsg.WebSearchResponse := TAiWebSearch.Create;
                          ResMsg.WebSearchResponse.&type := 'web_search_results';
                        end;

                        WebItem := TAiWebSearchItem.Create;
                        WebItem.&type := 'url_citation';
                        JAnno.TryGetValue<Integer>('start_index', WebItem.start_index);
                        JAnno.TryGetValue<Integer>('end_index', WebItem.end_index);
                        JAnno.TryGetValue<string>('url', WebItem.Url);
                        JAnno.TryGetValue<string>('title', WebItem.title);

                        ResMsg.WebSearchResponse.annotations.Add(WebItem);
                      end;
                    end;
                  end;
                end
                // C) REFUSAL (Rechazo de seguridad)
                else if (SVal = 'refusal') then
                begin
                  if JContentItem.TryGetValue<String>('refusal', SVal) then
                    FLastContent := FLastContent + ' [REFUSAL: ' + SVal + ']';
                  ResMsg.IsRefusal := True;
                end;
              end;
            end;
          end;
        end

        // --- TIPO: IMAGE GENERATION ---
        else if SType = 'image_generation_call' then
        begin
          var
          ImgBase64 := '';
          var
          ImgPrompt := '';
          var
          ImgId := '';
          var
          ImgFormat := 'png'; // Valor por defecto

          // 1. Obtener el Base64: La API Responses usa 'result', pero dejamos 'image' por seguridad
          if not JItem.TryGetValue<string>('result', ImgBase64) then
            JItem.TryGetValue<string>('image', ImgBase64);

          if ImgBase64 <> '' then
          begin
            // 2. Extraer metadatos
            JItem.TryGetValue<string>('revised_prompt', ImgPrompt);
            JItem.TryGetValue<string>('id', ImgId);
            JItem.TryGetValue<string>('output_format', ImgFormat);

            if ImgId = '' then
              ImgId := 'gen_' + IntToStr(TThread.GetTickCount);

            // 3. Crear MediaFile
            GeneratedFile := TAiMediaFile.Create;

            // Cargamos el contenido (Base64)
            GeneratedFile.LoadFromBase64(ImgId + '.' + ImgFormat, ImgBase64);

            // Guardamos el prompt revisado en Transcription
            GeneratedFile.Transcription := ImgPrompt;

            // Guardamos el ID
            GeneratedFile.IdFile := ImgId;

            // 4. A?adir al mensaje de respuesta actual
            ResMsg.MediaFiles.Add(GeneratedFile);

            // 5. Si el mensaje de texto viene vac?o, ponemos un indicador en el Prompt
            if ResMsg.Prompt = '' then
              ResMsg.Prompt := '[Image Generated] ' + Copy(ImgPrompt, 1, 50) + '...';
          end;
        end

        // --- TIPO: FUNCTION CALL (STANDARD TOOL) ---
        else if SType = 'function_call' then
        begin
          ToolCall := TAiToolsFunction.Create;

          // CR?TICO: Obtener call_id para responder luego
          if JItem.TryGetValue<String>('call_id', SCallId) then
            ToolCall.Id := SCallId
          else if JItem.TryGetValue<String>('id', SId) then
            ToolCall.Id := SId;

          if JItem.TryGetValue<String>('name', SVal) then
            ToolCall.Name := SVal;
          if JItem.TryGetValue<String>('arguments', SVal) then
            ToolCall.Arguments := SVal;
          // Marca de tool asincrona: el turno NO se bloquea esperando este
          // resultado, que puede entregarse despues con el mismo call_id.
          ToolCall.IsAsync := JItem.GetValue<Boolean>('async', False);

          ToolCalls.Add(ToolCall);
        end

        // --- TIPO: SHELL CALL (CON SOPORTE TAISHELL Y LEGACY) ---
        else if SType = 'shell_call' then
        begin
          if JItem.TryGetValue<String>('call_id', SCallId) then
          begin
            // -----------------------------------------------------------------
            // 1. GUARDAR LA PETICI?N (CALL) EN EL HISTORIAL
            // -----------------------------------------------------------------
            // Guardamos el JSON crudo del item 'shell_call' como un mensaje del asistente.
            // Esto es crucial para mantener la cadena: User -> ShellCall -> ShellOutput -> User
            var
            HistMsg := TAiChatMessage.Create(JItem.ToString, 'assistant');
            HistMsg.ToolCallId := SCallId;
            HistMsg.PreviousResponseId := FResponseId;
            HistMsg.Id := Self.Messages.Count + 1;
            Self.Messages.Add(HistMsg);

            // -----------------------------------------------------------------
            // 2. EJECUTAR COMANDOS
            // -----------------------------------------------------------------
            var
              JAction: TJSonObject;
            if JItem.TryGetValue<TJSonObject>('action', JAction) then
            begin

              // OPCI?N A: Usar Componente ShellTool (Sesi?n Persistente)
              if Assigned(ChatTools.ShellTool) then
              begin
                // Delegamos la ejecuci?n y el formateo del JSON de respuesta al componente
                var
                ShellJsonOutput := ChatTools.ShellTool.Execute(SCallId, JAction);

                // Crear y guardar el mensaje de respuesta de la herramienta
                NewMsg := TAiChatMessage.Create(ShellJsonOutput, 'tool');
                NewMsg.ToolCallId := SCallId;
                NewMsg.PreviousResponseId := FResponseId;
                NewMsg.Id := Self.Messages.Count + 1;
                Self.Messages.Add(NewMsg);
              end

              // OPCI?N B: Fallback Legacy (Ejecuci?n aislada)
              else
              begin
                var
                  Commands: TJSonArray;
                var
                  MaxLen: Integer := 0;

                JAction.TryGetValue<TJSonArray>('commands', Commands);
                JAction.TryGetValue<Integer>('max_output_length', MaxLen);

                var
                JOutputArr := TJSonArray.Create;

                // Iterar comandos
                if Assigned(Commands) then
                  for var C := 0 to Commands.Count - 1 do
                  begin
                    var
                    CmdStr := Commands.Items[C].Value;
                    var
                    OutStd := '';
                    var
                    OutErr := '';
                    var
                    ExitCode := 0;
                    var
                    Handled := False;

                    // 1. Evento de Usuario
                    if Assigned(FOnShellCommand) then
                      FOnShellCommand(Self, CmdStr, SCallId, OutStd, OutErr, ExitCode, Handled);

                    // 2. Ejecuci?n Autom?tica
                    if (not Handled) and FAllowAutoShell then
                    begin
                      try
                        OutStd := TUtilsSystem.RunCommandLine(CmdStr);
                        ExitCode := 0;
                      except
                        on E: Exception do
                        begin
                          OutErr := E.Message;
                          ExitCode := 1;
                        end;
                      end;
                    end
                    else if not Handled then
                    begin
                      OutErr := 'Shell execution denied (ShellTool not assigned and AllowAutoShell=False).';
                      ExitCode := 126;
                    end;

                    // Truncar si es necesario
                    if (MaxLen > 0) and (Length(OutStd) > MaxLen) then
                      OutStd := Copy(OutStd, 1, MaxLen) + '... [truncated]';

                    // Construir respuesta del comando individual
                    var
                    JCmdRes := TJSonObject.Create;
                    JCmdRes.AddPair('stdout', OutStd);
                    JCmdRes.AddPair('stderr', OutErr);

                    var
                    JOutcome := TJSonObject.Create;
                    JOutcome.AddPair('type', 'exit');
                    JOutcome.AddPair('exit_code', ExitCode);
                    JCmdRes.AddPair('outcome', JOutcome);

                    JOutputArr.Add(JCmdRes);
                  end;

                // Construir shell_call_output final
                var
                OutputJson := TJSonObject.Create;
                try
                  OutputJson.AddPair('type', 'shell_call_output');
                  OutputJson.AddPair('call_id', SCallId);
                  if MaxLen > 0 then
                    OutputJson.AddPair('max_output_length', MaxLen);
                  OutputJson.AddPair('output', JOutputArr);

                  // A?adir mensaje a la cola
                  NewMsg := TAiChatMessage.Create(OutputJson.ToString, 'tool');
                  NewMsg.ToolCallId := SCallId;
                  NewMsg.PreviousResponseId := FResponseId;
                  NewMsg.Id := Self.Messages.Count + 1;
                  Self.Messages.Add(NewMsg);
                finally
                  OutputJson.Free;
                end;
              end;
            end;
          end;
        end

        // --- TIPO: COMPUTER CALL (CONTROL DE PANTALLA) ---
        // gpt-6-astra manda un LOTE: un unico computer_call con un array 'actions'
        // (p.ej. keypress[WIN,r] + type 'notepad' + keypress[ENTER]). Se ejecutan en
        // orden y se responde con UN solo computer_call_output por call_id, con el
        // screenshot final: el API exige exactamente un output por llamada.
        else if SType = 'computer_call' then
        begin
          if JItem.TryGetValue<String>('call_id', SCallId) then
          begin
            // 1. Guardar el call crudo en el historial (cadena User -> Call -> Output)
            var
            HistCU := TAiChatMessage.Create(JItem.ToString, 'assistant');
            HistCU.ToolCallId := SCallId;
            HistCU.PreviousResponseId := FResponseId;
            HistCU.Id := Self.Messages.Count + 1;
            Self.Messages.Add(HistCU);

            var
              LShot: TAiMediaFile;
            var
              LDelegated: Boolean;
            LShot := nil;
            // Lote delegado: nadie lo ejecuta en este proceso. O porque el
            // interceptor lo reclamo, o porque no hay con que hacerlo aqui.
            LDelegated := False;
            try
              // 2. Ejecutar TODAS las acciones del lote, en orden
              var
                JActions: TJSonArray;
              if not Assigned(ChatTools.ComputerUseTool) then
              begin
                // cap_ComputerUse declara el tool al modelo, asi que el modelo
                // lo va a usar: sin el componente no hay ejecutor ni captura, y
                // un computer_call_output sin image_url es un 400 seguro. Se deja
                // el call crudo en el historial y se corta el turno, avisando,
                // porque esto es configuracion incompleta: en OpenAI el unico
                // punto de intercepcion (OnCallToolFunction) vive DENTRO del
                // recorrido de 'actions', que necesita el componente.
                LDelegated := True;
                FLastError := 'computer_call ' + SCallId +
                  ': cap_ComputerUse esta activo pero ChatTools.ComputerUseTool no '
                  + 'esta asignado. El turno se corta sin responder al modelo.';
                DoError(FLastError, nil);
              end
              else if not JItem.TryGetValue<TJSonArray>('actions', JActions) then
              begin
                // Forma inesperada del item: astra manda siempre un array
                // 'actions', aunque el lote sea de una sola accion.
                LDelegated := True;
                FLastError := 'computer_call ' + SCallId +
                  ': el item no trae el array "actions" esperado.';
                DoError(FLastError, nil);
              end
              else
              begin
                for var Ai := 0 to JActions.Count - 1 do
                begin
                  var
                  JAct := JActions.Items[Ai] as TJSonObject;
                  var
                  LCU := TAiToolsFunction.Create;
                  try
                    LCU.Id := SCallId;
                    LCU.Name := JAct.GetValue<string>('type', '');
                    LCU.Arguments := JAct.ToJSON;
                    ChatTools.ComputerUseTool.TranslateOpenAIToolCall(LCU);

                    if Assigned(FOnCallToolFunction) then
                      FOnCallToolFunction(Self, LCU);

                    // Mismo contrato que Claude y que el bridge generico de
                    // TAiChat: si el interceptor lleno Response, no se ejecuta
                    // en local. Aqui la delegacion es ATOMICA sobre el lote
                    // completo: un computer_call es una unidad con un unico
                    // computer_call_output, y repartir sus acciones entre un
                    // ejecutor local y uno remoto dejaria el screenshot final
                    // sin dueño. La primera accion reclamada entrega el resto.
                    if LCU.Response <> '' then
                    begin
                      LDelegated := True;
                      Break;
                    end;

                    // Solo interesa la foto posterior a la ULTIMA accion: las
                    // intermedias se descartan para no inflar tokens ni latencia.
                    FreeAndNil(LShot);
                    ChatTools.ComputerUseTool.ProcessToolCall(LCU, LShot);
                  finally
                    LCU.Free;
                  end;
                end;

                // Si el lote no dejo screenshot (accion fallida o denegada por
                // seguridad), se fuerza uno: el output NO admite quedarse sin
                // imagen (el API pide exactamente uno de image_url o file_id),
                // y ademas el modelo necesita ver el estado resultante.
                if (not LDelegated) and (not Assigned(LShot)) then
                begin
                  var
                  LSnap := TAiToolsFunction.Create;
                  try
                    LSnap.Id := SCallId;
                    LSnap.Name := 'screenshot';
                    LSnap.Arguments := '{}';
                    ChatTools.ComputerUseTool.ProcessToolCall(LSnap, LShot);
                  finally
                    LSnap.Free;
                  end;
                end;
              end;

              // 3. Devolver un unico computer_call_output con la imagen final.
              //    Si el lote se delego no se responde nada y no se marca
              //    LComputerCallDone: sin output que enviar, recurrir solo
              //    conseguiria que el modelo reciba dos veces el mismo call.
              if (not LDelegated) and (not Assigned(LShot)) then
              begin
                // El output exige exactamente una imagen (image_url o
                // file_id). Sin screenshot -- normalmente porque el
                // TAiComputerUseTool no tiene OnExecuteAction /
                // OnRequestScreenshot asignados -- enviarlo es un 400
                // seguro, asi que se corta el turno dejando constancia.
                FLastError := 'computer_call ' + SCallId +
                  ': no se pudo capturar la pantalla. Revise OnExecuteAction '
                  + 'y OnRequestScreenshot del TAiComputerUseTool.';
                DoError(FLastError, nil);
              end
              else if not LDelegated then
              begin
                LComputerCallDone := True;

                var
                JCUOut := TJSonObject.Create;
                try
                  JCUOut.AddPair('type', 'computer_call_output');
                  JCUOut.AddPair('call_id', SCallId);
                  var
                  JShotObj := TJSonObject.Create;
                  JShotObj.AddPair('type', 'computer_screenshot');
                  if Assigned(LShot) then
                    JShotObj.AddPair('image_url', 'data:' + LShot.MimeType + ';base64,' + LShot.Base64);
                  JCUOut.AddPair('output', JShotObj);

                  NewMsg := TAiChatMessage.Create(JCUOut.ToString, 'tool');
                  NewMsg.ToolCallId := SCallId;
                  NewMsg.PreviousResponseId := FResponseId;
                  NewMsg.Id := Self.Messages.Count + 1;
                  Self.Messages.Add(NewMsg);
                finally
                  JCUOut.Free;
                end;
              end;
            finally
              FreeAndNil(LShot);
            end;
          end;
        end

        // --- TIPO: APPLY PATCH (EDICI?N DE ARCHIVOS) ---
        else if SType = 'apply_patch_call' then
        begin
          // 1. Extraer datos de la operaci?n
          var
          OpType := '';
          var
          OpPath := '';
          var
          OpDiff := '';

          if JItem.TryGetValue<String>('call_id', SCallId) then
          begin
            var
              JOp: TJSonObject;
            if JItem.TryGetValue<TJSonObject>('operation', JOp) then
            begin
              JOp.TryGetValue<string>('type', OpType);
              JOp.TryGetValue<string>('path', OpPath);
              JOp.TryGetValue<string>('diff', OpDiff);
            end;

            var
            PatchStatus := 'failed';
            var
            PatchOutput := '';
            var
            Handled := False;

            // OPCI?N A: Evento de Usuario
            if Assigned(FOnApplyPatch) then
            begin
              try
                FOnApplyPatch(Self, OpType, OpPath, OpDiff, SCallId, PatchStatus, PatchOutput);
                Handled := True;
              except
                on E: Exception do
                begin
                  PatchStatus := 'failed';
                  PatchOutput := 'Exception in OnApplyPatch: ' + E.Message;
                  Handled := True;
                end;
              end;
            end;

            // OPCI?N B: Autom?tico (TAiTextEditorTool)
            if (not Handled) and (Assigned(ChatTools.TextEditorTool)) then
            begin
              try
                var
                JCmd := TJSonObject.Create;
                try
                  if OpType = 'delete_file' then
                  begin
                    JCmd.AddPair('command', 'delete');
                    JCmd.AddPair('path', OpPath);
                  end
                  // create_file trae el archivo completo en V4A (cada linea con
                  // '+'): no hay hunks. Antes iba a apply_diff, que leia el
                  // archivo (no existe) y fallaba: el modelo no podia crear nada.
                  else if OpType = 'create_file' then
                  begin
                    JCmd.AddPair('command', 'create');
                    JCmd.AddPair('path', OpPath);
                    JCmd.AddPair('file_text', V4ACreateFileText(OpDiff));
                  end
                  else
                  begin
                    JCmd.AddPair('command', 'apply_diff');
                    JCmd.AddPair('path', OpPath);
                    JCmd.AddPair('diff_text', OpDiff);
                  end;

                  var
                  ResStr := ChatTools.TextEditorTool.Execute(JCmd.ToString);

                  if ResStr.StartsWith('Error') then
                  begin
                    PatchStatus := 'failed';
                    PatchOutput := ResStr;
                  end
                  else
                  begin
                    PatchStatus := 'completed';
                    PatchOutput := ResStr;
                  end;
                finally
                  JCmd.Free;
                end;
              finally
              end;
            end;

            // 4. Crear mensaje de respuesta
            var
            OutputJson := TJSonObject.Create;
            try
              OutputJson.AddPair('type', 'apply_patch_call_output');
              OutputJson.AddPair('call_id', SCallId);
              OutputJson.AddPair('status', PatchStatus);
              if PatchOutput <> '' then
                OutputJson.AddPair('output', PatchOutput);

              NewMsg := TAiChatMessage.Create(OutputJson.ToString, 'tool');
              NewMsg.ToolCallId := SCallId;
              NewMsg.PreviousResponseId := FResponseId;
              NewMsg.Id := Self.Messages.Count + 1;
              Self.Messages.Add(NewMsg);
            finally
              OutputJson.Free;
            end;
          end;
        end;
      end;
    end;

    // 3. Finalizar procesamiento del mensaje de texto
    ResMsg.Prompt := FLastContent;
    ResMsg.PreviousResponseId := FResponseId;

    // 4. Ejecutar Tools est?ndar (Functions) si las hay
    if ToolCalls.Count > 0 then
    begin
      SetLength(TaskList, ToolCalls.Count);

      for I := 0 to ToolCalls.Count - 1 do
      begin
        ToolCall := ToolCalls[I];
        ToolCall.ResMsg := ResMsg;
        ToolCall.AskMsg := GetLastMessage; // Contexto

        _CreateTask(ToolCall, I); // subrutina local garantiza captura por valor
      end;

      // Bombear Synchronize/Queue mientras se espera, para no colgar la app si un
      // tool call accede a la VCL/FMX via TThread.Synchronize (issue #103).
      // OJO: CheckSynchronize SOLO es valido en el hilo principal; en hilos
      // secundarios (p.ej. workers Indy de un servicio headless) LANZA excepcion
      // "CheckSynchronize called from thread X". Fuera del main thread solo
      // esperamos (los tool calls que tocan UI ya no aplican). Mismo criterio que
      // TMCPClientSSE.WaitForInitialization.
      while not TTask.WaitForAll(TaskList, 10) do
        if TThread.CurrentThread.ThreadID = MainThreadID then
          CheckSynchronize(0)
        else
          Sleep(10);

      // Crear mensajes de respuesta de tools
      for I := 0 to ToolCalls.Count - 1 do
      begin
        ToolCall := ToolCalls[I];
        NewMsg := TAiChatMessage.Create(ToolCall.Response, 'tool');
        NewMsg.ToolCallId := ToolCall.Id;
        NewMsg.FunctionName := ToolCall.Name;
        NewMsg.PreviousResponseId := FResponseId;
        for var LMF in ToolCall.MediaFiles do
          NewMsg.AddMediaFile(LMF);
        ToolCall.MediaFiles.OwnsObjects := False;
        NewMsg.Id := Self.Messages.Count + 1;
        Self.Messages.Add(NewMsg);
      end;

      // Re-ejecutar el chat con los resultados de las tools (Loop Agentic)
      Self.Run(Nil, ResMsg);
    end
    else
    begin
      // Si no hubo Function Calls, revisamos si hubo Shell Calls o Patch Calls que agregaron mensajes
      // al historial. Si es as?, debemos hacer recursi?n para que la IA vea el resultado.
      // (Verificamos si el ?ltimo mensaje es de tipo 'tool')
      // El computer_call va aparte: se recurre aunque haya texto, porque el
      // modelo comenta cada paso mientras sigue conduciendo la pantalla.
      if (Self.Messages.Count > 0) and (Self.Messages.Last.Role = 'tool') and
         ((FLastContent = '') or LComputerCallDone) then
      begin
        // Recursi?n para que la IA responda al resultado del shell/patch
        Self.Run(Nil, ResMsg);
      end
      else
      begin
        // Flujo normal finalizado
        If cap_ExtractCode in ModelConfig.SessionCaps then
        Begin
          Var
          Code := TMarkdownCodeExtractor.Create;
          Try
            Var
            CodeFiles := Code.ExtractCodeFiles(FLastContent);
            For var CodeFile in CodeFiles do
            Begin
              Var
              St := TStringStream.Create(CodeFile.Code);
              Try
                St.Position := 0;
                var
                MF := TAiMediaFile.Create;
                MF.LoadFromStream('file.' + CodeFile.FileType, St);
                ResMsg.MediaFiles.Add(MF);
              Finally
                St.Free;
              End;
            End;
          Finally
            Code.Free;
          End;
        End;

        DoProcessResponse(GetLastMessage, ResMsg, FLastContent);

        if Assigned(FOnReceiveDataEnd) then
          FOnReceiveDataEnd(Self, ResMsg, jObj, 'assistant', FLastContent);
      end;
    end;

  finally
    ToolCalls.Free;
  end;
end;


// -----------------------------------------------------------------------------
// M?TODOS DE EJECUCI?N (HTTP)
// -----------------------------------------------------------------------------

function TAiOpenChat.InternalRunCompletions(ResMsg, AskMsg: TAiChatMessage): String;
var
  ABody, sUrl: String;
  Res: IHTTPResponse;
  St: TStringStream;
  FHeaders: TNetHeaders;
  jObj: TJSonObject;
begin
  FBusy := True;
  FAbort := False;
  FLastError := '';
  FResponseStatus := '';
  FLastContent := ''; // limpia el acumulado del turno anterior (streaming lee delta a delta)

  // 1. Asegurar que el mensaje del USUARIO est? en el historial
  if FMessages.IndexOf(AskMsg) < 0 then
  begin
    AskMsg.Id := FMessages.Count + 1;
    FMessages.Add(AskMsg);
    if Assigned(FOnAddMessage) then
      FOnAddMessage(Self, AskMsg, Nil, AskMsg.Role, AskMsg.Prompt);
  end;

  St := TStringStream.Create('', TEncoding.UTF8);
  if Url.EndsWith('/') then
    sUrl := Url + 'responses'
  else
    sUrl := Url + '/responses';

  try
    DoStateChange(acsConnecting, AiStr('state.sending'));

    FHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];
    FClient.ContentType := 'application/json';

    ABody := InitChatCompletions;
    St.WriteString(ABody);
    St.Position := 0;

    LogDebug('--Request-Body--');
    LogDebug('    ' + ABody);

    FResponse.Clear;
    Res := FClient.Post(sUrl, St, FResponse, FHeaders);

    if not Assigned(Res) then
      raise Exception.CreateFmt(AiStr('core.connection_failed'), [sUrl]);

    if FClient.Asynchronous = False then
    begin
      // ... (L?gica s?ncrona se mantiene igual) ...
      if Res.StatusCode = 200 then
      begin

        LogDebug('--Response Sincrono--');
        LogDebug('    ' + Res.ContentAsString);

        jObj := TJSonObject(TJSonObject.ParseJSONValue(Res.ContentAsString));
        try
          FBusy := False;
          ParseChat(jObj, ResMsg);
          Result := FLastContent;
        finally
          FreeAndNil(jObj);
        end;
      end
      else
        Raise EAiHttpError.CreateStatus(Res.StatusCode, Res.ContentAsString);
    end;
  finally
    if FClient.Asynchronous = False then
      St.Free
    else
    begin
      if Assigned(FCurrentPostStream) then
        FreeAndNil(FCurrentPostStream);
      FCurrentPostStream := St;
    end;
  end;
end;

function TAiOpenChat.MediaModel(const AMarkers: array of string; const ADefault: string): string;
var
  M: string;
begin
  Result := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);
  for M in AMarkers do
    if ContainsText(Result, M) then
      Exit;
  Result := ADefault;
end;

function TAiOpenChat.InternalRunImageVideoGeneration(ResMsg, AskMsg: TAiChatMessage): String;
var
  // Variables locales para capturar en el thread an?nimo
  CaptureApiKey: string;
  CaptureUrl: string;
  CapturePrompt: string;
  CaptureModel: string;
  CaptureVideoParams: TStrings;
  CaptureImageFile: TAiMediaFile;
  CaptureResMsg: TAiChatMessage;
  LTask: ITask;
begin
  // 1. Configuraci?n Inicial (Hilo Principal)
  Result := 'Iniciando generaci?n de video...';

  CaptureApiKey := ApiKey;
  CaptureUrl := Url;
  if not CaptureUrl.EndsWith('/') then
    CaptureUrl := CaptureUrl + '/';

  CapturePrompt := AskMsg.Prompt;
  if CapturePrompt = '' then
    CapturePrompt := 'Generate a video';

  // Configurar modelo
  CaptureModel := Model;
  if (Pos('sora', LowerCase(CaptureModel)) = 0) then
    CaptureModel := 'sora-2';

  // Parametros
  CaptureVideoParams := TStringList.Create;
  CaptureVideoParams.Assign(VideoParams.Params);

  // Imagen de referencia
  CaptureImageFile := nil;
  if AskMsg.MediaFiles.Count > 0 then
  begin
    var
    LFile := AskMsg.MediaFiles.GetMediaList([Tfc_Image], False);
    if Length(LFile) > 0 then
    begin
      CaptureImageFile := TAiMediaFile.Create;
      CaptureImageFile.Assign(LFile[0]);
    end;
  end;

  CaptureResMsg := ResMsg;

  // 2. Ejecuci?n As?ncrona
  LTask := TTask.Run(
    procedure
    var
      AsyncClient: TNetHTTPClient;
      AsyncFormData: TMultipartFormData;
      AsyncResponse: IHTTPResponse;
      AsyncJson: TJSonObject;
      PollingUrl: string;
      VideoMedia: TAiMediaFile;
      VideoUrl: string;
      PollCount, ProgressPct: Integer;
      sPollCount: String;
      FinalStatus: string;
      ErrMessage: string;

      // CORRECCION: Declaraci?n expl?cita como en tu unidad Sora
      AuthHeader: TNetHeaders;
      EndpointUrl: string;
    begin
      AsyncClient := TNetHTTPClient.Create(nil);
      AsyncFormData := TMultipartFormData.Create;
      try
        try
          // --- A. INICIAR JOB ---
          EndpointUrl := CaptureUrl + 'videos';

          // Construcci?n expl?cita del header
          AuthHeader := [TNetHeader.Create('Authorization', 'Bearer ' + CaptureApiKey)];

          AsyncFormData.AddField('prompt', CapturePrompt);
          AsyncFormData.AddField('model', CaptureModel);

          if CaptureVideoParams.Values['size'] <> '' then
            AsyncFormData.AddField('size', CaptureVideoParams.Values['size'])
          else
            AsyncFormData.AddField('size', '1280x720');

          if CaptureVideoParams.Values['seconds'] <> '' then
            AsyncFormData.AddField('seconds', CaptureVideoParams.Values['seconds'])
          else
            AsyncFormData.AddField('seconds', '4');

          if Assigned(CaptureImageFile) then
          begin
            CaptureImageFile.Content.Position := 0;
{$IF CompilerVersion < 36}
            AsyncFormData.AddStream('input_reference', CaptureImageFile.Content, CaptureImageFile.FileName, CaptureImageFile.MimeType);
{$ELSE}
            AsyncFormData.AddStream('input_reference', CaptureImageFile.Content, False, CaptureImageFile.FileName, CaptureImageFile.MimeType);
{$ENDIF}
          end;

          // LLAMADA CORREGIDA (Id?ntica a tu unidad Sora)
          AsyncResponse := AsyncClient.Post(EndpointUrl, AsyncFormData, nil, AuthHeader);

          if AsyncResponse.StatusCode <> 200 then
            raise Exception.CreateFmt(AiStr('chat.openai.sora_start_error'), [AsyncResponse.ContentAsString]);

          AsyncJson := TJSonObject.ParseJSONValue(AsyncResponse.ContentAsString) as TJSonObject;
          try
            // Validaci?n extra para evitar crash si id no existe
            if (AsyncJson = nil) or (not AsyncJson.TryGetValue<String>('id', sPollCount { dummy var used for string id } )) then
            begin
              // Reintentamos leer como string
              var
                LJobId: string;
              if (AsyncJson <> nil) and AsyncJson.TryGetValue<string>('id', LJobId) then
                PollingUrl := EndpointUrl + '/' + LJobId
              else
                raise Exception.Create(AiStr('chat.openai.no_video_id'));
            end
            else
            begin
              // Si entr? aqu? es raro (PollCount es int), mejor usamos variable string directa
              PollingUrl := EndpointUrl + '/' + AsyncJson.GetValue<string>('id');
            end;

            // Notificar
            var
            LJobIdStr := AsyncJson.GetValue<string>('id');
            var
            LStatStr := AsyncJson.GetValue<string>('status');
            TThread.Queue(nil,
              procedure
              begin
                DoStateChange(acsToolExecuting, AiFmt('state.sora_started', [LJobIdStr, LStatStr]));
              end);
          finally
            AsyncJson.Free;
          end;

          // --- B. POLLING LOOP ---
          PollCount := 0;

          while True do
          begin
            Inc(PollCount);
            Sleep(5000);

            // LLAMADA GET (Tambi?n usa AuthHeader expl?cito)
            AsyncResponse := AsyncClient.Get(PollingUrl, nil, AuthHeader);

            if AsyncResponse.StatusCode <> 200 then
              Break;

            AsyncJson := TJSonObject.ParseJSONValue(AsyncResponse.ContentAsString) as TJSonObject;
            try
              if not Assigned(AsyncJson) then
                Continue;

              AsyncJson.TryGetValue<string>('status', FinalStatus);
              AsyncJson.TryGetValue<Integer>('progress', ProgressPct);

              TThread.Queue(nil,
                procedure
                begin
                  if Assigned(OnProgressEvent) then
                    OnProgressEvent(Self, FinalStatus, ProgressPct, 100);
                end);

              if FinalStatus = 'completed' then
                Break;
              if FinalStatus = 'failed' then
              begin
                ErrMessage := 'Video generation failed';
                var
                  JErr: TJSonObject;
                if AsyncJson.TryGetValue<TJSonObject>('error', JErr) then
                  ErrMessage := ErrMessage + ': ' + JErr.GetValue<string>('message');
                raise Exception.Create(ErrMessage);
              end;
            finally
              AsyncJson.Free;
            end;

            if PollCount > 120 then
              raise Exception.Create(AiStr('chat.openai.video_timeout'));
          end;

          // --- C. DESCARGAR VIDEO ---
          TThread.Queue(nil,
            procedure
            begin
              DoStateChange(acsToolExecuting, AiStr('state.downloading_video'));
            end);

          VideoUrl := PollingUrl + '/content';
          VideoMedia := TAiMediaFile.Create;
          var
          VideoStream := TMemoryStream.Create;
          try
            // LLAMADA GET DOWNLOAD (Usa AuthHeader expl?cito)
            AsyncResponse := AsyncClient.Get(VideoUrl, VideoStream, AuthHeader);

            if AsyncResponse.StatusCode = 200 then
            begin
              VideoStream.Position := 0;
              VideoMedia.LoadFromStream('sora_video.mp4', VideoStream);
              // Usamos el ID del job como nombre en la nube, extraido de la URL
              var
                Parts: TArray<string> := PollingUrl.Split(['/']);
              if Length(Parts) > 0 then
                VideoMedia.CloudName := Parts[High(Parts)];

              VideoMedia.CloudState := 'completed';

              TThread.Queue(nil,
                procedure
                begin
                  CaptureResMsg.MediaFiles.Add(VideoMedia);
                  CaptureResMsg.Prompt := Format('Video generated successfully.', []);

                  DoStateChange(acsFinished, AiStr('state.video_ready'));
                  if Assigned(FOnReceiveDataEnd) then
                    FOnReceiveDataEnd(Self, CaptureResMsg, nil, 'assistant', CaptureResMsg.Prompt);
                end);
            end
            else
            begin
              VideoMedia.Free;
              raise Exception.Create(AiStr('chat.openai.content_download_error'));
            end;
          except
            VideoStream.Free;
            raise;
          end;

        except
          on E: Exception do
          begin
            TThread.Queue(nil,
              procedure
              begin
                DoError(AiFmt('chat.err.sora', [E.Message]), E);
              end);
          end;
        end;
      finally
        AsyncFormData.Free;
        AsyncClient.Free;
        CaptureVideoParams.Free;
        if Assigned(CaptureImageFile) then
          CaptureImageFile.Free;
      end;
    end);
end;

procedure TAiOpenChat.DoCallFunction(ToolCall: TAiToolsFunction);
begin
  if not Assigned(AiFunctions) then
    Exit;

  // L?gica delegada a AiFunctions (soporta MCP y locales)
  if not AiFunctions.DoCallFunction(ToolCall) then
  begin
    // Fallback para l?gica antigua de eventos directos
    if Assigned(FOnCallToolFunction) then
      FOnCallToolFunction(Self, ToolCall);
  end;
end;

function TAiOpenChat.DownLoadFile(aMediaFile: TAiMediaFile): String;
var
  LUrl: string;
  LResponse: IHTTPResponse;
  LStream: TMemoryStream;
  Headers: TNetHeaders;
  TmpClient: TNetHTTPClient;
begin
  Result := '';

  // Validar IDs
  if (aMediaFile.IdFile = '') or (aMediaFile.CloudState = '') then
    Exit;

  // Construir URL
  LUrl := Format('%scontainers/%s/files/%s/content', [Url, aMediaFile.CloudState, aMediaFile.IdFile]);

  LStream := TMemoryStream.Create;
  TmpClient := TNetHTTPClient.Create(nil); // <--- Creamos instancia aislada
  try
    // Configuramos el cliente temporal igual que el principal
    // (Si usas propiedades SSL espec?ficas en FClient, c?pialas aqu? tambi?n)
    TmpClient.ResponseTimeout := 60000;

    Headers := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];

    // Usamos TmpClient en lugar de FClient
    LResponse := TmpClient.Get(LUrl, LStream, Headers);

    if LResponse.StatusCode = 200 then
    begin
      if LStream.Size > 0 then
      begin
        LStream.Position := 0;
        aMediaFile.LoadFromStream(aMediaFile.FileName, LStream);
        Result := aMediaFile.FileName;
      end
      else
        raise Exception.Create(AiStr('chat.empty_stream'));
    end
    else
      raise Exception.CreateFmt(AiStr('chat.openai.file_download_error'), [LResponse.StatusCode, LResponse.StatusText]);
  finally
    TmpClient.Free;
    LStream.Free;
  end;
end;

// -----------------------------------------------------------------------------
// M?TODOS LEGACY / ENDPOINTS SEPARADOS (Audio)
// -----------------------------------------------------------------------------
function TAiOpenChat.InternalRunNativeSpeechGeneration(ResMsg, AskMsg: TAiChatMessage): String;
var
  LUrl, LModel, LVoice, LResponseFormat: string;
  LBodyStream: TStringStream;
  LResponseStream: TMemoryStream;
  LHeaders: TNetHeaders; // <--- Variable ya declarada, ahora la usaremos
  LResponse: IHTTPResponse;
  LJsonObject: TJSonObject;
  LErrorResponse: string;
  LNewAudioFile: TAiMediaFile;
  OldAsc: Boolean;
begin
  Result := ''; // La funci?n Run devuelve el texto, que en este caso es vac?o.
  FBusy := True;
  FLastError := '';
  FLastContent := '';
  FLastPrompt := AskMsg.Prompt;

  // 1. A?adir el mensaje del usuario al historial para mantener la consistencia
  if FMessages.IndexOf(AskMsg) < 0 then // Solo lo a?adimos si no est? ya en la lista
  begin
    AskMsg.Id := FMessages.Count + 1;
    FMessages.Add(AskMsg);
    if Assigned(FOnAddMessage) then
      FOnAddMessage(Self, AskMsg, Nil, AskMsg.Role, AskMsg.Prompt);
  end;

  // 2. Preparar par?metros para la API de TTS
  LUrl := Url + 'audio/speech';
  // The chat model is not a TTS model: a chat on gpt-6.x that asks for audio (cap_GenAudio
  // gap) reached this endpoint with its own model and got 404 "Invalid URL". Same rule as
  // video (sora) and the Qwen/Mistral drivers: keep a TTS model, otherwise the default.
  LModel := MediaModel(['tts'], 'gpt-4o-mini-tts');
  // 'tts-1'; // O podr?as tener una propiedad espec?fica para el modelo TTS
  LVoice := TtsParams.Voice; // Usamos la propiedad del componente
  LResponseFormat := TtsParams.VoiceFormat; // Usamos la propiedad del componente

  // 3. Construir y ejecutar la petici?n
  LJsonObject := TJSonObject.Create;
  LBodyStream := nil;
  LResponseStream := TMemoryStream.Create;
  OldAsc := FClient.Asynchronous;

  try
    FClient.Asynchronous := False;

    LJsonObject.AddPair('model', LModel);
    LJsonObject.AddPair('input', AskMsg.Prompt);
    LJsonObject.AddPair('voice', LVoice);
    LJsonObject.AddPair('response_format', LResponseFormat);

    LBodyStream := TStringStream.Create(LJsonObject.ToJson, TEncoding.UTF8);

    LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];
    FClient.ContentType := 'application/json';

    LBodyStream.Position := 0;
{$IFDEF APIDEBUG}
    LBodyStream.SaveToFile('c:\temp\peticionAudio.json.txt');
    LBodyStream.Position := 0;
{$ENDIF}
    LResponse := FClient.Post(LUrl, LBodyStream, LResponseStream, LHeaders);

    // 4. Procesar la respuesta
    if LResponse.StatusCode = 200 then
    begin
      LNewAudioFile := TAiMediaFile.Create;
      try
        LResponseStream.Position := 0;
        LNewAudioFile.LoadFromStream('generated_audio.' + LResponseFormat, LResponseStream);

        ResMsg.MediaFiles.Add(LNewAudioFile);

        DoStateChange(acsFinished, AiStr('state.done')); // <--- ESTADO FINALIZADO
        if Assigned(FOnReceiveDataEnd) then
          FOnReceiveDataEnd(Self, ResMsg, nil, 'model', '');
      except
        LNewAudioFile.Free;
        raise;
      end;
    end
    else
    begin
      LResponseStream.Position := 0;
      LErrorResponse := TStreamReader.Create(LResponseStream).ReadToEnd;
      FLastError := Format('Error generando audio: %d, %s', [LResponse.StatusCode, LErrorResponse]);
      DoError(FLastError, nil);
    end;
  finally

    FClient.Asynchronous := OldAsc;

    LJsonObject.Free;
    LBodyStream.Free;
    LResponseStream.Free;
  end;

  FBusy := False;

end;

function TAiOpenChat.InternalRunNativeImageGeneration(ResMsg, AskMsg: TAiChatMessage): String;
var
  LUrl, LModel, LQuality, LSize, LValue: string;
  LBodyJson: TJSonObject;
  LBodyStream: TStringStream;
  LResponseStream: TStringStream;
  LHeaders: TNetHeaders;
  LResponse: IHTTPResponse;
  LResponseJson, LImageObject: TJSonObject;
  LDataArray: TJSonArray;
  LBase64Data, LRevisedPrompt, LErrorMsg: string;
  LNewImageFile: TAiMediaFile;
  OldAsync: Boolean;
begin
  Result := '';
  FBusy := True;
  FLastError := '';
  FLastContent := '';
  FLastPrompt := AskMsg.Prompt;

  if FMessages.IndexOf(AskMsg) < 0 then
  begin
    AskMsg.Id := FMessages.Count + 1;
    FMessages.Add(AskMsg);
    if Assigned(FOnAddMessage) then
      FOnAddMessage(Self, AskMsg, nil, AskMsg.Role, AskMsg.Prompt);
  end;

  LModel := MediaModel(['image'], 'gpt-image-1');   // a chat model is not an image model

  LUrl := Url + 'images/generations';

  // quality desde ImageParams.Params o por defecto según modelo
  LQuality := ImageParams.Params.Values['quality'];
  if LQuality = '' then
  begin
    case ImageParams.Resolution of
      mrLow:  LQuality := 'low';
      mrHigh: LQuality := 'high';
    else
      // mrDefault / mrMedium
      if LModel = 'dall-e-3' then LQuality := 'standard'
      else                        LQuality := 'medium';
    end;
  end;

  // size desde ImageParams.Params o por defecto según modelo
  LSize := ImageParams.Params.Values['size'];
  if LSize = '' then
  begin
    if LModel = 'dall-e-2' then LSize := '1024x1024'
    else                        LSize := '1024x1024';
  end;

  LBodyJson := TJSonObject.Create;
  LBodyStream := nil;
  LResponseStream := nil;
  LResponseJson := nil;
  OldAsync := FClient.Asynchronous;

  try
    FClient.Asynchronous := False;

    LBodyJson.AddPair('model', LModel);
    LBodyJson.AddPair('prompt', AskMsg.Prompt);
    LBodyJson.AddPair('n', TJSONNumber.Create(Max(1, N)));

    // 'response_format' y 'style' fueron RETIRADOS de la API de OpenAI (2026),
    // tambien para dall-e-2/3: enviarlos produce 400 "Unknown parameter"
    // (verificado contra api.openai.com jul-2026). La API decide el formato:
    // la familia gpt-image devuelve b64_json; el parsing de abajo cubre
    // ademas 'url' por compatibilidad con endpoints OpenAI-compatible.

    LBodyJson.AddPair('size', LSize);

    // dall-e-2 no acepta quality
    if (LModel <> 'dall-e-2') then
      LBodyJson.AddPair('quality', LQuality);

    // Passthrough de los parámetros exclusivos de la familia gpt-image
    // (background, output_format, output_compression, moderation). Sirve
    // sobre todo para gpt-image-2.5-flare/sunburst, que sí devuelven fondo
    // transparente con canal alpha real -> requiere output_format png/webp.
    if LModel.StartsWith('gpt-image') or LModel.StartsWith('chatgpt-image') then
    begin
      LValue := ImageParams.Params.Values['background'];
      if LValue <> '' then
        LBodyJson.AddPair('background', LValue);

      LValue := ImageParams.Params.Values['output_format'];
      if LValue <> '' then
        LBodyJson.AddPair('output_format', LValue);

      LValue := ImageParams.Params.Values['output_compression'];
      if LValue <> '' then
        LBodyJson.AddPair('output_compression', TJSONNumber.Create(StrToIntDef(LValue, 100)));

      LValue := ImageParams.Params.Values['moderation'];
      if LValue <> '' then
        LBodyJson.AddPair('moderation', LValue);
    end;

    if not User.IsEmpty then
      LBodyJson.AddPair('user', User);

    LBodyStream := TStringStream.Create(LBodyJson.ToJSON, TEncoding.UTF8);
    LResponseStream := TStringStream.Create('', TEncoding.UTF8);

    LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];
    FClient.ContentType := 'application/json';

{$IFDEF APIDEBUG}
    LBodyStream.SaveToFile('c:\temp\openai_image_request.json');
    LBodyStream.Position := 0;
{$ENDIF}

    LResponse := FClient.Post(LUrl, LBodyStream, LResponseStream, LHeaders);

    if LResponse.StatusCode = 200 then
    begin
      LResponseJson := TJSonObject.ParseJSONValue(LResponseStream.DataString) as TJSonObject;
      if LResponseJson = nil then
        raise Exception.Create(AiStr('chat.image_parse_error'));

      if LResponseJson.TryGetValue<TJSonArray>('data', LDataArray) and (LDataArray.Count > 0) then
      begin
        for var LItem in LDataArray do
        begin
          if not (LItem is TJSonObject) then Continue;
          LImageObject := LItem as TJSonObject;

          LRevisedPrompt := '';
          LImageObject.TryGetValue<string>('revised_prompt', LRevisedPrompt);
          FLastContent := IfThen(LRevisedPrompt <> '', LRevisedPrompt, AskMsg.Prompt);

          LBase64Data := '';
          LImageObject.TryGetValue<string>('b64_json', LBase64Data);
          if LBase64Data <> '' then
          begin
            LNewImageFile := TAiMediaFile.Create;
            try
              LNewImageFile.LoadFromBase64('generated_image.png', LBase64Data);
              LNewImageFile.Transcription := LRevisedPrompt;
              ResMsg.MediaFiles.Add(LNewImageFile);
            except
              LNewImageFile.Free;
              raise;
            end;
          end
          else
          begin
            // Sin response_format la API puede responder con 'url' (endpoints
            // OpenAI-compatible / dall-e legado): descargar la imagen
            var LImgUrl := '';
            LImageObject.TryGetValue<string>('url', LImgUrl);
            if LImgUrl <> '' then
            begin
              LNewImageFile := TAiMediaFile.Create;
              try
                LNewImageFile.LoadFromUrl(LImgUrl);
                LNewImageFile.Transcription := LRevisedPrompt;
                ResMsg.MediaFiles.Add(LNewImageFile);
              except
                LNewImageFile.Free;
                raise;
              end;
            end;
          end;
        end;

        ResMsg.Prompt := FLastContent;
        DoStateChange(acsFinished, AiStr('state.done'));
        if Assigned(FOnReceiveDataEnd) then
          FOnReceiveDataEnd(Self, ResMsg, nil, 'model', '');
      end
      else
      begin
        FLastError := LModel + ': respuesta OK pero sin datos de imagen.';
        DoError(FLastError, nil);
      end;
    end
    else
    begin
      LErrorMsg := LResponseStream.DataString;
      FLastError := Format('Error %d en generación de imagen: %s', [LResponse.StatusCode, LErrorMsg]);
      DoError(FLastError, nil);
    end;
  finally
    FClient.Asynchronous := OldAsync;
    LBodyJson.Free;
    LBodyStream.Free;
    LResponseStream.Free;
    LResponseJson.Free;
    FBusy := False;
  end;
end;

function TAiOpenChat.InternalRunNativeTranscription(aMediaFile: TAiMediaFile; ResMsg, AskMsg: TAiChatMessage): String;
var
  Body: TMultipartFormData;
  Client: TNetHTTPClient;
  Headers: TNetHeaders;
  sUrl: String;
  Res: IHTTPResponse;
  LResponseStream: TMemoryStream;
  LTempStream: TMemoryStream;
  LResponseObj: TJSonObject;
  Granularities: TStringList; // Para procesar las granularidades
  I: Integer;
  LModel: String;
begin
  Result := '';
  if not Assigned(aMediaFile) or (aMediaFile.Content.Size = 0) then
    raise Exception.Create(AiStr('core.audio_required'));

  sUrl := Url + 'audio/transcriptions';

  LModel := MediaModel(['transcribe', 'whisper'], 'gpt-transcribe');   // a chat model is not an STT model

  Client := TNetHTTPClient.Create(Nil);
{$IF CompilerVersion >= 34}
  Client.SynchronizeEvents := False;
{$ENDIF}
  LResponseStream := TMemoryStream.Create;
  Body := TMultipartFormData.Create;
  Granularities := TStringList.Create;

  LTempStream := TMemoryStream.Create;
  try
    Headers := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];

    // Crear un stream temporal para pasarlo al formulario multipart
    aMediaFile.Content.Position := 0;
    LTempStream.LoadFromStream(aMediaFile.Content);
    LTempStream.Position := 0;

    // --- 1. CONSTRUCCI?N DEL BODY MULTIPART CON PAR?METROS GEN?RICOS ---
{$IF CompilerVersion >= 36}
    Body.AddStream('file', LTempStream, False, aMediaFile.FileName, aMediaFile.MimeType);
{$ELSE}
    Body.AddStream('file', LTempStream, aMediaFile.FileName, aMediaFile.MimeType);
{$ENDIF}
    Body.AddField('model', LModel); // Default seguro

    if not AskMsg.Prompt.IsEmpty then
      Body.AddField('prompt', AskMsg.Prompt);

    // Formato de respuesta (gen?rico, como string)
    if not TranscriptionParams.ResponseFormat.IsEmpty then
      Body.AddField('response_format', TranscriptionParams.ResponseFormat)
    else
      Body.AddField('response_format', 'json'); // Default a JSON si no se especifica

    // Par?metros opcionales
    if not TranscriptionParams.Language.IsEmpty then
      Body.AddField('language', TranscriptionParams.Language);

    // Usamos la propiedad de Temperatura existente en el componente
    if Self.Temperature > 0 then
      Body.AddField('temperature', FormatFloat('0.0', Self.Temperature));

    // Timestamps Granularities (procesamos la cadena)
    if not TranscriptionParams.TimestampGranularities.IsEmpty then
    begin
      // Dividimos la cadena por comas
      Granularities.CommaText := TranscriptionParams.TimestampGranularities;
      for I := 0 to Granularities.Count - 1 do
      begin
        // A?adimos cada granularidad como un campo separado con '[]'
        Body.AddField('timestamp_granularities[]', Trim(Granularities[I]));
      end;
    end;

    // TODO: Async transcription no implementado. Solo modo sincrono.

    // --- 2. EJECUCIÓN DE LA PETICIÓN POST ---
    begin

      Res := Client.Post(sUrl, Body, LResponseStream, Headers);

      if Res.StatusCode = 200 then
      begin

        LResponseObj := TJSonObject.ParseJSONValue(Res.ContentAsString) as TJSonObject;

        If Not Assigned(LResponseObj) then
        Begin
          LResponseObj := TJSonObject.Create(TJSonPair.Create('text', Res.ContentAsString));
        End;

        try
          // Aqu? llamas al procedimiento de parseo de transcripciones
          ParseJsonTranscript(LResponseObj, ResMsg, aMediaFile);
        finally
          LResponseObj.Free;
        end;

        Result := ResMsg.Prompt;
      end
      else
      begin
        Raise Exception.CreateFmt(AiStr('chat.transcription_error'), [Res.StatusCode, Res.ContentAsString]);
      end;
    end;

  finally
    Body.Free;
    Client.Free;
    LResponseStream.Free;
    LTempStream.Free;
  end;

end;

procedure TAiOpenChat.NewChat;
begin
  // TODO: DeleteAllUploadedFiles desactivado — OpenAI no persiste archivos entre sesiones
  FResponseId := ''; // Inicia una nueva conversación
  FLastEffortSent := tlDefault; // el effort no se hereda de la conversacion anterior
  FStreamTextMsg := nil;       // el historial se vacia en inherited
  inherited;
end;

// LogDebug('--OnInternalReceiveData--');
// LogDebug(FResponse.DataString);

procedure TAiOpenChat.OnInternalReceiveData(const Sender: TObject; AContentLength, AReadCount: Int64; var AAbort: Boolean);
var
  Line, DataStr, EventType: string;
  JsonEvent, JItem, JResp, JUsage, JInputDetails, JUsageDetails: TJSonObject;
  P, OutputIndex: Integer;
  DeltaVal, ItemId, CallId, FuncName: string;
  BufferTool: TJSonObject;
  JContentArr, JAnnotations: TJSonArray;
  JContentPart, JAnno: TJSonObject;
  WebItem: TAiWebSearchItem;
  CurrentMsg, NewStreamMsg: TAiChatMessage;
  TokenCount: Int64;
  BytesBuffer: TBytes;
  SS: TStringStream;
begin
  if not FClient.Asynchronous then
    Exit;

  LogDebug('--OnInternalReceiveData--');
  // ISSUE #124: el log no debe abortar el stream si el chunk termina en un
  // caracter UTF-8 incompleto (ver acumulacion protegida mas abajo).
  try
    LogDebug(FResponse.DataString);
  except
    on EEncodingError do
      LogDebug('[chunk UTF-8 parcial - log omitido]');
  end;

  AAbort := FAbort;
  if FAbort then
  begin
    FBusy := False;
    FPendingToolRun := False;
    FTmpToolCallBuffer.Clear;
    DoStateChange(acsAborted, AiStr('state.aborted'));
    if Assigned(FOnReceiveDataEnd) then
      FOnReceiveDataEnd(Self, nil, nil, 'system', 'abort');
    Exit;
  end;

  // ---------------------------------------------------------------------------
  // 1. Acumulaci?n Robusta (UTF-8)
  // ---------------------------------------------------------------------------
  // ISSUE #124: decodificar ANTES de limpiar. Si el chunk termina en un caracter
  // UTF-8 incompleto, GetString/DataString lanzan EEncodingError: se sale sin hacer
  // Clear, los bytes quedan en FResponse y el proximo chunk completa el caracter.
  try
    if FResponse is TStringStream then
    begin
      SS := TStringStream(FResponse);
      if SS.Size > 0 then
      begin
        SetLength(BytesBuffer, SS.Size);
        SS.Position := 0;
        SS.Read(BytesBuffer, 0, SS.Size);
        FTmpResponseText := FTmpResponseText + TEncoding.UTF8.GetString(BytesBuffer);
      end;
    end
    else
      FTmpResponseText := FTmpResponseText + FResponse.DataString;
  except
    on EEncodingError do
      Exit;
  end;

  FResponse.Clear;

  // ---------------------------------------------------------------------------
  // 2. Procesar l?neas completas (Protocolo SSE)
  // ---------------------------------------------------------------------------
  while Pos(#10, FTmpResponseText) > 0 do
  begin
    P := Pos(#10, FTmpResponseText);
    Line := Copy(FTmpResponseText, 1, P - 1);
    Delete(FTmpResponseText, 1, P);

    // Quitar CR (#13) final si existe
    if (Line <> '') and (Line[Length(Line)] = #13) then
      Delete(Line, Length(Line), 1);

    if (Line = '') or Line.StartsWith('event:') or Line.StartsWith(':') then
      Continue;

    if Line.StartsWith('data:') then
    begin
      DataStr := Copy(Line, 6, Length(Line));
      if (DataStr <> '') and (DataStr[1] = ' ') then
        Delete(DataStr, 1, 1);

      if (DataStr = '[DONE]') then
        Continue;

      JsonEvent := TJSonObject.ParseJSONValue(DataStr) as TJSonObject;
      if not Assigned(JsonEvent) then
        Continue;

      try
        if not JsonEvent.TryGetValue<string>('type', EventType) then
          Continue;

        // ---------------------------------------------------------------------
        // A) METADATOS INICIALES Y CREACI?N DE MENSAJE
        // ---------------------------------------------------------------------
        if EventType = 'response.created' then
        begin
          if JsonEvent.TryGetValue<TJSonObject>('response', JResp) then
            if JResp.TryGetValue<string>('id', ItemId) then
              FResponseId := ItemId;

          // --- FIX IMPORTANTE: Creaci?n autom?tica del mensaje de respuesta ---
          // Verificamos si el ?ltimo mensaje es del usuario (con imagen) o ya est? completo.
          // Si es as?, creamos uno nuevo para el Asistente para no sobrescribir el input.
          var
          LastM := GetLastMessage;

          if (LastM = nil) or (LastM.Role <> 'assistant') then // or (LastM.Status = 'completed') then
          begin
            NewStreamMsg := TAiChatMessage.Create('', 'assistant');
            NewStreamMsg.Id := FMessages.Count + 1;
            NewStreamMsg.PreviousResponseId := FResponseId;
            FMessages.Add(NewStreamMsg);
            // Ahora GetLastMessage apuntar? a este nuevo mensaje limpio
            FStreamTextMsg := NewStreamMsg;
          end
          else
            FStreamTextMsg := LastM;
          // ------------------------------------------------------------------

          FRecursionNeeded := False;
          DoStateChange(acsCreated, AiFmt('state.response_id', [FResponseId]));
        end

        // ---------------------------------------------------------------------
        // B) TEXTO DEL ASISTENTE (STREAMING)
        // ---------------------------------------------------------------------
        else if EventType = 'response.output_text.delta' then
        begin
          if JsonEvent.TryGetValue<string>('delta', DeltaVal) then
          begin
            // Normalizar saltos de l?nea para UI (LF -> CRLF en Windows)
            DeltaVal := AdjustLineBreaks(DeltaVal, tlbsCRLF);

            FLastContent := FLastContent + DeltaVal;
            if Assigned(FOnReceiveDataEvent) then
              FOnReceiveDataEvent(Self, nil, JsonEvent, 'assistant', DeltaVal);
          end;
        end

        // ---------------------------------------------------------------------
        // C) TOOLS & THINKING (DETECCION)
        // ---------------------------------------------------------------------
        else if EventType = 'response.output_item.added' then
        begin
          if JsonEvent.TryGetValue<Integer>('output_index', OutputIndex) and JsonEvent.TryGetValue<TJSonObject>('item', JItem) then
          begin
            var
            ItemType := JItem.GetValue<string>('type');

            if ItemType = 'function_call' then
            begin
              DoStateChange(acsToolCalling, AiStr('state.tool_call_detected'));
              BufferTool := TJSonObject.Create;
              if JItem.TryGetValue<string>('id', ItemId) then
                BufferTool.AddPair('id', ItemId);
              if JItem.TryGetValue<string>('call_id', CallId) then
                BufferTool.AddPair('call_id', CallId);
              if JItem.TryGetValue<string>('name', FuncName) then
              begin
                BufferTool.AddPair('name', FuncName);
                BufferTool.AddPair('arguments', '');
              end;
              // La marca async viaja en el item, no en los deltas: hay que
              // guardarla ya, porque al cerrar el item se lee del buffer.
              if JItem.GetValue<Boolean>('async', False) then
                BufferTool.AddPair('async', TJSONBool.Create(True));
              FTmpToolCallBuffer.AddOrSetValue(OutputIndex, BufferTool);
            end
            else if ItemType = 'reasoning' then
              DoStateChange(acsReasoning, AiStr('state.thinking'));
          end;
        end

        // ---------------------------------------------------------------------
        // D) TOOL ARGUMENTS (ACUMULACI?N)
        // ---------------------------------------------------------------------
        else if EventType = 'response.function_call_arguments.delta' then
        begin
          if JsonEvent.TryGetValue<Integer>('output_index', OutputIndex) and JsonEvent.TryGetValue<string>('delta', DeltaVal) then
          begin
            if FTmpToolCallBuffer.TryGetValue(OutputIndex, BufferTool) then
            begin
              var
              OldArgs := BufferTool.GetValue<string>('arguments');
              BufferTool.RemovePair('arguments');
              BufferTool.AddPair('arguments', OldArgs + DeltaVal);
            end;
          end;
        end

        // ---------------------------------------------------------------------
        // E) ITEM DONE (EJECUCI?N DE TOOLS / IM?GENES / CITAS)
        // ---------------------------------------------------------------------
        else if EventType = 'response.output_item.done' then
        begin
          if JsonEvent.TryGetValue<Integer>('output_index', OutputIndex) and JsonEvent.TryGetValue<TJSonObject>('item', JItem) then
          begin
            var
            ItemType := JItem.GetValue<string>('type');

            // 1. Function Call
            if (ItemType = 'function_call') and FTmpToolCallBuffer.TryGetValue(OutputIndex, BufferTool) then
            begin
              var
              ToolName := BufferTool.GetValue<string>('name');
              DoStateChange(acsToolExecuting, AiFmt('state.executing', [ToolName]));
              var
              ToolCall := TAiToolsFunction.Create;
              ToolCall.Id := BufferTool.GetValue<string>('call_id');
              ToolCall.Name := ToolName;
              ToolCall.Arguments := BufferTool.GetValue<string>('arguments');
              ToolCall.IsAsync := BufferTool.GetValue<Boolean>('async', False)
                                  or JItem.GetValue<Boolean>('async', False);
              FTmpToolCallBuffer.Remove(OutputIndex); // doOwnsValues libera BufferTool automáticamente

              // Paridad con la via sincrona (ParseChat): pasar ResMsg/AskMsg al
              // handler. ResMsg = mensaje assistant en construccion (creado en
              // response.created); AskMsg = ultimo mensaje del usuario. Sin esto
              // ToolCall.ResMsg llegaba nil en modo streaming.
              ToolCall.ResMsg := GetLastMessage;
              for var LIdx := FMessages.Count - 1 downto 0 do
                if FMessages[LIdx].Role = 'user' then
                begin
                  ToolCall.AskMsg := FMessages[LIdx];
                  Break;
                end;

              // Telemetria: en streaming esto corre en el hilo HTTP, donde el span del
              // turno no esta activo; se hereda para que 'execute_tool' cuelgue del chat
              var LCtx := AiTraceContextEnter(AiSpanTraceParent(FRunSpan));
              try
                DoCallFunction(ToolCall);
              finally
                AiTraceContextLeave(LCtx);
              end;

              var
              NewMsg := TAiChatMessage.Create(ToolCall.Response, 'tool');
              NewMsg.ToolCallId := ToolCall.Id;
              NewMsg.FunctionName := ToolCall.Name;
              NewMsg.PreviousResponseId := FResponseId;
              for var LMF in ToolCall.MediaFiles do
                NewMsg.AddMediaFile(LMF);
              ToolCall.MediaFiles.OwnsObjects := False;
              NewMsg.Id := FMessages.Count + 1;
              FMessages.Add(NewMsg);
              FRecursionNeeded := True;
              ToolCall.Free;
            end

            // 2. Shell Call
            else if (ItemType = 'shell_call') then
            begin
              if JItem.TryGetValue<String>('call_id', CallId) then
              begin
                var
                  JAction: TJSonObject;
                if JItem.TryGetValue<TJSonObject>('action', JAction) then
                begin
                  if Assigned(ChatTools.ShellTool) then
                  begin
                    var
                    HistoryItem := TJSonObject.Create;
                    try
                      HistoryItem.AddPair('type', 'shell_call');
                      HistoryItem.AddPair('call_id', CallId);
                      HistoryItem.AddPair('action', TJSonObject.ParseJSONValue(JAction.ToString) as TJSONValue);
                      var
                      CallMsg := TAiChatMessage.Create(HistoryItem.ToString, 'assistant');
                      CallMsg.ToolCallId := CallId;
                      CallMsg.PreviousResponseId := FResponseId;
                      CallMsg.Id := FMessages.Count + 1;
                      FMessages.Add(CallMsg);
                    finally
                      HistoryItem.Free;
                    end;

                    var
                    ShellOutput := ChatTools.ShellTool.Execute(CallId, JAction);
                    var
                    ResultMsg := TAiChatMessage.Create(ShellOutput, 'tool');
                    ResultMsg.ToolCallId := CallId;
                    ResultMsg.PreviousResponseId := FResponseId;
                    ResultMsg.Id := FMessages.Count + 1;
                    FMessages.Add(ResultMsg);
                    FRecursionNeeded := True;
                  end;
                end;
              end;
            end

            // 2a. Apply Patch (editor de archivos): paridad con el camino sincrono
            // (ParseChat). En streaming el item llegaba y no se ejecutaba, el turno
            // quedaba sin apply_patch_call_output y la siguiente peticion fallaba con
            // "No tool output found for apply patch call" (oct 24/2026, app del
            // capitulo 12 del libro). Mismo contrato: OnApplyPatch primero y, si
            // no, ChatTools.TextEditorTool; create_file en V4A va a 'create'.
            else if (ItemType = 'apply_patch_call') then
            begin
              if JItem.TryGetValue<String>('call_id', CallId) then
              begin
                var
                LPatchType := '';
                var
                LPatchPath := '';
                var
                LPatchDiff := '';
                var
                  JPatchOp: TJSonObject;
                if JItem.TryGetValue<TJSonObject>('operation', JPatchOp) then
                begin
                  JPatchOp.TryGetValue<string>('type', LPatchType);
                  JPatchOp.TryGetValue<string>('path', LPatchPath);
                  JPatchOp.TryGetValue<string>('diff', LPatchDiff);
                end;
                var
                LPatchStatus := 'failed';
                var
                LPatchOutput := '';
                var
                LPatchHandled := False;
                if Assigned(FOnApplyPatch) then
                begin
                  try
                    FOnApplyPatch(Self, LPatchType, LPatchPath, LPatchDiff, CallId, LPatchStatus, LPatchOutput);
                  except
                    on E: Exception do
                    begin
                      LPatchStatus := 'failed';
                      LPatchOutput := 'Exception in OnApplyPatch: ' + E.Message;
                    end;
                  end;
                  LPatchHandled := True;
                end;
                if (not LPatchHandled) and Assigned(ChatTools.TextEditorTool) then
                begin
                  var
                  JPatchCmd := TJSonObject.Create;
                  try
                    if LPatchType = 'delete_file' then
                    begin
                      JPatchCmd.AddPair('command', 'delete');
                      JPatchCmd.AddPair('path', LPatchPath);
                    end
                    else if LPatchType = 'create_file' then
                    begin
                      JPatchCmd.AddPair('command', 'create');
                      JPatchCmd.AddPair('path', LPatchPath);
                      JPatchCmd.AddPair('file_text', V4ACreateFileText(LPatchDiff));
                    end
                    else
                    begin
                      JPatchCmd.AddPair('command', 'apply_diff');
                      JPatchCmd.AddPair('path', LPatchPath);
                      JPatchCmd.AddPair('diff_text', LPatchDiff);
                    end;
                    var
                    LPatchRes := ChatTools.TextEditorTool.Execute(JPatchCmd.ToString);
                    if LPatchRes.StartsWith('Error') then
                      LPatchStatus := 'failed'
                    else
                      LPatchStatus := 'completed';
                    LPatchOutput := LPatchRes;
                  finally
                    JPatchCmd.Free;
                  end;
                end;
                var
                JPatchOut := TJSonObject.Create;
                try
                  JPatchOut.AddPair('type', 'apply_patch_call_output');
                  JPatchOut.AddPair('call_id', CallId);
                  JPatchOut.AddPair('status', LPatchStatus);
                  if LPatchOutput <> '' then
                    JPatchOut.AddPair('output', LPatchOutput);
                  var
                  LPatchMsg := TAiChatMessage.Create(JPatchOut.ToString, 'tool');
                  LPatchMsg.ToolCallId := CallId;
                  LPatchMsg.PreviousResponseId := FResponseId;
                  LPatchMsg.Id := FMessages.Count + 1;
                  FMessages.Add(LPatchMsg);
                finally
                  JPatchOut.Free;
                end;
                FRecursionNeeded := True;
              end;
            end

            // 2b. Computer Call (control de pantalla)
            // Mismo contrato que en el camino sincrono: un computer_call trae un
            // ARRAY 'actions' que se ejecuta en orden, y se responde con UN unico
            // computer_call_output con el screenshot final.
            else if (ItemType = 'computer_call') then
            begin
              if JItem.TryGetValue<String>('call_id', CallId) then
              begin
                // Historial: el call crudo como mensaje del assistant
                var
                CUCallMsg := TAiChatMessage.Create(JItem.ToString, 'assistant');
                CUCallMsg.ToolCallId := CallId;
                CUCallMsg.PreviousResponseId := FResponseId;
                CUCallMsg.Id := FMessages.Count + 1;
                FMessages.Add(CUCallMsg);

                var
                  LShotS: TAiMediaFile;
                var
                  LDelegatedS: Boolean;
                LShotS := nil;
                // Lote delegado: no se ejecuta en este proceso (ver el detalle
                // del contrato en el camino sincrono).
                LDelegatedS := False;
                try
                  var
                    JActionsS: TJSonArray;
                  if not Assigned(ChatTools.ComputerUseTool) then
                  begin
                    // Ver el camino sincrono: sin componente no hay ejecutor ni
                    // captura, y tampoco punto de intercepcion.
                    LDelegatedS := True;
                    FLastError := 'computer_call ' + CallId +
                      ': cap_ComputerUse esta activo pero ChatTools.ComputerUseTool '
                      + 'no esta asignado. El turno se corta sin responder al modelo.';
                    DoError(FLastError, nil);
                  end
                  else if not JItem.TryGetValue<TJSonArray>('actions', JActionsS) then
                  begin
                    LDelegatedS := True;
                    FLastError := 'computer_call ' + CallId +
                      ': el item no trae el array "actions" esperado.';
                    DoError(FLastError, nil);
                  end
                  else
                  begin
                    for var Ai := 0 to JActionsS.Count - 1 do
                    begin
                      var
                      JActS := JActionsS.Items[Ai] as TJSonObject;
                      var
                      LCUS := TAiToolsFunction.Create;
                      try
                        LCUS.Id := CallId;
                        LCUS.Name := JActS.GetValue<string>('type', '');
                        LCUS.Arguments := JActS.ToJSON;
                        ChatTools.ComputerUseTool.TranslateOpenAIToolCall(LCUS);

                        if Assigned(FOnCallToolFunction) then
                          FOnCallToolFunction(Self, LCUS);

                        // Si el interceptor lleno Response, el lote ENTERO se
                        // da por delegado: un computer_call tiene un unico
                        // output y no se puede repartir entre dos ejecutores.
                        if LCUS.Response <> '' then
                        begin
                          LDelegatedS := True;
                          Break;
                        end;

                        // Solo se conserva la foto de la ULTIMA accion del lote.
                        FreeAndNil(LShotS);
                        ChatTools.ComputerUseTool.ProcessToolCall(LCUS, LShotS);
                      finally
                        LCUS.Free;
                      end;
                    end;

                    // El output exige imagen (uno de image_url o file_id): si el
                    // lote no dejo ninguna, se fuerza una captura.
                    if (not LDelegatedS) and (not Assigned(LShotS)) then
                    begin
                      var
                      LSnapS := TAiToolsFunction.Create;
                      try
                        LSnapS.Id := CallId;
                        LSnapS.Name := 'screenshot';
                        LSnapS.Arguments := '{}';
                        ChatTools.ComputerUseTool.ProcessToolCall(LSnapS, LShotS);
                      finally
                        LSnapS.Free;
                      end;
                    end;
                  end;

                  // Si el lote se delego no se emite output ni se pide
                  // recursion: no hay nada que devolverle al modelo todavia.
                  if (not LDelegatedS) and (not Assigned(LShotS)) then
                  begin
                    // Ver el camino sincrono: un computer_call_output sin
                    // imagen es un 400 seguro, mejor cortar el turno.
                    FLastError := 'computer_call ' + CallId +
                      ': no se pudo capturar la pantalla. Revise OnExecuteAction '
                      + 'y OnRequestScreenshot del TAiComputerUseTool.';
                    DoError(FLastError, nil);
                  end
                  else if not LDelegatedS then
                  begin
                    var
                    JCUOutS := TJSonObject.Create;
                    try
                      JCUOutS.AddPair('type', 'computer_call_output');
                      JCUOutS.AddPair('call_id', CallId);
                      var
                      JShotS := TJSonObject.Create;
                      JShotS.AddPair('type', 'computer_screenshot');
                      if Assigned(LShotS) then
                        JShotS.AddPair('image_url', 'data:' + LShotS.MimeType + ';base64,' + LShotS.Base64);
                      JCUOutS.AddPair('output', JShotS);

                      var
                      CUResMsg := TAiChatMessage.Create(JCUOutS.ToString, 'tool');
                      CUResMsg.ToolCallId := CallId;
                      CUResMsg.PreviousResponseId := FResponseId;
                      CUResMsg.Id := FMessages.Count + 1;
                      FMessages.Add(CUResMsg);
                    finally
                      JCUOutS.Free;
                    end;

                    FRecursionNeeded := True;
                  end;
                finally
                  FreeAndNil(LShotS);
                end;
              end;
            end

            // 3. Image Generation
            else if (ItemType = 'image_generation_call') then
            begin
              var
              ImgBase64 := '';
              if not JItem.TryGetValue<string>('result', ImgBase64) then
                JItem.TryGetValue<string>('image', ImgBase64);
              if ImgBase64 <> '' then
              begin
                var
                ImgId := '';
                JItem.TryGetValue<string>('id', ImgId);
                if ImgId = '' then
                  ImgId := 'gen_' + IntToStr(TThread.GetTickCount);

                var
                ImgPrompt := '';
                JItem.TryGetValue<string>('revised_prompt', ImgPrompt);

                var
                GenImg := TAiMediaFile.Create;
                GenImg.LoadFromBase64(ImgId + '.png', ImgBase64);
                GenImg.Transcription := ImgPrompt;
                GenImg.IdFile := ImgId;

                var
                ImgMsg := TAiChatMessage.Create('', 'assistant');
                ImgMsg.Prompt := '[Image Generated] ' + ImgPrompt;
                ImgMsg.MediaFiles.Add(GenImg);
                ImgMsg.Id := FMessages.Count + 1;
                ImgMsg.PreviousResponseId := FResponseId;
                FMessages.Add(ImgMsg);

                if Assigned(FOnReceiveDataEnd) then
                  FOnReceiveDataEnd(Self, ImgMsg, JItem, 'assistant', ImgMsg.Prompt);
              end;
            end

            // 4. Message (Citas Web/Archivos)
            else if (ItemType = 'message') then
            begin
              CurrentMsg := GetLastMessage;
              if Assigned(CurrentMsg) and JItem.TryGetValue<TJSonArray>('content', JContentArr) then
              begin
                for var C := 0 to JContentArr.Count - 1 do
                begin
                  JContentPart := JContentArr.Items[C] as TJSonObject;
                  if JContentPart.TryGetValue<TJSonArray>('annotations', JAnnotations) then
                  begin
                    for var A := 0 to JAnnotations.Count - 1 do
                    begin
                      JAnno := JAnnotations.Items[A] as TJSonObject;
                      var
                      AnnoType := JAnno.GetValue<string>('type');

                      if AnnoType = 'url_citation' then
                      begin
                        if not Assigned(CurrentMsg.WebSearchResponse) then
                        begin
                          CurrentMsg.WebSearchResponse := TAiWebSearch.Create;
                          CurrentMsg.WebSearchResponse.&type := 'web_search_results';
                        end;
                        WebItem := TAiWebSearchItem.Create;
                        WebItem.&type := 'url_citation';
                        JAnno.TryGetValue<string>('url', WebItem.Url);
                        JAnno.TryGetValue<string>('title', WebItem.title);
                        CurrentMsg.WebSearchResponse.annotations.Add(WebItem);
                      end
                      else if AnnoType = 'container_file_citation' then
                      begin
                        var
                        GenFile := TAiMediaFile.Create;
                        if JAnno.TryGetValue<string>('file_id', ItemId) then
                          GenFile.IdFile := ItemId;
                        if JAnno.TryGetValue<string>('filename', FuncName) then
                          GenFile.FileName := FuncName;
                        if JAnno.TryGetValue<string>('container_id', CallId) then
                          GenFile.CloudState := CallId;
                        try
                          DownLoadFile(GenFile);
                        except
                          on E: Exception do
                            LogDebug('Error downloading container file (stream): ' + E.Message);
                        end;
                        CurrentMsg.MediaFiles.Add(GenFile);
                      end;
                    end;
                  end;
                end;
              end;
            end;
          end;
        end

        // ---------------------------------------------------------------------
        // F) FINALIZACI?N (METADATOS DE COSTOS, EXTRACTION Y RECURSI?N)
        // ---------------------------------------------------------------------
        // response.incomplete es el cierre de un stream TRUNCADO (max_output_tokens
        // o content filter): mismo payload que completed, con incomplete_details.
        // Hasta 2026-09-30 solo se atendia 'completed' y un stream truncado no
        // disparaba OnReceiveDataEnd: el consumidor esperaba hasta su timeout.
        else if (EventType = 'response.completed') or (EventType = 'response.incomplete') then
        begin
          if FRecursionNeeded then
          begin
            DoStateChange(acsConnecting, AiStr('state.sending_tool_results'));
            // ISSUE #100: diferir la continuación tool-calling a OnRequestCompletedEvent
            // (base) en lugar de hacer ForceQueue aquí, DENTRO del callback de recepción.
            // OnRequestCompletedEvent se ejecuta cuando la petición ya completó por completo
            // y su FSourceStream/FCurrentPostStream se liberó de forma segura, eliminando la
            // carrera entre el siguiente POST y el Seek final de THTTPClient.ExecuteHTTPInternal.
            FPendingToolRun := True;
          end
          else
          begin
            FBusy := False;
            var
            FinalMsg := GetLastMessage;
            if Assigned(FinalMsg) and JsonEvent.TryGetValue<TJSonObject>('response', JResp) then
            begin
              if JResp.TryGetValue<TJSonObject>('usage', JUsage) then
              begin
                var LSPrompt: Int64 := 0;
                var LSCompletion: Int64 := 0;
                var LSTotal: Int64 := 0;
                var LSCached: Int64 := 0;
                var LSCacheWrite: Int64 := 0;

                // Tokens normales (Usando los nombres de tu clase)
                if JUsage.TryGetValue<Int64>('total_tokens', TokenCount) then
                begin
                  FinalMsg.Total_tokens := TokenCount;
                  LSTotal := TokenCount;
                end;
                if JUsage.TryGetValue<Int64>('input_tokens', TokenCount) then
                begin
                  FinalMsg.Prompt_tokens := TokenCount;
                  LSPrompt := TokenCount;
                end;
                if JUsage.TryGetValue<Int64>('output_tokens', TokenCount) then
                begin
                  FinalMsg.Completion_tokens := TokenCount;
                  LSCompletion := TokenCount;
                end;

                // Tokens Cach?
                if JUsage.TryGetValue<TJSonObject>('input_tokens_details', JInputDetails) then
                begin
                  if JInputDetails.TryGetValue<Int64>('cached_tokens', TokenCount) then
                  begin
                    FinalMsg.cached_tokens := TokenCount;
                    LSCached := TokenCount;
                  end;
                  // Escritura de cache (GPT-5.6+). Ver el comentario largo en
                  // ParseChat: sin esto el gasto de escribir cache no se cobra.
                  if JInputDetails.TryGetValue<Int64>('cache_write_tokens', TokenCount) then
                  begin
                    FinalMsg.Cache_write_tokens := TokenCount;
                    LSCacheWrite := TokenCount;
                  end;
                end;

                // Disjuntos, igual que en ParseChat: 'input_tokens' de la
                // Responses API incluye los cacheados y los de escritura, y
                // quien factura suma los tres.
                if (LSCached + LSCacheWrite) > 0 then
                begin
                  if LSPrompt >= (LSCached + LSCacheWrite) then
                  begin
                    LSPrompt := LSPrompt - LSCached - LSCacheWrite;
                    FinalMsg.Prompt_tokens := LSPrompt;
                  end;
                end;

                // Tokens Reasoning
                if JUsage.TryGetValue<TJSonObject>('output_tokens_details', JUsageDetails) then
                  if JUsageDetails.TryGetValue<Int64>('reasoning_tokens', TokenCount) then
                    FinalMsg.Thinking_tokens := TokenCount;

                // Contadores del COMPONENTE, igual que en ParseChat: sin esto, en
                // streaming el consumo tambien llegaba en cero a quien lo lee.
                Self.Prompt_tokens := Self.Prompt_tokens + Integer(LSPrompt);
                Self.Completion_tokens := Self.Completion_tokens + Integer(LSCompletion);
                Self.Total_tokens := Self.Total_tokens + Integer(LSTotal);
                Self.Cached_tokens := Self.Cached_tokens + Integer(LSCached);
                Self.Cache_write_tokens := Self.Cache_write_tokens + Integer(LSCacheWrite);
              end;
              if JResp.TryGetValue<string>('model', DeltaVal) then
                FinalMsg.Model := DeltaVal;
              // Motivo del truncado, igual que en el modo sincrono (ParseChat).
              var JIncStream := JResp.GetValue('incomplete_details');
              if Assigned(JIncStream) and (JIncStream is TJSonObject) and
                 TJSonObject(JIncStream).TryGetValue<string>('reason', DeltaVal) then
                FinalMsg.FinishReason := DeltaVal;
            end;

            // --- Persistir el texto acumulado en el mensaje (antes solo viajaba
            // como parámetro del evento OnReceiveDataEnd, sin quedar en Prompt) ---
            // Se escribe en el mensaje de texto del stream, NO en el ultimo del
            // historial: si el turno termino con un computer_call delegado, ese
            // ultimo mensaje lleva el item crudo que el cliente necesita y
            // volcarle FLastContent (normalmente vacio) lo borraba.
            if Assigned(FStreamTextMsg) then
              FStreamTextMsg.Prompt := FLastContent
            else if Assigned(FinalMsg) then
              FinalMsg.Prompt := FLastContent;

            // --- Paridad con modo sincrono: consolidar en el mensaje final la
            // media que los handlers de function calling adjuntaron durante el
            // turno via ToolCall.ResMsg (mensajes assistant intermedios de las
            // rondas de tools). Sin esto, aMsg.MediaFiles llegaba vacio al
            // OnReceiveDataEnd en async. Es seguro: los mensajes assistant
            // serializan solo texto hacia la API (AddMessageToInput), asi que
            // mover la media no cambia los requests siguientes. La media de los
            // mensajes 'tool' NO se toca (esa si se reenvia al modelo). ---
            if Assigned(FinalMsg) then
            begin
              for var LI := FMessages.Count - 1 downto 0 do
              begin
                var LPrev := FMessages[LI];
                if LPrev.Role = 'user' then
                  Break; // inicio del turno actual
                if (LPrev = FinalMsg) or (LPrev.Role <> 'assistant') then
                  Continue;
                for var LJ := LPrev.MediaFiles.Count - 1 downto 0 do
                  FinalMsg.AddMediaFile(LPrev.MediaFiles.Extract(LPrev.MediaFiles[LJ]));
              end;
            end;

            // --- Extracci?n de c?digo a archivos (MarkdownCodeExtractor) ---
            If cap_ExtractCode in ModelConfig.SessionCaps then
            Begin
              Var
              Code := TMarkdownCodeExtractor.Create;
              Try
                Var
                CodeFiles := Code.ExtractCodeFiles(FLastContent);
                For var CodeFile in CodeFiles do
                Begin
                  Var
                  St := TStringStream.Create(CodeFile.Code);
                  Try
                    St.Position := 0;
                    var
                    MF := TAiMediaFile.Create;
                    MF.LoadFromStream('file.' + CodeFile.FileType, St);
                    if Assigned(FinalMsg) then
                      FinalMsg.MediaFiles.Add(MF);
                  Finally
                    St.Free;
                  End;
                End;
              Finally
                Code.Free;
              End;
            End;
            // --------------------------------------------------------------

            DoStateChange(acsFinished, AiStr('state.completed'));
            if Assigned(FOnReceiveDataEnd) then
              FOnReceiveDataEnd(Self, FinalMsg, nil, 'assistant', FLastContent);
          end;
        end

        // --- G) ERRORES ---
        // response.failed es el cierre de un turno FALLIDO (trae response.error);
        // 'error' es el fallo suelto del protocolo. Ambos deben terminar por la
        // via de error de verdad: DoStateChange(acsError) a secas NO dispara
        // OnError, asi que el consumidor no se enteraba y esperaba su timeout,
        // el mismo silencio que tenia response.incomplete.
        else if (EventType = 'error') or (EventType = 'response.failed') then
        begin
          FBusy := False;
          var LErrMsg := '';
          if (EventType = 'response.failed') and
             JsonEvent.TryGetValue<TJSonObject>('response', JResp) then
          begin
            var JErrV := JResp.GetValue('error');
            if Assigned(JErrV) and (JErrV is TJSonObject) then
              TJSonObject(JErrV).TryGetValue<string>('message', LErrMsg);
          end;
          if LErrMsg = '' then
            LErrMsg := JsonEvent.ToString;
          DoError(LErrMsg, nil);
        end;

      finally
        JsonEvent.Free;
      end;
    end;
  end;
end;

Initialization

TAiChatFactory.Instance.RegisterDriver(TAiOpenChat);

end.
