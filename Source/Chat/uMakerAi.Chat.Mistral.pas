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


{
  -----------------------------------------------------------------------------
  TODO: Implementar Funcionalidad de Anotaciones de OCR de Mistral
  -----------------------------------------------------------------------------
  https://docs.mistral.ai/capabilities/OCR/annotations/

  Referencia API: https://docs.mistral.ai/api/#operation/ocr_api_routes_ocr_post

  CONTEXTO:
  La API de OCR de Mistral, adem?s de extraer texto plano (Markdown), permite
  realizar "anotaciones". Esto significa que puede analizar el documento y

  extraer informaci?n estructurada en un formato JSON definido por el usuario.
  Es una funcionalidad de "Inteligencia Documental".

  Existen dos tipos de anotaciones que pueden usarse por separado o en conjunto:

  1. DOCUMENT ANNOTATION (`document_annotation_format`):
  - PROPOSITO: Extraer informaci?n global del documento completo (o de un
  subconjunto de p?ginas).
  - EJEMPLOS: "Clasifica el documento (factura, contrato)", "Extrae el
  nombre de la empresa y el a?o del informe", "Lista los t?tulos de los
  cap?tulos".
  - LIMITACI?N: Funciona solo en las primeras 8 p?ginas del documento.

  2. BBOX ANNOTATION (`bbox_annotation_format`):
  - PROPOSITO: Analizar individualmente cada elemento visual (im?genes,
  gr?ficos, tablas visuales) que el OCR detecta en "cajas delimitadoras"
  (Bounding Boxes o BBoxes).
  - EJEMPLOS: "Para cada gr?fico, descr?belo", "Convierte cada tabla visual
  a formato de datos", "Identifica si la imagen es un logo o una foto".
  - LIMITACI?N: Sin l?mite de p?ginas (aplica a todo el documento).

  ---------------------------------
  PLAN DE IMPLEMENTACI?N:
  ---------------------------------

  1. A?ADIR NUEVAS PROPIEDADES EN `TAiMistralChat`:
  - Se necesitan propiedades para que el usuario pueda definir los esquemas JSON
  y los par?metros de la anotaci?n.

  property OcrDocumentAnnotationSchema: TStrings; // Almacena el schema JSON para la anotaci?n del documento.
  property OcrBboxAnnotationSchema: TStrings;   // Almacena el schema JSON para la anotaci?n de BBoxes.
  property OcrAnnotationPages: string;          // String con n?meros de p?gina separados por coma (ej: "0,1,2")
  // para `document_annotation`. Si est? vac?o, se aplica a todo
  // (respetando el l?mite de 8 p?ginas de la API).

  2. MODIFICAR `InternalRunOcr`:
  - Dentro de esta funci?n, antes de construir el TJSONObject de la petici?n:
  a. Comprobar si `OcrDocumentAnnotationSchema` tiene contenido. Si es as?,
  construir el objeto `document_annotation_format` completo (incluyendo
  "type": "json_schema" y el "json_schema" anidado) y a?adirlo al
  JSON principal.
  b. Hacer lo mismo para `OcrBboxAnnotationSchema`.
  c. Si `OcrAnnotationPages` no est? vac?o, parsear el string y crear un
  TJSONArray de enteros para el par?metro `pages` de la petici?n.

  3. MODIFICAR `ParseOcrResponse`:
  - La respuesta de la API contendr?, adem?s del array `pages` con el
  contenido Markdown, nuevos campos con las anotaciones.
  - Se debe buscar y parsear:
  * Un objeto `document_annotation` (si se solicit?).
  * Un array `bbox_annotations` dentro de cada elemento del array `pages`
  (si se solicit?).
  - La informaci?n extra?da debe guardarse en nuevas propiedades del
  objeto `TAiMediaFile` que se pasa a la funci?n.

  4. A?ADIR NUEVAS PROPIEDADES EN `TAiMediaFile`:
  - Para almacenar los resultados estructurados de las anotaciones.

  property DocumentAnnotation: string;     // Guarda el JSON resultante de la anotaci?n del documento.
  property BboxAnnotations: TStrings;    // Guarda una lista de JSONs, uno por cada anotaci?n de BBox.
  // O podr?a ser un TJSONArray directamente.

  -----------------------------------------------------------------------------
}

unit uMakerAi.Chat.Mistral;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  System.Threading, System.NetConsts,
  System.Variants, System.Net.Mime, System.IOUtils, System.Generics.Collections,
  System.NetEncoding,
  System.JSON, System.StrUtils, System.Net.URLClient, System.Net.HttpClient,
  System.Net.HttpClientComponent,
  REST.JSON, REST.Types, REST.Client,
{$IF CompilerVersion < 35}
  uJSONHelper,
{$ENDIF}
  uMakerAi.ParamsRegistry, uMakerAi.Chat, uMakerAi.Tools.Functions, uMakerAi.Core, uMakerAi.Chat.Messages;

{ TODO : Falta crear las siguientes funciones de Mistral }
/// -----------------------------------------------------------------------------
/// Falta crear las siguientes funciones
/// https://docs.mistral.ai/api/#operation/jobs_api_routes_fine_tuning_create_fine_tuning_job
/// Delete Model
/// GET List Fine Tuning Jobs
/// POST Create Fine Tuning Job
/// GET  Get Fine Tuning Job
/// POST Cancel Fine Tuning Job
/// -----------------------------------------------------------------------------

type

  TMistralFile = record
    Id: String;
    &Object: String;
    Size_Bytes: Int64;
    Created_At: Int64;
    Filename: String;
    Purpose: String;
  end;

  TAiMistralChat = Class(TAiChat)
  Private
    FOcrIncludeImages: Boolean;
    FOcrIncludeBlocks: Boolean;  // OCR 4 (jun 2026): bloques con bounding boxes
    FTtsVoice: string;           // Voxtral TTS: slug del catalogo /v1/audio/voices (OBLIGATORIO)
    FTtsFormat: string;          // mp3 | wav | pcm | flac | opus
    FDocumentImageLimit: integer;
    FDocumentPageLimit: integer;
    FOcrBboxAnnotationSchema: TStringList;
    FOcrDocumentAnnotationSchema: TStringList;
    FOcrAnnotationPages: string;
    FOcrPagesNumbers: string;
    procedure SetOcrIncludeImages(const Value: Boolean);
    procedure SetDocumentImageLimit(const Value: integer);
    procedure SetDocumentPageLimit(const Value: integer);
    procedure SetOcrAnnotationPages(const Value: string);
    procedure SetOcrBboxAnnotationSchema(const Value: TStringList);
    procedure SetOcrDocumentAnnotationSchema(const Value: TStringList);
    procedure SetOcrPagesNumbers(const Value: string);
  Protected
    Function InitChatCompletions: String; Override;
    Function InitChatCompletionsFim(aPrompt, aSuffix: String): String; Virtual; // Se introduce solo ac?
    Function ExtractToolCallFromJson(jChoices: TJSonArray): TAiToolsFunctions; Override;
    Procedure ParseChat(jObj: TJSonObject; ResMsg: TAiChatMessage); Override;
    // Formato magistral: delta.content como array tipado (type: "text" | "thinking")
    procedure ParseDeltaContentArray(AContentArr: TJSonArray; jObj: TJSonObject); Override;

    function InternalRunNativePDFDescription(aMediaFile: TAiMediaFile; ResMsg, AskMsg: TAiChatMessage): String; Override;
    function InternalRunNativeTranscription(aMediaFile: TAiMediaFile; ResMsg, AskMsg: TAiChatMessage): String; Override;
    function InternalRunCompletions(ResMsg, AskMsg: TAiChatMessage): String; Override;
    // Voxtral TTS (mar 2026): POST /v1/audio/speech con voxtral-mini-tts-2603
    function InternalRunNativeSpeechGeneration(ResMsg, AskMsg: TAiChatMessage): String; Override;

    // function InternalRunOcr(aMediaFile: TAiMediaFile): String;
    function ParseOcrResponse(jResponse: TJSONObject; ResMsg: TAiChatMessage): string;

    function RetrieveFileMetadata(aFileId: string): TMistralFile; virtual;
    function GetSignedUrl(aMediaFile: TAiMediaFile): string;
    function GetSignedUrlById(const aFileId: string): string;
  Public
    Constructor Create(Sender: TComponent); Override;
    // Function AddMessageFimAndRun(aPrompt, aSuffix: String): String; Virtual;
    class function GetDriverName: string; Override;
    class procedure RegisterDefaultParams(Params: TStrings); Override;
    class function CreateInstance(Sender: TComponent): TAiChat; Override;

    // funciones de manejo de archivos

    Function UploadFile(aMediaFile: TAiMediaFile): String; Override;
    Function DeleteFile(aMediaFile: TAiMediaFile): String; Override;
    function RetrieveFile(aFileId: string): TAiMediaFile; Override;
    Function UploadFileToCache(aMediaFile: TAiMediaFile; aTTL_Seconds: integer = 3600): String; Override;

  Published
    property OcrIncludeImages: Boolean read FOcrIncludeImages write SetOcrIncludeImages;
    // OCR 4 (jun 23/2026): cada pagina retorna un array 'blocks' con bounding
    // boxes a nivel de parrafo y etiquetas estructurales (title, table, code...)
    property OcrIncludeBlocks: Boolean read FOcrIncludeBlocks write FOcrIncludeBlocks default False;
    // Voxtral TTS: slug de voz del catalogo GET /v1/audio/voices (OBLIGATORIO
    // para el API; probadas: en_paul_neutral/happy/sad..., gb_oliver_neutral,
    // gb_jane_sarcasm). El modelo es multilingue con cualquier voz
    property TtsVoice: string read FTtsVoice write FTtsVoice;
    // Formato de salida del TTS: mp3 (default) | wav | pcm | flac | opus
    property TtsFormat: string read FTtsFormat write FTtsFormat;
    property DocumentImageLimit: integer read FDocumentImageLimit write SetDocumentImageLimit;
    property DocumentPageLimit: integer read FDocumentPageLimit write SetDocumentPageLimit;

    property OcrDocumentAnnotationSchema: TStringList read FOcrDocumentAnnotationSchema write SetOcrDocumentAnnotationSchema;
    property OcrBboxAnnotationSchema: TStringList read FOcrBboxAnnotationSchema write SetOcrBboxAnnotationSchema;
    property OcrAnnotationPages: string read FOcrAnnotationPages write SetOcrAnnotationPages;
    property OcrPagesNumbers: string read FOcrPagesNumbers write SetOcrPagesNumbers;

  End;

procedure Register;

implementation

uses
  uMakerAi.Localization;

Const
  GlAIUrl = 'https://api.mistral.ai/v1/';

procedure Register;
begin
  RegisterComponents('MakerAI', [TAiMistralChat]);
end;

{ TAiMistralChat }

class function TAiMistralChat.GetDriverName: string;
Begin
  Result := 'Mistral';
End;

function TAiMistralChat.GetSignedUrl(aMediaFile: TAiMediaFile): string;
var
  LResponse: IHTTPResponse;
  LUrl: string;
  LResponseObj: TJSONObject;
  LSignedUrl: string;
  LHeaders: TNetHeaders; // A?adido
begin
  Result := '';
  // MODIFICADO: Comprobar el campo correcto.
  if not Assigned(aMediaFile) or aMediaFile.IDFile.IsEmpty then
    raise Exception.Create(AiStr('chat.mistral.signed_url_id'));

  // MODIFICADO: Usar el campo correcto para construir la URL.
  LUrl := Url + 'files/' + aMediaFile.IDFile + '/url';
  LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)]; // A?adir el Header de autorizaci?n
  LResponse := FClient.Get(LUrl, nil, LHeaders); // A?adir el header a la petici?n

  if not Assigned(LResponse) then
    raise Exception.CreateFmt(AiStr('core.connection_failed'), [LUrl]);

  if LResponse.StatusCode = 200 then
  begin
    LResponseObj := TJSONObject.ParseJSONValue(LResponse.ContentAsString) as TJSONObject;
    try
      LSignedUrl := LResponseObj.GetValue<string>('url');
      Result := LSignedUrl;

      // Actualizar el objeto MediaFile con la URL temporal.
      aMediaFile.UrlMedia := LSignedUrl;
      aMediaFile.CloudState := 'url-signed';
    finally
      LResponseObj.Free;
    end;
  end
  else
  begin
    aMediaFile.CloudState := 'url-sign-failed';
    FLastError := LResponse.ContentAsString;
    DoError(AiFmt('chat.err.mistral_signed_url', [LResponse.StatusCode, FLastError]), nil);
  end;
end;

function TAiMistralChat.GetSignedUrlById(const aFileId: string): string;
var
  media: TAiMediaFile;
begin
  if aFileId.IsEmpty then
    Exit('');
  media := TAiMediaFile.Create;
  try
    media.IDFile := aFileId;
    Result := Self.GetSignedUrl(media);
  finally
    media.Free;
  end;
end;

class procedure TAiMistralChat.RegisterDefaultParams(Params: TStrings);
Begin
  Params.Clear;
  Params.Add('ApiKey=@MISTRAL_API_KEY');
  Params.Add('Model=mistral-small-latest');
  Params.Add('Max_Tokens=4096');
  Params.Add('URL=https://api.mistral.ai/v1/');
End;

function TAiMistralChat.RetrieveFile(aFileId: string): TAiMediaFile;
var
  LMetadata: TMistralFile;
  LContentStream: TMemoryStream;
  LResponse: IHTTPResponse;
  LUrl: string;
begin
  Result := nil; // Por defecto, devolvemos nil si algo falla.
  if aFileId.IsEmpty then
    raise Exception.Create(AiStr('chat.file_id_required'));

  // 1. Obtener los metadatos primero para saber el nombre del archivo y otros detalles.
  LMetadata := RetrieveFileMetadata(aFileId);
  if LMetadata.Id.IsEmpty then
  begin
    // El error ya fue reportado por RetrieveFileMetadata.
    Exit;
  end;

  // 2. Ahora, obtener el contenido del archivo.
  LUrl := Url + 'files/' + aFileId + '/content';
  LContentStream := TMemoryStream.Create;
  try
    // La respuesta de este endpoint es el contenido binario, no JSON.
    // Lo capturamos directamente en un TMemoryStream.
    LResponse := FClient.Get(LUrl, LContentStream);

    if LResponse.StatusCode = 200 then
    begin
      LContentStream.Position := 0;

      // Crear y poblar el objeto TAiMediaFile.
      Result := TAiMediaFile.Create;
      try
        Result.LoadFromStream(LMetadata.Filename, LContentStream);
        // Guardamos el ID de Mistral para futuras referencias.
        // Reutilizamos IdAudio como en otras partes del c?digo.
        Result.IDFile := aFileId;
      except
        // Si hay un error al crear o cargar, liberamos y devolvemos nil.
        FreeAndNil(Result);
        raise;
      end;
    end
    else
    begin
      // Si la descarga del contenido falla.
      LContentStream.Position := 0;
      Var
      LStringStream := TStringStream.Create('', TEncoding.UTF8);

      try
        LStringStream.CopyFrom(LContentStream, LContentStream.Size);
        FLastError := LStringStream.DataString;
      finally
        LStringStream.Free;
      end;
      DoError(AiFmt('chat.err.mistral_file_content', [LResponse.StatusCode, FLastError]), nil);
      // Result sigue siendo nil, que es lo que queremos devolver en caso de error.
    end;
  finally
    LContentStream.Free;
  end;
end;

function TAiMistralChat.RetrieveFileMetadata(aFileId: string): TMistralFile;
var
  LResponse: IHTTPResponse;
  LUrl: string;
  LFileObj: TJSONObject;
begin
  // Inicializa el resultado
  FillChar(Result, SizeOf(TMistralFile), 0);
  Result.Id := '';

  if aFileId.IsEmpty then
    raise Exception.Create(AiStr('chat.file_id_required_meta'));

  LUrl := Url + 'files/' + aFileId;
  LResponse := FClient.Get(LUrl);

  if not Assigned(LResponse) then
    raise Exception.CreateFmt(AiStr('core.connection_failed'), [LUrl]);

  if LResponse.StatusCode = 200 then
  begin
    LFileObj := TJSONObject.ParseJSONValue(LResponse.ContentAsString) as TJSONObject;
    try
      Result.Id := LFileObj.GetValue<string>('id');
      Result.&Object := LFileObj.GetValue<string>('object');
      Result.Size_Bytes := LFileObj.GetValue<Int64>('bytes');
      Result.Created_At := LFileObj.GetValue<Int64>('created_at');
      Result.Filename := LFileObj.GetValue<string>('filename');
      Result.Purpose := LFileObj.GetValue<string>('purpose');
    finally
      LFileObj.Free;
    end;
  end
  else
  begin
    FLastError := LResponse.ContentAsString;
    DoError(AiFmt('chat.err.mistral_file_meta', [LResponse.StatusCode, FLastError]), nil);
  end;
end;

procedure TAiMistralChat.SetDocumentImageLimit(const Value: integer);
begin
  FDocumentImageLimit := Value;
end;

procedure TAiMistralChat.SetDocumentPageLimit(const Value: integer);
begin
  FDocumentPageLimit := Value;
end;

procedure TAiMistralChat.SetOcrAnnotationPages(const Value: string);
begin
  FOcrAnnotationPages := Value;
end;

procedure TAiMistralChat.SetOcrBboxAnnotationSchema(const Value: TStringList);
begin
  FOcrBboxAnnotationSchema := Value;
end;

procedure TAiMistralChat.SetOcrDocumentAnnotationSchema(const Value: TStringList);
begin
  FOcrDocumentAnnotationSchema := Value;
end;

procedure TAiMistralChat.SetOcrIncludeImages(const Value: Boolean);
begin
  FOcrIncludeImages := Value;
end;

procedure TAiMistralChat.SetOcrPagesNumbers(const Value: string);
begin
  FOcrPagesNumbers := Value;
end;

function TAiMistralChat.UploadFile(aMediaFile: TAiMediaFile): String;
var
  LBody: TMultipartFormData;
  LTempStream: TMemoryStream;
  LResponseStream: TMemoryStream;
  LResponse: IHTTPResponse;
  LUrl: string;
  LResponseObj: TJSONObject;
  LHeaders: TNetHeaders;
begin
  Result := '';
  if not Assigned(aMediaFile) or (aMediaFile.Content.Size = 0) then
    raise Exception.Create(AiStr('chat.upload_media_required'));

  LUrl := Url + 'files';
  LBody := TMultipartFormData.Create;
  LTempStream := TMemoryStream.Create;
  LResponseStream := TMemoryStream.Create;
  try
    aMediaFile.Content.Position := 0;
    LTempStream.LoadFromStream(aMediaFile.Content);
    LTempStream.Position := 0;

    LBody.AddField('purpose', 'ocr');

{$IF CompilerVersion >= 36}
    LBody.AddStream('file', LTempStream, False, aMediaFile.Filename, aMediaFile.MimeType);
{$ELSE}
    LBody.AddStream('file', LTempStream, aMediaFile.Filename, aMediaFile.MimeType);
{$ENDIF}
    LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];

    LResponse := FClient.Post(LUrl, LBody, LResponseStream, LHeaders);

    if LResponse.StatusCode = 200 then
    begin
      LResponseObj := TJSONObject.ParseJSONValue(LResponse.ContentAsString) as TJSONObject;
      try
        Result := LResponseObj.GetValue<string>('id');
        aMediaFile.IDFile := Result;
      finally
        LResponseObj.Free;
      end;
    end
    else
    begin
      FLastError := LResponse.ContentAsString;
      DoError(AiFmt('chat.err.mistral_upload', [LResponse.StatusCode, FLastError]), nil);
    end;
  finally
    LBody.Free;
    LTempStream.Free;
    LResponseStream.Free;
  end;
end;

function TAiMistralChat.UploadFileToCache(aMediaFile: TAiMediaFile; aTTL_Seconds: integer = 3600): String;
var
  FileId: string;
begin
  Result := '';
  // Llama a la funci?n de subida que ya implementamos
  FileId := Self.UploadFile(aMediaFile);

  if not FileId.IsEmpty then
  begin
    // ?xito. El ID ya est? en aMediaFile.IDFile gracias a UploadFile.
    // Usamos CacheName como una bandera para indicar que este archivo
    // debe ser usado como contexto persistente.
    aMediaFile.CacheName := FileId; // El valor puede ser el propio FileId para referencia.
    aMediaFile.CloudState := 'cached';
    Result := FileId;
  end;
end;

class function TAiMistralChat.CreateInstance(Sender: TComponent): TAiChat;
Begin
  Result := TAiMistralChat.Create(Sender);
End;

function TAiMistralChat.DeleteFile(aMediaFile: TAiMediaFile): String;
var
  LResponse: IHTTPResponse;
  LUrl: string;
  LResponseObj: TJSONObject;
begin
  Result := '';
  if not Assigned(aMediaFile) or aMediaFile.IDFile.IsEmpty then
    raise Exception.Create(AiStr('chat.mistral.delete_id'));

  LUrl := Url + 'files/' + aMediaFile.IDFile;
  LResponse := FClient.Delete(LUrl, nil);

  if LResponse.StatusCode = 200 then
  begin
    LResponseObj := TJSONObject.ParseJSONValue(LResponse.ContentAsString) as TJSONObject;
    try
      // La respuesta de borrado contiene el id y un flag "deleted: true"
      if LResponseObj.GetValue<Boolean>('deleted') then
        Result := LResponseObj.GetValue<string>('id')
      else
        Result := '';
    finally
      LResponseObj.Free;
    end;
  end
  else
  begin
    FLastError := LResponse.ContentAsString;
    DoError(AiFmt('chat.err.mistral_delete', [LResponse.StatusCode, FLastError]), nil);
  end;
end;

constructor TAiMistralChat.Create(Sender: TComponent);
begin
  inherited;

  ApiKey := '@MISTRAL_API_KEY';
  Model := 'mistral-small-latest';
  FOcrIncludeImages := True;
  FOcrIncludeBlocks := False;
  FTtsVoice := 'en_paul_neutral'; // el API exige una voz; slug probado runtime
  FTtsFormat := 'mp3';
  Url := GlAIUrl;
end;

// Voxtral TTS (mar 2026): genera voz desde texto via POST /v1/audio/speech.
// Se activa con el gap [cap_GenAudio] (p.ej. modelo voxtral-mini-tts-2603).
// La respuesta puede llegar como bytes de audio crudos o como JSON con el
// campo audio_data en base64 — se manejan ambas formas.
function TAiMistralChat.InternalRunNativeSpeechGeneration(ResMsg, AskMsg: TAiChatMessage): String;
var
  LUrl, LModel: string;
  LBodyStream: TStringStream;
  LResponseStream: TMemoryStream;
  LHeaders: TNetHeaders;
  LResponse: IHTTPResponse;
  LJsonObject: TJSONObject;
  LErrorResponse: string;
  LNewAudioFile: TAiMediaFile;
  OldAsc: Boolean;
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
      FOnAddMessage(Self, AskMsg, Nil, AskMsg.Role, AskMsg.Prompt);
  end;

  LUrl := Url + 'audio/speech';
  LModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);
  if LModel.IsEmpty then
    LModel := 'voxtral-mini-tts-2603';

  LJsonObject := TJSONObject.Create;
  LBodyStream := nil;
  LResponseStream := TMemoryStream.Create;
  OldAsc := FClient.Asynchronous;
  try
    try
      FClient.Asynchronous := False;

      LJsonObject.AddPair('model', LModel);
      LJsonObject.AddPair('input', AskMsg.Prompt);
      // El API exige 'voice' (slug del catalogo) o 'ref_audio' — sin uno de
      // los dos devuelve 400
      LJsonObject.AddPair('voice', FTtsVoice);
      if FTtsFormat <> '' then
        LJsonObject.AddPair('response_format', FTtsFormat);

      LBodyStream := TStringStream.Create(LJsonObject.ToJSON, TEncoding.UTF8);
      LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];
      FClient.ContentType := 'application/json';
      LBodyStream.Position := 0;

      LResponse := FClient.Post(LUrl, LBodyStream, LResponseStream, LHeaders);

      if LResponse.StatusCode = 200 then
      begin
        LNewAudioFile := TAiMediaFile.Create;
        try
          LResponseStream.Position := 0;
          if Pos('json', LResponse.MimeType.ToLower) > 0 then
          begin
            // Respuesta JSON: {"audio_data":"<base64>", ...}
            var LRespBytes: TBytes;
            SetLength(LRespBytes, LResponseStream.Size);
            if LResponseStream.Size > 0 then
              LResponseStream.ReadBuffer(LRespBytes[0], LResponseStream.Size);
            var LJsonResp := TJSONObject.ParseJSONValue(
              TEncoding.UTF8.GetString(LRespBytes)) as TJSONObject;
            if not Assigned(LJsonResp) then
              raise Exception.Create(AiStr('chat.mistral.tts_invalid_json'));
            try
              var LB64 := LJsonResp.GetValue<string>('audio_data', '');
              if LB64 = '' then
                raise Exception.Create(AiStr('chat.mistral.tts_no_audio'));
              var LAudioBytes := TNetEncoding.Base64.DecodeStringToBytes(LB64);
              var LAudioStream := TMemoryStream.Create;
              try
                LAudioStream.WriteBuffer(LAudioBytes[0], Length(LAudioBytes));
                LAudioStream.Position := 0;
                LNewAudioFile.LoadFromStream('generated_audio.' + FTtsFormat, LAudioStream);
              finally
                LAudioStream.Free;
              end;
            finally
              LJsonResp.Free;
            end;
          end
          else
            // Respuesta binaria: los bytes son el audio directamente
            LNewAudioFile.LoadFromStream('generated_audio.' + FTtsFormat, LResponseStream);

          ResMsg.MediaFiles.Add(LNewAudioFile);
          DoStateChange(acsFinished, AiStr('state.done'));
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
        var LErrBytes: TBytes;
        SetLength(LErrBytes, LResponseStream.Size);
        if LResponseStream.Size > 0 then
          LResponseStream.ReadBuffer(LErrBytes[0], LResponseStream.Size);
        LErrorResponse := TEncoding.UTF8.GetString(LErrBytes);
        FLastError := Format('Error generando audio: %d, %s', [LResponse.StatusCode, LErrorResponse]);
        DoError(FLastError, nil);
      end;
    except
      on E: Exception do
      begin
        FLastError := 'Error en TTS Voxtral: ' + E.Message;
        DoError(FLastError, E);
      end;
    end;
  finally
    FClient.Asynchronous := OldAsc;
    LJsonObject.Free;
    LBodyStream.Free;
    LResponseStream.Free;
    FBusy := False;
  end;
end;

function TAiMistralChat.ExtractToolCallFromJson(jChoices: TJSonArray): TAiToolsFunctions;
Var
  jObj, Msg, jFunc: TJSONObject;
  JVal, JVal1, jValToolCall: TJSonValue;
  Fun: TAiToolsFunction;
  JToolCalls: TJSonArray;
begin
  Result := TAiToolsFunctions.Create;

  For JVal1 in jChoices do
  Begin
    Msg := TJSONObject(JVal1).GetValue<TJSONObject>('message');

    If Msg.TryGetValue<TJSonValue>('tool_calls', jValToolCall) and (jValToolCall is TJSonArray) and Msg.TryGetValue<TJSonArray>('tool_calls', JToolCalls) then
    Begin
      For JVal in JToolCalls do
      Begin
        jObj := TJSONObject(JVal);
        var sType: string;
        if not jObj.TryGetValue<String>('type', sType) then sType := 'function';
        If sType = 'function' then
        Begin
          Fun := TAiToolsFunction.Create;
          Fun.Id := jObj.GetValue<String>('id');
          Fun.&Type := sType;

          If jObj.TryGetValue<TJSONObject>('function', jFunc) then
          Begin
            Fun.Name := jFunc.GetValue<String>('name');

            Fun.Arguments := jObj.GetValue<TJSONObject>('function').GetValue<String>('arguments');
          End;

          Try
            // Arguments contiene el JSON canónico de parámetros

          Except
            // Si no hay parámetros no marca error
          End;

          Result.Add(Fun.Id, Fun);
        End;
      End;
    End;
  End;
end;

procedure TAiMistralChat.ParseDeltaContentArray(AContentArr: TJSonArray; jObj: TJSonObject);
// Formato magistral (2507+): delta.content es un array de bloques tipados.
//   {"type": "text",     "text": "..."}            → fragmento de respuesta
//   {"type": "thinking", "thinking": [{...},...]}   → razonamiento interno
var
  Item     : TJSonValue;
  ItemObj  : TJSonObject;
  SType, SText, Value: string;
  JThinkArr: TJSonArray;
  ThinkItem: TJSonValue;
  ThinkText: string;
begin
  for Item in AContentArr do
  begin
    if not (Item is TJSonObject) then Continue;
    ItemObj := TJSonObject(Item);

    if not ItemObj.TryGetValue<string>('type', SType) then Continue;

    if SType = 'text' then
    begin
      // Bloque de texto: va al contenido acumulado y dispara OnReceiveData
      if ItemObj.TryGetValue<string>('text', SText) and (SText <> '') then
      begin
        FLastContent := FLastContent + SText;
        if Assigned(FOnReceiveDataEvent) then
        begin
          Value := StringReplace(SText, #$A, sLineBreak, [rfReplaceAll]);
          FOnReceiveDataEvent(Self, nil, jObj, FTmpRole, Value);
        end;
      end;
    end
    else if SType = 'thinking' then
    begin
      // Bloque de razonamiento: concatenar texto del array anidado "thinking"
      ThinkText := '';
      if ItemObj.TryGetValue<TJSonArray>('thinking', JThinkArr) then
        for ThinkItem in JThinkArr do
          if (ThinkItem is TJSonObject) then
          begin
            if TJSonObject(ThinkItem).TryGetValue<string>('text', SText) then
              ThinkText := ThinkText + SText;
          end;

      if (ThinkText <> '') and Assigned(Self.OnReceiveThinking) then
      begin
        ThinkText := StringReplace(ThinkText, #$A, sLineBreak, [rfReplaceAll]);
        Self.OnReceiveThinking(Self, nil, jObj, FTmpRole, ThinkText);
      end;
    end;
    // Otros tipos futuros (ej: "tool_use") se ignorar?n hasta que Mistral los documente.
  end;
end;

function TAiMistralChat.InitChatCompletions: String;
var
  AJSONObject, jToolChoice: TJSONObject;
  JArr, JStop: TJSonArray;
  Lista: TStringList;
  I: integer;
  Res: String;
  // --- Variables para la l?gica de Document QnA ---
  ActiveFileId: string;
  SignedUrl: string;
  MessagesJson: TJSonArray;
  LastMessageObj: TJSONObject;
  PromptText: string;
  NewContentArray: TJSonArray;
  Msg: TAiChatMessage;
  MediaFile: TAiMediaFile;
  JTextObj, JDocObj: TJSONObject;
  LModel: String;
begin
  // 1. --- Inicializaci?n de variables ---
  AJSONObject := TJSONObject.Create;
  Lista := TStringList.Create;
  ActiveFileId := '';

  LModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);

  try
    // 2. --- Detecci?n de "Cach? Activa" para Document QnA ---
    // Recorremos el historial de mensajes desde el m?s reciente al m?s antiguo.
    // El primer archivo que encontremos con un 'CacheName' se usar? como contexto.
    for I := FMessages.Count - 1 downto 0 do
    begin
      Msg := FMessages[I];
      if Assigned(Msg.MediaFiles) then
      begin
        for MediaFile in Msg.MediaFiles do
        begin
          // 'CacheName' es la bandera que indica que este archivo es un contexto persistente.
          if not MediaFile.CacheName.IsEmpty then
          begin
            ActiveFileId := MediaFile.IDFile; // El dato clave es el ID del archivo subido.
            Break; // Salimos del bucle de MediaFiles.
          end;
        end;
      end;
      if not ActiveFileId.IsEmpty then
        Break; // Encontramos la cach?, salimos del bucle de Mensajes.
    end;

    // 3. --- Construcci?n del Array de Mensajes ---
    // Obtenemos el JSON de mensajes est?ndar generado por la clase base.
    MessagesJson := GetMessages;

    // Si encontramos un archivo en cach? y hay mensajes, modificamos el ?ltimo mensaje
    // para inyectarle la referencia al documento.
    if (not ActiveFileId.IsEmpty) and (MessagesJson.Count > 0) then
    begin
      // Obtenemos una URL firmada y temporal para el archivo.
      SignedUrl := Self.GetSignedUrlById(ActiveFileId);
      if not SignedUrl.IsEmpty then
      begin
        // a. Obtenemos el ?ltimo objeto de mensaje del array JSON.
        LastMessageObj := MessagesJson.Items[MessagesJson.Count - 1] as TJSONObject;

        // b. Extraemos el texto original (el prompt del usuario).
        var
          LContent: TJSonValue;

        if LastMessageObj.TryGetValue('content', LContent) and (LContent is TJSONString) then
          PromptText := LContent.Value
        else
          PromptText := '';

        // c. Creamos el nuevo 'content' como un array [ {type: text}, {type: document_url} ].
        NewContentArray := TJSonArray.Create;

        // c.1. Creamos el objeto para el texto
        JTextObj := TJSONObject.Create;
        JTextObj.AddPair('type', 'text');
        JTextObj.AddPair('text', PromptText);
        NewContentArray.Add(JTextObj);

        // c.2. Creamos el objeto para el documento
        JDocObj := TJSONObject.Create;
        JDocObj.AddPair('type', 'document_url');
        JDocObj.AddPair('document_url', SignedUrl);
        NewContentArray.Add(JDocObj);

        // d. Reemplazamos el 'content' antiguo con el nuevo array.
        LastMessageObj.RemovePair('content');
        LastMessageObj.AddPair('content', NewContentArray);
      end;
    end;
    AJSONObject.AddPair('messages', MessagesJson);

    // 4. --- A?adir Par?metros Est?ndar a la Petici?n ---
    AJSONObject.AddPair('model', LModel);

    if Tool_Active and (Trim(GetTools(TToolFormat.tfOpenAi).Text) <> '') then
    begin
{$IF CompilerVersion < 35}
      JArr := TJSONUtils.ParseAsArray(GetTools(TToolFormat.tfOpenAi).Text);
{$ELSE}
      JArr := TJSonArray(TJSonArray.ParseJSONValue(GetTools(TToolFormat.tfOpenAi).Text));
{$ENDIF}
      if Not Assigned(JArr) then
        Raise Exception.Create(AiStr('core.tools_not_array'));
      AJSONObject.AddPair('tools', JArr);

      if (Trim(Tool_choice) <> '') then
      begin
        try
{$IF CompilerVersion < 35}
          jToolChoice := TJSONUtils.ParseAsObject(Tool_choice);
{$ELSE}
          jToolChoice := TJSONObject(TJSonArray.ParseJSONValue(Tool_choice));
{$ENDIF}
          if Assigned(jToolChoice) then
            AJSONObject.AddPair('tool_choice', jToolChoice);
        except
          AJSONObject.AddPair('tool_choice', Tool_choice);
        end;
      end;
    end;

    AJSONObject.AddPair('temperature', TJSONNumber.Create(Temperature));
    if Max_tokens > 0 then
      AJSONObject.AddPair('max_tokens', TJSONNumber.Create(Max_tokens));
    if Top_p > 0 then
      AJSONObject.AddPair('top_p', TJSONNumber.Create(Top_p));
    if Frequency_penalty <> 0 then
      AJSONObject.AddPair('frequency_penalty', TJSONNumber.Create(Trunc(Frequency_penalty * 100) / 100));
    if Presence_penalty <> 0 then
      AJSONObject.AddPair('presence_penalty', TJSONNumber.Create(Trunc(Presence_penalty * 100) / 100));
    if Seed > 0 then
      AJSONObject.AddPair('random_seed', TJSONNumber.Create(Seed));

    // 5. --- A?adir Par?metros Espec?ficos de Mistral ---
    if not ActiveFileId.IsEmpty then
    begin
      if DocumentImageLimit > 0 then
        AJSONObject.AddPair('document_image_limit', TJSONNumber.Create(DocumentImageLimit));
      if DocumentPageLimit > 0 then
        AJSONObject.AddPair('document_page_limit', TJSONNumber.Create(DocumentPageLimit));
    end;

    if FResponse_format = tiaChatRfJsonSchema then
    begin
      // ParseJsonSchemaProperty acepta el schema puro o el wrapper {name, strict,
      // schema} y falla con error claro si JsonSchema esta vacio.
      var sSchemaName := 'json_response';
      var bStrict := True;
      var JInnerSchema := ParseJsonSchemaProperty(sSchemaName, bStrict);

      var JSchemaObj := TJSONObject.Create;
      JSchemaObj.AddPair('name', sSchemaName);
      JSchemaObj.AddPair('schema', JInnerSchema);
      JSchemaObj.AddPair('strict', TJSONBool.Create(bStrict));

      var JFormatConfig := TJSONObject.Create;
      JFormatConfig.AddPair('type', 'json_schema');
      JFormatConfig.AddPair('json_schema', JSchemaObj);
      AJSONObject.AddPair('response_format', JFormatConfig);
    end
    else if FResponse_format = tiaChatRfJson then
      AJSONObject.AddPair('response_format', TJSONObject.Create.AddPair('type', 'json_object'))
    else
      AJSONObject.AddPair('response_format', TJSONObject.Create.AddPair('type', 'text'));

    Lista.CommaText := Stop;
    if Lista.Count > 0 then
    begin
      JStop := TJSonArray.Create;
      for I := 0 to Lista.Count - 1 do
        JStop.Add(Lista[I]);
      AJSONObject.AddPair('stop', JStop);
    end;

    // 6. --- Configuraci?n de Streaming ---
    FClient.Asynchronous := Self.Asynchronous;
    AJSONObject.AddPair('stream', TJSONBool.Create(FClient.Asynchronous));

    // Razonamiento: reasoning_effort en Small 4, Medium 3.5 y Large 4.
    // Desde dic 2026 magistral-medium-latest y magistral-small-latest son ALIAS
    // de mistral-medium-3.5 y mistral-small-2603 (GET /v1/models), y
    // prompt_mode=reasoning da 400 "Reasoning prompt mode is not enabled for
    // this model" (code 3051, verificado dic 12/2026): se tratan como su modelo.
    // Valores aceptados (verificado contra el API dic 12/2026, code 3051 si no):
    //  - mistral-large-latest (Large 4): low|medium|high ('none' da 400).
    //  - Small 4 y Medium 3.5 (y sus alias magistral-*): SOLO none|high. Small
    //    ya era asi en oct 2026; Medium 3.5 aceptaba low|medium|high y desde
    //    dic 2026 tambien rechaza low y medium.
    // La escalera ampliada se lleva al valor mas cercano que el modelo acepta.
    if ModelConfig.ThinkingLevel <> tlDefault then
    begin
      if LModel.StartsWith('mistral-large') then
        case ModelConfig.ThinkingLevel of
          tlNone, tlMinimal, tlLow: AJSONObject.AddPair('reasoning_effort', 'low');
          tlMedium:                 AJSONObject.AddPair('reasoning_effort', 'medium');
          tlHigh, tlXHigh, tlMax:   AJSONObject.AddPair('reasoning_effort', 'high');
        end
      else
        case ModelConfig.ThinkingLevel of
          tlNone, tlMinimal, tlLow:         AJSONObject.AddPair('reasoning_effort', 'none');
          tlMedium, tlHigh, tlXHigh, tlMax: AJSONObject.AddPair('reasoning_effort', 'high');
        end;
    end;

    // 7. --- Finalizaci?n y Devoluci?n del JSON ---

    Res := UTF8ToString(UTF8Encode(AJSONObject.ToJSON));
    Res := StringReplace(Res, '\/', '/', [rfReplaceAll]);
    Result := StringReplace(Res, '\r\n', '', [rfReplaceAll]);

  finally
    AJSONObject.Free;
    Lista.Free;
  end;
end;

function TAiMistralChat.InitChatCompletionsFim(aPrompt, aSuffix: String): String;
Var
  AJSONObject: TJSONObject;
  JStop: TJSonArray;
  Lista: TStringList;
  I: integer;
  LAsincronico: Boolean;
  LModel: String;
begin

  LModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);

  If LModel = '' then
    LModel := 'mistral-small-latest';

  AJSONObject := TJSONObject.Create;
  Lista := TStringList.Create;

  Try
    LAsincronico := True;
    AJSONObject.AddPair('stream', TJSONBool.Create(LAsincronico));

    AJSONObject.AddPair('prompt', aPrompt);
    AJSONObject.AddPair('suffix', aSuffix);
    AJSONObject.AddPair('model', LModel);

    AJSONObject.AddPair('temperature', TJSONNumber.Create(Trunc(Temperature * 100) / 100));
    AJSONObject.AddPair('max_tokens', TJSONNumber.Create(Max_tokens));

    If Top_p <> 0 then
      AJSONObject.AddPair('top_p', TJSONNumber.Create(Top_p));

    Lista.CommaText := Stop;
    If Lista.Count > 0 then
    Begin
      JStop := TJSonArray.Create;
      For I := 0 to Lista.Count - 1 do
        JStop.Add(Lista[I]);
      AJSONObject.AddPair('stop', JStop);
    End;

    If Seed > 0 then
      AJSONObject.AddPair('random_seed', TJSONNumber.Create(Seed));

    var
    Res := UTF8ToString(UTF8Encode(AJSONObject.ToJSON));

    Res := StringReplace(Res, '\/', '/', [rfReplaceAll]);
    Result := StringReplace(Res, '\r\n', '', [rfReplaceAll]);

  Finally
    AJSONObject.Free;
    Lista.Free;
  End;
end;

procedure TAiMistralChat.ParseChat(jObj: TJSonObject; ResMsg: TAiChatMessage);
var
  choices: TJSonArray;
  JItem, jMessage: TJSonObject;
  JVal, JContentVal: TJSonValue;
  JContentArr: TJSonArray;
  JChunk: TJSonObject;
  JThinkingArr: TJSonArray;
  sType, sText, sThinking: String;
begin
  // Detectar si content es array (Magistral reasoning) vs string (modelos estandar)
  if jObj.TryGetValue<TJSonArray>('choices', choices) and (choices.Count > 0) then
  begin
    JItem := choices.Items[0] as TJSonObject;
    if JItem.TryGetValue<TJSonObject>('message', jMessage) then
    begin
      if jMessage.TryGetValue<TJSonValue>('content', JContentVal) and (JContentVal is TJSonArray) then
      begin
        // MAGISTRAL: content es array de chunks tipados
        JContentArr := TJSonArray(JContentVal);
        sText := '';
        sThinking := '';

        for JVal in JContentArr do
        begin
          if not (JVal is TJSonObject) then
            Continue;
          JChunk := TJSonObject(JVal);

          if not JChunk.TryGetValue<String>('type', sType) then
            Continue;

          if sType = 'text' then
          begin
            var sPartText := '';
            if JChunk.TryGetValue<String>('text', sPartText) then
              sText := sText + sPartText;
          end
          else if sType = 'thinking' then
          begin
            // thinking contiene un array: [{"type":"text","text":"..."}]
            if JChunk.TryGetValue<TJSonArray>('thinking', JThinkingArr) then
            begin
              for var JThinkVal in JThinkingArr do
              begin
                if (JThinkVal is TJSonObject) then
                begin
                  var JThinkingItem := TJSonObject(JThinkVal);
                  var sThinkText := '';
                  if JThinkingItem.TryGetValue<String>('text', sThinkText) then
                    sThinking := sThinking + sThinkText;
                end;
              end;
            end;
          end;
          // 'reference' chunks se ignoran por ahora (citations futuro)
        end;

        // Reemplazar content del message con el texto extraido para que inherited funcione
        jMessage.RemovePair('content');
        jMessage.AddPair('content', sText);

        // Guardar reasoning content para que el base class lo procese
        if sThinking <> '' then
        begin
          jMessage.RemovePair('reasoning_content');
          jMessage.AddPair('reasoning_content', sThinking);
        end;

        // Delegar al ParseChat heredado que ya maneja content=string + reasoning_content
        inherited ParseChat(jObj, ResMsg);
        Exit;
      end;
    end;
  end;

  // MODELOS ESTANDAR: content es string, delegar directamente
  inherited ParseChat(jObj, ResMsg);
end;

function TAiMistralChat.InternalRunNativePDFDescription(aMediaFile: TAiMediaFile; ResMsg, AskMsg: TAiChatMessage): String;
var
  LBodyStream: TStringStream;
  LResponseStream: TMemoryStream;
  LHeaders: TNetHeaders;
  LResponse: IHTTPResponse;
  LJsonObject, LDocumentObj, LBboxAnnotationFormatObj, LDocumentAnnotationFormatObj: TJSONObject;
  LUrl: string;
  LDataUri: string;
  LResponseObj: TJSONObject;
  LPagesArray: TJSonArray;
  LModel: String;

  PageNumbers: TStringDynArray;
  PageNumber: string;
  PageIndex: integer;
  FileId: String;

begin
  Result := '';
  if not Assigned(aMediaFile) then
    raise Exception.Create(AiStr('chat.mistral.ocr_media_required'));

  FBusy := True;
  FLastError := '';
  LUrl := Url + 'ocr'; // Endpoint correcto /v1/ocr omitiendo /process como estaba.
  LJsonObject := TJSONObject.Create;
  LDocumentObj := TJSONObject.Create;
  LBodyStream := TStringStream.Create('', TEncoding.UTF8);
  LResponseStream := TMemoryStream.Create;
  LModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model); // Obtener el modelo base.
  LBboxAnnotationFormatObj := nil;
  LDocumentAnnotationFormatObj := nil;

  try
    // 1. Construir el cuerpo de la petici?n JSON
    if LModel.IsEmpty then
    begin
      // Si el modelo base esta vacio, utilizar el modelo por defecto.
      LJsonObject.AddPair('model', TJSONString.Create('mistral-ocr-latest'));
    end
    else
      LJsonObject.AddPair('model', TJSONString.Create(LModel));

    // Id del documento.
    // LJsonObject.AddPair('id', TJSONString.Create(aMediaFile.IDFile));  //Se comenta  porque se maneja internamente el proceso de subida.

    // 2. Determinar el tipo y origen del documento
    aMediaFile.CloudState := 'ocr-processing'; // Actualizar estado

    // **NUEVA L?GICA DE SUBIDA AUTOM?TICA**
    if aMediaFile.IDFile.IsEmpty then // Si no tiene un ID es porque no se ha subido.
    begin
      // Subir el archivo.
      FileId := UploadFile(aMediaFile); // Subir el archivo al API
      if FileId.IsEmpty then
      begin
        // Reportar error y salir.
        DoError(AiStr('chat.err.mistral_upload_failed'), nil);
        Exit;
      end;
      aMediaFile.IDFile := FileId; // Asignar el ID al objeto MediaFile.
    end;

    // A partir de aqu? el archivo est? subido, sea que ven?a as? o se acaba de subir.
    LJsonObject.AddPair('id', TJSONString.Create(aMediaFile.IDFile)); // Se adiciona luego de subir el archivo al API

    // if not aMediaFile.IDFile.IsEmpty then
    begin
      // Escenario A: El archivo ya fue subido a Mistral.
      // Necesitamos una URL firmada para que el servicio de OCR pueda acceder a ?l.
      aMediaFile.CloudState := 'ocr-getting-signed-url';
      LDataUri := GetSignedUrl(aMediaFile); // Esta funci?n actualiza aMediaFile.CloudUri

      if LDataUri.IsEmpty then
      begin
        // GetSignedUrl ya habr? reportado el error.
        DoError(AiFmt('chat.err.mistral_signed_url_id', [aMediaFile.IDFile]), nil);
        aMediaFile.CloudState := 'ocr-failed: signed-url';
        Exit;
      end;

      // La API de OCR espera una `document_url`, incluso para archivos subidos.
      LDocumentObj.AddPair('document_url', LDataUri);
      LDocumentObj.AddPair('document_name', aMediaFile.Filename);
      LDocumentObj.AddPair('type', TJSONString.Create('document_url'));

    end;

    LJsonObject.AddPair('document', LDocumentObj);

    // Par?metros Opcionales
    LJsonObject.AddPair('include_image_base64', TJSONBool.Create(FOcrIncludeImages));

    // OCR 4: bloques estructurales con bounding boxes por pagina
    if FOcrIncludeBlocks then
      LJsonObject.AddPair('include_blocks', TJSONBool.Create(True));

    // Pages
    LPagesArray := TJSonArray.Create;
    try
      // Verifica si OcrAnnotationPages est? vac?o
      if not OcrAnnotationPages.IsEmpty then
      begin
        // Divide el string OcrAnnotationPages por comas para obtener los n?meros de p?gina
        PageNumbers := SplitString(OcrAnnotationPages, ',');

        // Itera sobre los n?meros de p?gina y a??delos al array JSON
        for PageNumber in PageNumbers do
        begin
          // Elimina espacios en blanco al principio y al final del n?mero de p?gina

          // Verifica si el n?mero de p?gina es un entero v?lido
          if TryStrToInt(Trim(PageNumber), PageIndex) then
          begin
            // A?ade el n?mero de p?gina al array JSON
            LPagesArray.Add(PageIndex);
          end
          else
          begin
            // Manejar el caso en que el n?mero de p?gina no es v?lido (opcional)
            DoError(AiFmt('chat.err.mistral_page', [PageNumber]), nil);
          end;
        end;
      end
      else
      begin
        // Si no se especifican las p?ginas, a?ade la primera p?gina (p?gina 0)
        LPagesArray.Add(0);
      end;
      LJsonObject.AddPair('pages', LPagesArray);
    finally
      // LPagesArray.Free; //Es controlado por LJsonObject
    end;

    // Anotaciones
    if (Assigned(OcrDocumentAnnotationSchema) and (OcrDocumentAnnotationSchema.Text <> '')) then
    begin
      LDocumentAnnotationFormatObj := TJSONObject.Create;
      LDocumentAnnotationFormatObj.AddPair('type', 'json_schema');
      LDocumentAnnotationFormatObj.AddPair('json_schema', TJSONObject.ParseJSONValue(OcrDocumentAnnotationSchema.Text));
      // Asumo que OcrDocumentAnnotationSchema es un string Json
      LJsonObject.AddPair('document_annotation_format', LDocumentAnnotationFormatObj);

    end;

    // bbox_annotation_format
    // Solo soportan jSon_schema

    // document_annotation_format
    // Solo soportan jSon_schema

    // 3. Realizar la petici?n POST a la API
    ResMsg.Prompt := LJsonObject.ToString; // Guardamos la petici?n
    LBodyStream.WriteString(LJsonObject.ToString);
    LBodyStream.Position := 0;

    LHeaders := [TNetHeader.Create('Authorization', 'Bearer ' + ApiKey)];
    FClient.ContentType := 'application/json';

    LResponse := FClient.Post(LUrl, LBodyStream, LResponseStream, LHeaders);

{$IFDEF APIDEBUG}
    LResponseStream.SaveToFile('c:\temp\respuesta_OCR.txt'); // Para Debug
    LResponseStream.Position := 0;
{$ENDIF}
    // 4. Procesar la respuesta
    LResponseStream.Position := 0;
    if LResponse.StatusCode = 200 then
    begin
      LResponseObj := TJSONObject.ParseJSONValue(LResponse.ContentAsString) as TJSONObject;

      try
        Result := ParseOcrResponse(LResponseObj, ResMsg);

        if Assigned(FOnReceiveDataEnd) then
          FOnReceiveDataEnd(Self, ResMsg, nil, 'assistant', '');

        // Mover el contenido del aMediaFile a el ResMsg
        FLastContent := ResMsg.Prompt;
        aMediaFile.CloudState := 'ocr-completed';
      finally
        LResponseObj.Free;
      end;
    end
    else
    begin
      FLastError := LResponse.ContentAsString;
      aMediaFile.CloudState := Format('ocr-failed: http-%d', [LResponse.StatusCode]);
      DoError(AiFmt('chat.err.mistral_ocr', [LResponse.StatusCode, FLastError]), nil);
    end;

  finally
    LBodyStream.Free;
    LResponseStream.Free;
    LJsonObject.Free; // LDocumentObj es propiedad de LJsonObject
    if Assigned(LBboxAnnotationFormatObj) then
      LBboxAnnotationFormatObj.Free;
    if Assigned(LDocumentAnnotationFormatObj) then
      LDocumentAnnotationFormatObj.Free;
    FBusy := False;
  end;
end;

function TAiMistralChat.InternalRunCompletions(ResMsg, AskMsg: TAiChatMessage): String;
var
  LBaseModel: String;
  MF: TAiMediaFile;
begin
  // mistral-ocr-latest no soporta el endpoint /v1/chat/completions.
  // Si la Fase 1 (InternalRunPDFDescription) ya ejecutó el OCR con éxito
  // (CloudState = 'ocr-completed'), devolvemos el resultado directamente.
  LBaseModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);
  if LBaseModel = 'mistral-ocr-latest' then
  begin
    if Assigned(AskMsg) then
      for MF in AskMsg.MediaFiles do
        if (MF.FileCategory = Tfc_Pdf) and (MF.CloudState = 'ocr-completed') then
        begin
          Result := ResMsg.Prompt;
          Exit;
        end;
  end;
  Result := inherited InternalRunCompletions(ResMsg, AskMsg);
end;

function TAiMistralChat.ParseOcrResponse(jResponse: TJSONObject; ResMsg: TAiChatMessage): string;
var
  jPages: TJSonArray;
  jPage, jImage: TJSONObject;
  pageValue, blockValue: TJSonValue;
  sb: TStringBuilder;
  I: integer;
  imageB64, imageId: string;
  embeddedImage: TAiMediaFile;
  jImagesArray: TJSonArray;
  topLeftX, topLeftY, bottomRightX, bottomRightY: integer; // Para las coordenadas
begin
  Result := '';
  if not Assigned(jResponse) or not Assigned(ResMsg) then
    Exit;

  // El objeto aMediaFile ya existe, vamos a limpiarlo por si tiene datos previos.
  // aMediaFile.Transcription := '';
  // aMediaFile.Detail := '';
  // Limpiamos los MediaFiles anidados (im?genes extra?das del OCR)
  // aMediaFile.MediaFiles.Clear;

  sb := TStringBuilder.Create;
  try
    // La respuesta principal es un objeto que contiene un array 'pages'.
    if not jResponse.TryGetValue<TJSonArray>('pages', jPages) then
    begin
      // Si la estructura no es la esperada, devolvemos el JSON crudo.
      Result := jResponse.Format;
      ResMsg.Prompt := Result; // Guardar el detalle del error.
      Exit;
    end;

    // Iteramos por cada p?gina del documento.

    for pageValue in jPages do
    begin

      if not(pageValue is TJSONObject) then
        continue;
      jPage := pageValue as TJSONObject;

      // Cada p?gina tiene un campo "markdown" con el Markdown ya formateado.
      // Esta es la forma m?s r?pida y sencilla de obtener el texto.
      if jPage.TryGetValue('markdown', blockValue) then // MODIFICADO de content a markdown
      begin
        sb.AppendLine(blockValue.Value);
        sb.AppendLine('--- Page Break ---'); // A?adir un separador de p?gina.
      end;

      // Adem?s, podemos procesar los datos estructurados si es necesario,
      // como las im?genes incrustadas en el documento.
      jImagesArray := TJSonArray.Create; // Se crea el objeto

      if jPage.TryGetValue<TJSonArray>('images', jImagesArray) then
      begin
        for I := 0 to jImagesArray.Count - 1 do
        begin
          if not(jImagesArray.Items[I] is TJSONObject) then
            continue;
          jImage := jImagesArray.Items[I] as TJSONObject;

          // Extraer informaci?n de la imagen
          if jImage.TryGetValue<string>('id', imageId) then;
          if jImage.TryGetValue<integer>('top_left_x', topLeftX) then;
          if jImage.TryGetValue<integer>('top_left_y', topLeftY) then;
          if jImage.TryGetValue<integer>('bottom_right_x', bottomRightX) then;
          if jImage.TryGetValue<integer>('bottom_right_y', bottomRightY) then;

          // La API devuelve la imagen en Base64 si 'include_image_base64' fue true.
          if jImage.TryGetValue<string>('image_base64', imageB64) and (imageB64 <> '') then
          begin

            Var
            PosBase64 := Pos(';base64,', imageB64);
            Var
              Base64Data: String;

            if PosBase64 > 0 then
              Base64Data := Copy(imageB64, PosBase64 + Length(';base64,'), Length(imageB64))
            else
              Base64Data := imageB64; // Si no se encuentra el prefijo, usar el string
            // Creamos un nuevo TAiMediaFile para la imagen extra?da.
            embeddedImage := TAiMediaFile.Create;
            try
              // Le damos un nombre descriptivo.
              embeddedImage.LoadFromBase64(imageId, Base64Data); // Se usa el id de la imagen como nombre
              // embeddedImage.MimeType := imageMimeType;

              // A?adir informaci?n adicional a la descripci?n de la imagen
              embeddedImage.Detail := Format('top_left_x: %d, top_left_y: %d, bottom_right_x: %d, bottom_right_y: %d', [topLeftX, topLeftY, bottomRightX, bottomRightY]);

              // A?adimos la imagen extra?da a la lista de media files del documento principal.
              ResMsg.MediaFiles.Add(embeddedImage);
            except
              embeddedImage.Free;
              // Manejar el error si es necesario.
            end;
          end;
        end;
      end;
    end;

    // El resultado principal es el contenido Markdown concatenado de todas las p?ginas.
    Result := sb.ToString;

    // Guardamos el texto en las propiedades correspondientes de TAiMediaFile.
    // Usamos 'Transcription' para el texto principal.
    ResMsg.Prompt := Result;

  finally
    sb.Free;
  end;
end;

function TAiMistralChat.InternalRunNativeTranscription(aMediaFile: TAiMediaFile; ResMsg, AskMsg: TAiChatMessage): String;
var
  Body: TMultipartFormData;
  Client: TNetHTTPClient;
  Headers: TNetHeaders;
  sUrl: String;
  Res: IHTTPResponse;
  LResponseStream: TMemoryStream;
  LTempStream: TMemoryStream;
  LResponseObj: TJSonObject;
  Granularities: TStringList;
  I: Integer;
  LModel: String;
begin
  Result := '';
  if not Assigned(aMediaFile) or (aMediaFile.Content.Size = 0) then
    raise Exception.Create(AiStr('core.audio_required'));

  sUrl := Url + 'audio/transcriptions';
  LModel := TAiChatFactory.Instance.GetBaseModel(GetDriverName, Model);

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

    aMediaFile.Content.Position := 0;
    LTempStream.LoadFromStream(aMediaFile.Content);
    LTempStream.Position := 0;

{$IF CompilerVersion >= 36}
    Body.AddStream('file', LTempStream, False, aMediaFile.FileName, aMediaFile.MimeType);
{$ELSE}
    Body.AddStream('file', LTempStream, aMediaFile.FileName, aMediaFile.MimeType);
{$ENDIF}
    Body.AddField('model', LModel);

    if not AskMsg.Prompt.IsEmpty then
      Body.AddField('prompt', AskMsg.Prompt);

    if not TranscriptionParams.ResponseFormat.IsEmpty then
      Body.AddField('response_format', TranscriptionParams.ResponseFormat)
    else
      Body.AddField('response_format', 'json');

    if not TranscriptionParams.Language.IsEmpty then
      Body.AddField('language', TranscriptionParams.Language);

    if Self.Temperature > 0 then
      Body.AddField('temperature', FormatFloat('0.0', Self.Temperature));

    if not TranscriptionParams.TimestampGranularities.IsEmpty then
    begin
      Granularities.CommaText := TranscriptionParams.TimestampGranularities;
      for I := 0 to Granularities.Count - 1 do
        Body.AddField('timestamp_granularities[]', Trim(Granularities[I]));
    end;

    Res := Client.Post(sUrl, Body, LResponseStream, Headers);

    if Res.StatusCode = 200 then
    begin
      LResponseObj := TJSonObject.ParseJSONValue(Res.ContentAsString) as TJSonObject;
      if not Assigned(LResponseObj) then
        LResponseObj := TJSonObject.Create(TJSonPair.Create('text', Res.ContentAsString));
      try
        ParseJsonTranscript(LResponseObj, ResMsg, aMediaFile);
      finally
        LResponseObj.Free;
      end;
      Result := ResMsg.Prompt;
    end
    else
      raise Exception.CreateFmt(AiStr('chat.transcription_error'), [Res.StatusCode, Res.ContentAsString]);

  finally
    Body.Free;
    Client.Free;
    LResponseStream.Free;
    LTempStream.Free;
    Granularities.Free;
  end;
end;

Initialization

TAiChatFactory.Instance.RegisterDriver(TAiMistralChat);

end.
