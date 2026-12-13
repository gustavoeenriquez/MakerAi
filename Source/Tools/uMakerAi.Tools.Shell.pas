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

unit uMakerAi.Tools.Shell;

interface

uses
  System.SysUtils, System.Classes, System.JSON, System.StrUtils, System.Diagnostics,
  System.Generics.Collections, uMakerAi.Utils.Process, uMakerAi.Tools.Functions, uMakerAi.Chat.Messages
{$IFDEF MSWINDOWS}
  , Winapi.Windows   // GetOEMCP: la codepage real en la que escribe cmd.exe
{$ENDIF}
  ;

type
  // Estructura interna del resultado de un comando
  TShellExecutionResult = record
    StdOut: string;
    StdErr: string;
    ExitCode: Integer;
    TimedOut: Boolean;
  end;

  // Evento para interceptar/auditar comandos antes de ejecutar
  TAiShellCommandEvent = procedure(Sender: TObject; const Command: string; const CallId: string; var Result: TShellExecutionResult; var Handled: Boolean) of object;
  TAiShellLogEvent = procedure(Sender: TObject; const Command: string; const StdOut, StdErr: string; ExitCode: Integer) of object;

  // Modo de seguridad para filtrado de comandos
  // ssmNone      : sin filtro (comportamiento por defecto)
  // ssmBlockList : bloquea los comandos de la lista; el resto se permite
  // ssmAllowList : solo permite los comandos de la lista; el resto se bloquea
  TShellSecurityMode = (ssmNone, ssmBlockList, ssmAllowList);

  // Evento disparado cuando un comando es bloqueado por la política de seguridad.
  // AErrorMessage puede modificarse para personalizar el mensaje devuelto al LLM.
  TAiShellSecurityEvent = procedure(Sender: TObject; const Command: string; const CallId: string; var AErrorMessage: string) of object;

  // Modos soportados (para generar la definici?n del Tool correcta)

  TAiShell = class(TComponent)
  private
    FSession: TInteractiveProcessInfo;
    FTimeOut: Cardinal;
    FShellPath: string;
    FOnCommand: TAiShellCommandEvent;
    FActive: Boolean;
    FEnvironment: TStringList;
    FMaxOutputSize: Integer;
    FOnConsoleLog: TAiShellLogEvent;
    FSecurityMode: TShellSecurityMode;
    FSecurityList: TStringList;
    FOnSecurityViolation: TAiShellSecurityEvent;

    procedure SetActive(const Value: Boolean);
    function GenerateSentinel: string;
    function CleanOutput(const RawOutput, Sentinel: string): string;
    procedure StartSession;
    procedure StopSession;

    // Ejecuci?n de bajo nivel (At?mica)
    function InternalExecuteCommand(const ACommand: string; TimeOutMs: Cardinal): TShellExecutionResult;

    // M?todos espec?ficos por proveedor
    // Decodifica la salida del shell tolerando que NO sea UTF-8.
    function DecodeShellBytes(const ABuffer: TBytes; ACount: Integer): string;
    function ExecuteClaudeAction(const CallId: string; JArgs: TJSONObject): string;
    function ExecuteOpenAIAction(const CallId: string; JArgs: TJSONObject): string;
    function ExecuteGenericAction(const CallId: string; JArgs: TJSONObject): string;
    procedure SetShellPath(const Value: string);
    procedure SetEnvironment(const Value: TStringList);
    procedure SetSecurityList(const Value: TStringList);

    // Devuelve '' si el comando está permitido, o un mensaje de error si está bloqueado.
    // Compara el primer token de CADA tramo del comando (separados por & | ; o
    // salto de linea) contra FSecurityList. En ssmAllowList rechaza ademas las
    // redirecciones y la sustitucion de comandos.
    function CheckSecurity(const ACommand, ACallId: string): string;

    // Handler interno usado por RegisterInFunctions
    procedure OnFunctionAction(Sender: TObject; FunctionAction: TFunctionActionItem;    FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    // --- PUNTO DE ENTRADA ?NICO ---
    // Detecta autom?ticamente el formato del JSON y delega.
    function Execute(const CallId: string; const JsonArguments: string): string; overload;
    function Execute(const CallId: string; JArgs: TJSONObject): string; overload;
    function ExecuteManual(const Command: string): string;

    procedure Restart;

    { Registra la funcion 'bash' en un TAiFunctions para su uso con Ollama
      (y cualquier provider que requiera definicion explicita de herramientas).
      AFunctionName permite personalizar el nombre si el modelo lo requiere. }
    procedure RegisterInFunctions(AFunctions: TAiFunctions;
      const AFunctionName: string = 'bash');

  published
    property Active: Boolean read FActive write SetActive default False;
    // OJO: es un timeout de INACTIVIDAD, no de duracion total. Cada trozo de
    // salida que llega reinicia el reloj, asi que un comando que escribe algo
    // cada segundo puede correr indefinidamente sin caducar; lo que corta es
    // que el comando se quede MUDO este tiempo. Al caducar se reinicia la
    // sesion (se pierden cwd y variables) porque el proceso colgado sigue
    // ocupando el pipe y dejaria el shell inservible.
    property TimeOut: Cardinal read FTimeOut write FTimeOut default 30000;
    property ShellPath: string read FShellPath write SetShellPath;
    property MaxOutputSize: Integer read FMaxOutputSize write FMaxOutputSize default 20000;

    property Environment: TStringList read FEnvironment write SetEnvironment;

    // --- Seguridad ---
    // Modo de filtrado de comandos (ssmNone por defecto = sin restricciones).
    property SecurityMode: TShellSecurityMode read FSecurityMode write FSecurityMode default ssmNone;
    // Lista de comandos para el modo activo.
    //   ssmBlockList: nombres de comandos bloqueados (ej: 'rm', 'del', 'format')
    //   ssmAllowList: nombres de comandos permitidos (ej: 'dir', 'ls', 'echo')
    // Se compara contra el primer token del comando, sin distinguir mayúsculas.
    property SecurityList: TStringList read FSecurityList write SetSecurityList;

    property OnCommand: TAiShellCommandEvent read FOnCommand write FOnCommand;
    property OnConsoleLog: TAiShellLogEvent read FOnConsoleLog write FOnConsoleLog;
    // Evento disparado cuando un comando es rechazado por la política de seguridad.
    property OnSecurityViolation: TAiShellSecurityEvent read FOnSecurityViolation write FOnSecurityViolation;
  end;

procedure Register;

implementation

uses
  uMakerAi.Localization;

procedure Register;
begin
  RegisterComponents('MakerAI', [TAiShell]);
end;

{ TAiShell }

constructor TAiShell.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FTimeOut := 30000;
  FMaxOutputSize := 20000;
  FActive := False;
  FEnvironment := TStringList.Create;
  FSecurityMode := ssmNone;
  FSecurityList := TStringList.Create;
  FSecurityList.CaseSensitive := False;

{$IFDEF MSWINDOWS}
  FShellPath := 'cmd.exe';
{$ENDIF}
{$IFDEF POSIX}
  FShellPath := '/bin/bash';
{$ENDIF}
end;

destructor TAiShell.Destroy;
begin
  StopSession;
  FEnvironment.Free;
  FSecurityList.Free;
  inherited;
end;

procedure TAiShell.SetActive(const Value: Boolean);
begin
  if FActive <> Value then
  begin
    FActive := Value;
    if FActive then
      StartSession
    else
      StopSession;
  end;
end;

procedure TAiShell.SetShellPath(const Value: string);
var
  WasRunning: Boolean;
begin
  // Si el valor es el mismo, no hacemos nada
  if SameText(FShellPath, Value) then
    Exit;

  // Guardamos si estaba corriendo para restaurar el estado
  WasRunning := Assigned(FSession);

  // 1. Matar la sesi?n actual (porque tiene el ejecutable incorrecto)
  StopSession;

  // 2. Actualizar la ruta
  FShellPath := Value;

  // 3. Si estaba corriendo (o Active estaba True), reiniciamos con el nuevo ejecutable
  if WasRunning or FActive then
  begin
    StartSession;
  end;
end;

procedure TAiShell.SetEnvironment(const Value: TStringList);
begin
  FEnvironment.Assign(Value);
end;

procedure TAiShell.SetSecurityList(const Value: TStringList);
begin
  FSecurityList.Assign(Value);
end;

function TAiShell.CheckSecurity(const ACommand, ACallId: string): string;

  // Nombre del comando de un tramo: primer token, sin comillas ni el escape ^
  // de cmd ("d^el" es del), sin ruta ni extension ("/bin/rm", "del.exe").
  function CommandName(const ASegment: string): string;
  var
    LPos: Integer;
  begin
    Result := Trim(ASegment);
    while (Result <> '') and CharInSet(Result[1], ['(', '@']) do
      Result := Trim(Copy(Result, 2, MaxInt));
    LPos := Pos(' ', Result);
    if LPos > 0 then
      Result := Copy(Result, 1, LPos - 1);
    LPos := Pos(#9, Result);
    if LPos > 0 then
      Result := Copy(Result, 1, LPos - 1);
    Result := LowerCase(Result.Replace('"', '').Replace('''', '').Replace('^', ''));
    Result := Result.Replace('\', '/');
    LPos := Result.LastIndexOf('/');
    if LPos >= 0 then
      Result := Result.Substring(LPos + 1);
    for var LExt in ['.exe', '.com', '.cmd', '.bat', '.ps1', '.sh'] do
      if Result.EndsWith(LExt) then
      begin
        Result := Result.Substring(0, Result.Length - LExt.Length);
        Break;
      end;
  end;

  function InList(const AName: string): Boolean;
  var
    I: Integer;
  begin
    Result := False;
    for I := 0 to FSecurityList.Count - 1 do
      if SameText(AName, Trim(FSecurityList[I])) then
        Exit(True);
  end;

var
  LSegments: TArray<string>;
  LSegment, LName: string;
begin
  Result := '';
  if FSecurityMode = ssmNone then
    Exit;

  // Antes solo se miraba el primer token de todo el comando: con
  // ssmAllowList = [dir] pasaba "dir & del /q *", y con ssmBlockList = [del]
  // pasaban "dir & del x" y "d^el x". Ahora se revisa cada tramo.
  if (FSecurityMode = ssmAllowList) and
    (ACommand.Contains('>') or ACommand.Contains('<') or ACommand.Contains('`') or ACommand.Contains('$(')) then
    Result := 'Security violation: redirections and command substitution are not allowed.'
  else
  begin
    LSegments := ACommand.Split(['&', '|', ';', #13, #10]);
    for LSegment in LSegments do
    begin
      if Trim(LSegment) = '' then
        Continue;
      LName := CommandName(LSegment);
      case FSecurityMode of
        ssmBlockList:
          if InList(LName) then
            Result := Format('Security violation: command "%s" is blocked.', [LName]);
        ssmAllowList:
          if not InList(LName) then
            Result := Format('Security violation: command "%s" is not in the allowed list.', [LName]);
      end;
      if Result <> '' then
        Break;
    end;
  end;

  if (Result <> '') and Assigned(FOnSecurityViolation) then
    FOnSecurityViolation(Self, ACommand, ACallId, Result);
end;

procedure TAiShell.StartSession;
begin
  if Assigned(FSession) then
  begin
    if FSession.IsRunning then
      Exit;
    // Sesi?n muerta: limpiar antes de recrear
    StopSession;
  end;
  if Trim(FShellPath) = '' then
    raise Exception.Create(AiStr('tools.shell.path_empty'));
  FSession := TUtilsSystem.StartInteractiveProcess(FShellPath, '', FEnvironment);
end;

procedure TAiShell.StopSession;
begin
  if Assigned(FSession) then
  begin
    TUtilsSystem.StopInteractiveProcess(FSession);
    FSession := nil;
  end;
end;

procedure TAiShell.Restart;
begin
  StopSession;
  if FActive then
    StartSession;
end;

function TAiShell.GenerateSentinel: string;
begin
  Result := 'MKAI_END_' + IntToHex(Random(MaxInt), 8);
end;

function TAiShell.CleanOutput(const RawOutput, Sentinel: string): string;
begin
  Result := StringReplace(RawOutput, Sentinel, '', [rfReplaceAll]);
  Result := Trim(Result);
end;

// =============================================================================
// NUCLEO DE EJECUCI?N (Bajo Nivel)
// =============================================================================
function TAiShell.DecodeShellBytes(const ABuffer: TBytes; ACount: Integer): string;
{$IFDEF MSWINDOWS}
var
  LEnc: TEncoding;
{$ENDIF}
begin
  if ACount <= 0 then
    Exit('');

  // El shell NO siempre habla UTF-8. cmd.exe escribe en la codepage OEM de la
  // consola (cp850 en un Windows en espanol), y TEncoding.UTF8 VALIDA lo que
  // recibe: ante bytes que no son UTF-8 valido lanza EEncodingError en vez de
  // sustituir el caracter. Resultado: TAiShell reventaba en el PRIMER comando
  // en cualquier Windows no ingles, porque hasta el banner de cmd trae acentos.
  // En ingles no se notaba porque la salida es ASCII puro, y en Linux tampoco
  // porque bash si emite UTF-8.
  try
    Result := TEncoding.UTF8.GetString(ABuffer, 0, ACount);
  except
    on EEncodingError do
    begin
{$IFDEF MSWINDOWS}
      LEnc := TEncoding.GetEncoding(GetOEMCP);
      try
        Result := LEnc.GetString(ABuffer, 0, ACount);
      finally
        LEnc.Free;
      end;
{$ELSE}
      Result := TEncoding.ANSI.GetString(ABuffer, 0, ACount);
{$ENDIF}
    end;
  end;
end;

function TAiShell.InternalExecuteCommand(const ACommand: string; TimeOutMs: Cardinal): TShellExecutionResult;
var
  FullCommand, Sentinel: string;
  Buffer: TBytes;
  BytesRead: Integer;
  OutputBuilder, ErrorBuilder: TStringBuilder;
  StopWatch: TStopwatch;
  RawStr: string;

  InputBytes: TBytes;
  RawUtf8: UTF8String;

  IsLinuxStyle: Boolean;
begin
  Result.ExitCode := 0;
  Result.TimedOut := False;
  Result.StdOut := '';
  Result.StdErr := '';

  if not Assigned(FSession) or not FSession.IsRunning then
    StartSession;

  Sentinel := GenerateSentinel;
  OutputBuilder := TStringBuilder.Create;
  ErrorBuilder := TStringBuilder.Create;
  SetLength(Buffer, 4096);

  try
    // -------------------------------------------------------------------------
    // 1. DETERMINAR SINTAXIS SEG?N EL SHELL (NO SEG?N EL SO)
    // -------------------------------------------------------------------------
    // Si el ejecutable contiene 'wsl', 'bash', 'sh' o estamos en POSIX, usamos sintaxis Linux.
    // Si es 'cmd.exe' o 'powershell', usamos sintaxis Windows.
    IsLinuxStyle := False;
{$IFDEF POSIX}
    IsLinuxStyle := True;
{$ENDIF}
    if ContainsText(ExtractFileName(FShellPath), 'wsl') or ContainsText(ExtractFileName(FShellPath), 'bash') or ContainsText(ExtractFileName(FShellPath), 'sh') then
    begin
      IsLinuxStyle := True;
    end;

    if IsLinuxStyle then
    begin
      // Sintaxis Linux: ; para secuencial (o &&), echo $? para exit code
      // Importante: En WSL, el comando debe terminar con salto de linea Linux si es posible,
      // pero el StreamWriter de Delphi se encarga.
      FullCommand := ACommand + '; echo "EC:$? ' + Sentinel + '"' + #10;
    end
    else
    begin
      // Sintaxis Windows CMD: & para secuencial
      FullCommand := ACommand + sLineBreak + '@echo EC:%ERRORLEVEL% ' + Sentinel + sLineBreak;
    end;

    // -------------------------------------------------------------------------
    // 2. CORRECCI?N DE CODIFICACI?N (INPUT)
    // -------------------------------------------------------------------------
    RawUtf8 := UTF8String(FullCommand);
    SetLength(InputBytes, Length(RawUtf8));
    if Length(RawUtf8) > 0 then
      Move(RawUtf8[1], InputBytes[0], Length(RawUtf8));

    FSession.WriteInput(InputBytes[0], Length(InputBytes));

    // -------------------------------------------------------------------------
    // 3. BUCLE DE LECTURA
    // -------------------------------------------------------------------------
    StopWatch := TStopwatch.StartNew;

    while StopWatch.ElapsedMilliseconds < TimeOutMs do
    begin
      // Leer STDOUT
      BytesRead := FSession.ReadOutput(Buffer[0], Length(Buffer));
      if BytesRead > 0 then
      begin
        RawStr := DecodeShellBytes(Buffer, BytesRead);

        OutputBuilder.Append(RawStr);

        if Pos(Sentinel, OutputBuilder.ToString) > 0 then
        begin
          // Drenar STDERR antes de salir. El centinela viaja por STDOUT, y un
          // comando que solo escribe en STDERR (p.ej. 'ls /no-existe') lo suele
          // entregar en el mismo instante: si saliesemos aqui sin mas, el pipe
          // de error no se leeria NUNCA y el error se perderia en silencio.
          repeat
            BytesRead := FSession.ReadError(Buffer[0], Length(Buffer));
            if BytesRead > 0 then
              ErrorBuilder.Append(DecodeShellBytes(Buffer, BytesRead));
          until BytesRead <= 0;

          // Si el comando fallo y aun no hay nada en STDERR, puede venir con
          // unos milisegundos de retraso respecto al centinela: se le da un
          // margen corto. Solo en ese caso, para no anadir latencia a los
          // comandos que salieron bien (que son la mayoria).
          if (ErrorBuilder.Length = 0) and
             (not ContainsText(OutputBuilder.ToString, 'EC:0 ' + Sentinel)) then
          begin
            for var LWait := 1 to 5 do
            begin
              Sleep(15);
              repeat
                BytesRead := FSession.ReadError(Buffer[0], Length(Buffer));
                if BytesRead > 0 then
                  ErrorBuilder.Append(DecodeShellBytes(Buffer, BytesRead));
              until BytesRead <= 0;
              if ErrorBuilder.Length > 0 then
                Break;
            end;
          end;

          Break;
        end;

        StopWatch.Reset;
        StopWatch.Start;
      end;

      // Leer STDERR
      BytesRead := FSession.ReadError(Buffer[0], Length(Buffer));
      if BytesRead > 0 then
      begin
        RawStr := DecodeShellBytes(Buffer, BytesRead);
        ErrorBuilder.Append(RawStr);
      end;

      Sleep(20);
    end;

    if StopWatch.ElapsedMilliseconds >= TimeOutMs then
    begin
      Result.TimedOut := True;
      // Reiniciar la sesion es obligatorio, no opcional: el comando que provoco
      // el timeout SIGUE corriendo y con el pipe tomado, asi que sin esto todos
      // los comandos siguientes caducan tambien y la sesion queda inservible
      // para el resto de la vida del proceso. Verificado en Linux: tras un
      // 'sleep 20' con TimeOut=3s, hasta un 'echo' devolvia timeout.
      // El precio es que se pierden el directorio actual y las variables de la
      // sesion, que es mucho menos malo que un shell muerto.
      Restart;
    end;

    // -------------------------------------------------------------------------
    // 4. PROCESAMIENTO DE SALIDA
    // -------------------------------------------------------------------------
    Result.StdOut := CleanOutput(OutputBuilder.ToString, Sentinel);
    Result.StdErr := ErrorBuilder.ToString;

    // Capturar Exit Code (Windows CMD y Linux/WSL)
    begin
      var
      OutStr := OutputBuilder.ToString;
      var
      P := Pos('EC:', OutStr);
      if P > 0 then
      begin
        var
        CodeStr := Copy(OutStr, P + 3, 5);
        var
        SpacePos := Pos(' ', CodeStr);
        if SpacePos > 0 then
        begin
          CodeStr := Copy(CodeStr, 1, SpacePos - 1);
          Result.ExitCode := StrToIntDef(CodeStr, 0);
          // Limpiamos el artifacto del ExitCode de la salida visual
          Result.StdOut := StringReplace(Result.StdOut, 'EC:' + CodeStr, '', []);
        end;
      end;
    end;

    if Result.StdOut.Length > FMaxOutputSize then
      Result.StdOut := Result.StdOut.Substring(0, FMaxOutputSize) + '... [Truncated]';

    if Assigned(FOnConsoleLog) then
      FOnConsoleLog(Self, ACommand, Result.StdOut, Result.StdErr, Result.ExitCode);

  finally
    OutputBuilder.Free;
    ErrorBuilder.Free;
  end;
end;

// =============================================================================
// DISPATCHER PRINCIPAL (Smart Detection)
// =============================================================================

function TAiShell.Execute(const CallId: string; const JsonArguments: string): string;
var
  JVal: TJSONValue;
  JArgs: TJSONObject;
begin
  JVal := TJSONObject.ParseJSONValue(JsonArguments);
  try
    if not (JVal is TJSONObject) then
      Exit('Error: Invalid JSON arguments.');

    JArgs := TJSONObject(JVal);
    Result := Execute(CallId, JArgs);
  finally
    JVal.Free;
  end;
end;

function TAiShell.Execute(const CallId: string; JArgs: TJSONObject): string;
begin
  // Detecci?n de formato basada en la presencia de campos clave

  // CASO 1: OPENAI (Tiene array 'commands')
  if JArgs.GetValue('commands') is TJSonArray then
  begin
    Result := ExecuteOpenAIAction(CallId, JArgs);
  end
  // CASO 2: CLAUDE (Tiene string 'command' y opcional 'restart')
  else if (JArgs.GetValue('command') <> nil) or (JArgs.GetValue('restart') <> nil) then
  begin
    Result := ExecuteClaudeAction(CallId, JArgs);
  end
  // CASO 3: GENERICO (Fallback a un solo comando 'command' o 'cmd')
  else
  begin
    Result := ExecuteGenericAction(CallId, JArgs);
  end;
end;

// =============================================================================
// IMPLEMENTACIONES ESPEC?FICAS
// =============================================================================

// --- CLAUDE ---
function TAiShell.ExecuteClaudeAction(const CallId: string; JArgs: TJSONObject): string;
var
  Cmd: string;
  ShouldRestart: Boolean;
  ExecRes: TShellExecutionResult;
  Handled: Boolean;
begin
  if JArgs.TryGetValue<Boolean>('restart', ShouldRestart) and ShouldRestart then
  begin
    Restart;
    Exit('Shell session restarted.');
  end;

  if not JArgs.TryGetValue<string>('command', Cmd) then
    Exit('Error: No command provided.');

  Result := CheckSecurity(Cmd, CallId);
  if Result <> '' then
    Exit;

  Handled := False;
  if Assigned(FOnCommand) then
    FOnCommand(Self, Cmd, CallId, ExecRes, Handled);

  if not Handled then
    ExecRes := InternalExecuteCommand(Cmd, FTimeOut);

  // Formato de salida Claude: Texto plano simple
  if ExecRes.TimedOut then
    Result := 'Error: Command timed out.' + sLineBreak + ExecRes.StdOut
  else if ExecRes.StdErr <> '' then
    Result := ExecRes.StdOut + sLineBreak + 'STDERR: ' + ExecRes.StdErr
  else
  begin
    if ExecRes.StdOut = '' then
      Result := '[Command executed successfully]'
    else
      Result := ExecRes.StdOut;
  end;
end;

// --- OPENAI (GPT-5.1 Shell Tool) ---
function TAiShell.ExecuteOpenAIAction(const CallId: string; JArgs: TJSONObject): string;
var
  CommandsArray: TJSonArray;
  OutputObj, ItemOut, OutcomeObj: TJSONObject;
  OutputArray: TJSonArray;
  CmdVal: TJSONValue;
  Cmd: string;
  ExecRes: TShellExecutionResult;
  LocalTimeOut: Cardinal;
  ReqMaxOutput: Integer;
  Handled: Boolean;
  jVal: TJSONValue;
begin
  // Construir el objeto de salida complejo
  OutputObj := TJSONObject.Create;
  try
    OutputObj.AddPair('type', 'shell_call_output');
    OutputObj.AddPair('call_id', CallId);

    // 3. Verificar que existe y NO es TJSONNull

    LocalTimeOut := Self.FTimeOut;

    If JArgs.TryGetValue('timeout_ms', jVal) then
    Begin
      if Assigned(jVal) and not(jVal is TJSONNull) then
      begin
        // Intentar convertir solo si es un valor v?lido
        if not jVal.TryGetValue<Cardinal>(LocalTimeOut) then
          LocalTimeOut := FTimeOut; // Fallback si la conversi?n falla
      end;
    End;

    if JArgs.TryGetValue<Integer>('max_output_length', ReqMaxOutput) then
      OutputObj.AddPair('max_output_length', TJSONNumber.Create(ReqMaxOutput));

    OutputArray := TJSonArray.Create;
    OutputObj.AddPair('output', OutputArray);

    if JArgs.TryGetValue<TJSonArray>('commands', CommandsArray) then
    begin
      for CmdVal in CommandsArray do
      begin
        Cmd := CmdVal.Value;
        ItemOut := TJSONObject.Create;

        var LSecurityError := CheckSecurity(Cmd, CallId);
        if LSecurityError <> '' then
        begin
          ExecRes.StdOut := '';
          ExecRes.StdErr := LSecurityError;
          ExecRes.ExitCode := 1;
          ExecRes.TimedOut := False;
        end
        else
        begin
          Handled := False;
          if Assigned(FOnCommand) then
            FOnCommand(Self, Cmd, CallId, ExecRes, Handled);
          if not Handled then
            ExecRes := InternalExecuteCommand(Cmd, LocalTimeOut);
        end;

        // Estructura espec?fica OpenAI
        ItemOut.AddPair('stdout', ExecRes.StdOut);
        ItemOut.AddPair('stderr', ExecRes.StdErr);

        OutcomeObj := TJSONObject.Create;
        if ExecRes.TimedOut then
          OutcomeObj.AddPair('type', 'timeout')
        else
        begin
          OutcomeObj.AddPair('type', 'exit');
          OutcomeObj.AddPair('exit_code', TJSONNumber.Create(ExecRes.ExitCode));
        end;
        ItemOut.AddPair('outcome', OutcomeObj);

        OutputArray.Add(ItemOut);
      end;
    end;

    // Retornamos JSON Stringificado (OpenAI Chat Component lo parsear? si necesita, o enviar? raw)
    Result := OutputObj.ToJSON;
  finally
    OutputObj.Free;
  end;
end;

// --- GENERIC / FALLBACK ---
function TAiShell.ExecuteGenericAction(const CallId: string; JArgs: TJSONObject): string;
var
  Cmd: string;
  ExecRes: TShellExecutionResult;
  Handled: Boolean;
begin
  // Intenta encontrar 'cmd' o 'command'
  if not JArgs.TryGetValue<string>('command', Cmd) then
    if not JArgs.TryGetValue<string>('cmd', Cmd) then
      Exit('Error: Unknown command format.');

  Result := CheckSecurity(Cmd, CallId);
  if Result <> '' then
    Exit;

  Handled := False;
  if Assigned(FOnCommand) then
    FOnCommand(Self, Cmd, CallId, ExecRes, Handled);

  if not Handled then
    ExecRes := InternalExecuteCommand(Cmd, FTimeOut);

  // Retorna texto plano por defecto
  if ExecRes.StdErr <> '' then
    Result := 'STDOUT: ' + ExecRes.StdOut + sLineBreak + 'STDERR: ' + ExecRes.StdErr
  else
    Result := ExecRes.StdOut;
end;

function TAiShell.ExecuteManual(const Command: string): string;
var
  ExecRes: TShellExecutionResult;
begin
  // 1. Asegurar que la sesi?n est? viva
  if not Active then
    Active := True;

  // 2. Ejecutar directamente (saltando la intercepci?n de seguridad OnCommand)
  // Usamos el mismo TimeOut configurado en el componente
  ExecRes := InternalExecuteCommand(Command, FTimeOut);

  // 3. Formatear el resultado para devolverlo como string
  // (Aunque la UI se actualizar? sola v?a OnConsoleLog)
  if ExecRes.TimedOut then
    Result := 'Error: Command timed out.' + sLineBreak + ExecRes.StdOut
  else if ExecRes.StdErr <> '' then
    Result := ExecRes.StdOut + sLineBreak + 'STDERR: ' + ExecRes.StdErr
  else
    Result := ExecRes.StdOut;
end;

//
// function TAiShell.GetToolDefinition: string;
// begin
// case FToolMode of
// tmClaudeNative:
// Result := Format('{"type": "%s", "name": "bash"}', [FClaudeToolVersion]);
// tmOpenAINative:
// Result := '{"type": "shell"}';
// tmStandard:
// Result := '{ "type": "function", "function": { "name": "bash", "description": "Execute shell commands", "parameters": { "type": "object", "properties": { "command": { "type": "string" } }, "required": ["command"] } } }';
// end;
// end;

// =============================================================================
// REGISTRO EN TAiFunctions
// =============================================================================

procedure TAiShell.OnFunctionAction(Sender: TObject; FunctionAction: TFunctionActionItem;
  FunctionName: string; ToolCall: TAiToolsFunction; var Handled: Boolean);
begin
  // Activar la sesion si no estaba activa
  if not Active then
    Active := True;
  try
    ToolCall.Response := Execute(ToolCall.Id, ToolCall.Arguments);
  except
    on E: Exception do
      ToolCall.Response := 'Shell error: ' + E.ClassName + ': ' + E.Message;
  end;
  Handled := True;
end;

procedure TAiShell.RegisterInFunctions(AFunctions: TAiFunctions;
  const AFunctionName: string = 'bash');
var
  LFunc: TFunctionActionItem;
  LParam: TFunctionParamsItem;
begin
  if not Assigned(AFunctions) then
    Exit;

  // Evitar duplicados
  if AFunctions.Functions.IndexOf(AFunctionName) >= 0 then
    Exit;

  LFunc := AFunctions.Functions.AddFunction(AFunctionName, True, OnFunctionAction);
  LFunc.Description.Text :=
    'Execute a shell command in a persistent session and return its output. ' +
    'The session preserves state between calls (working directory, environment variables). ' +
    'Use this to run system commands, scripts, file operations, or any shell instruction.';

  LParam := LFunc.Parameters.Add;
  LParam.Name := 'command';
  LParam.ParamType := ptString;
  LParam.Required := True;
  LParam.Description.Text := 'The shell command to execute';
end;

end.
