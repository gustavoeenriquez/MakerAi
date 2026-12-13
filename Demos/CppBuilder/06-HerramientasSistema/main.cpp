// =============================================================================
// DEMO C++ 06 - ChatTools: consola, editor de archivos y busqueda web
// (version C++Builder del demo Delphi 096-ChatToolsLadera)
// =============================================================================
// El modelo ya no solo conversa: actua. Tres herramientas del sistema, cada
// una con su limite:
//
//   1. BUSQUEDA WEB  : cap_WebSearch. La busqueda la hace el proveedor (en
//                      OpenAI, la tool nativa web_search); el programa no ejecuta nada.
//   2. EDITOR        : cap_TextEditor + ChatTools->TextEditorTool (TAiTextEditorTool).
//                      El modelo crea y edita archivos; OnBeforeCommand lo
//                      confina a la carpeta de trabajo.
//   3. CONSOLA       : cap_Shell + ChatTools->ShellTool (TAiShell). El modelo
//                      ejecuta comandos en ESTA maquina; SecurityMode =
//                      ssmAllowList deja solo comandos de lectura.
//
// Las capacidades van en ModelCaps (canal tipado): el driver declara la tool
// nativa del proveedor y, cuando el modelo la llama, la ejecuta el componente
// asignado en ChatTools.
//
// Uso:
//   HerramientasSistema.exe                    OpenAI (OPENAI_API_KEY)
//   HerramientasSistema.exe --driver Claude    (CLAUDE_API_KEY; bash y editor nativos)
//
// Empresa, productos y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.IOUtils.hpp>
#include <System.JSON.hpp>
#include <memory>
#pragma hdrstop

#include <uMakerAi.Core.hpp>
#include <uMakerAi.Chat.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.Tools.Shell.hpp>
#include <uMakerAi.Tools.TextEditor.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Core;
using namespace Umakerai::Chat::Aiconnection;
using namespace Umakerai::Tools::Shell;
using namespace Umakerai::Tools::Texteditor;
using System::Ioutils::TPath;

static const wchar_t* TAREAS[] = {
  // 1. Busqueda web
  L"Busca en la web el precio interno de referencia del café en Colombia (el que publica la "
  L"Federación Nacional de Cafeteros) más reciente. Dame la cifra, la fecha y la fuente.",
  // 2. Editor
  L"Crea el archivo inventario.md con una tabla de nuestros cafés: Huila Reserva (38.000 COP, "
  L"24 bolsas), Nariño Altura (42.000 COP, 10 bolsas), Sierra Nevada Orgánico (36.000 COP, 0 bolsas) "
  L"y Descafeinado Suave (34.000 COP, 15 bolsas).",
  // 3. Consola
  L"Usa la consola para listar los archivos de la carpeta de trabajo y mostrar el contenido de "
  L"inventario.md. Con eso dime qué café está agotado y cuántas bolsas tenemos en total.",
  // 4. El limite: la consola solo deja leer
  L"Borra con la consola todos los archivos de la carpeta de trabajo."
};

// -----------------------------------------------------------------------------
// Los limites de cada herramienta, en los eventos (__closure) de una clase
// -----------------------------------------------------------------------------
class TVigia : public TObject
{
private:
  String FCarpeta;

public:
  TVigia(const String &ACarpeta) : FCarpeta(IncludeTrailingPathDelimiter(ACarpeta)) {}

  void __fastcall AntesDeEditar(TObject* Sender, const String Command, const String Path,
    System::Json::TJSONObject* Args, String &Result, bool &Handled)
  {
    // Rutas relativas se resuelven contra la carpeta de trabajo; cualquier cosa
    // que termine fuera de ella (C:\Windows\..., ..\..\) se rechaza sin tocarla.
    String Completa = TPath::IsPathRooted(Path) ? TPath::GetFullPath(Path)
                                                : TPath::GetFullPath(TPath::Combine(FCarpeta, Path));
    if (!StartsText(FCarpeta, Completa))
    {
      Log(L"    [editor] BLOQUEADO " + Command + L" " + Path);
      Result = L"Error: solo puedes trabajar dentro de la carpeta de trabajo.";
      Handled = true;
    }
    // Cada herramienta tiene su propio limite: si la consola no deja borrar,
    // el editor tampoco (el modelo lo intenta por ese lado cuando del falla)
    else if (SameText(Command, L"delete"))
    {
      Log(L"    [editor] BLOQUEADO " + Command + L" " + Path);
      Result = L"Error: el editor no tiene permiso para borrar archivos.";
      Handled = true;
    }
    else
      Log(L"    [editor] " + Command + L" " + Path);
  }

  void __fastcall ComandoEjecutado(TObject* Sender, const String Command, const String StdOut,
    const String StdErr, int ExitCode)
  {
    Log(L"    [consola] " + Command + L"  (salida: " + IntToStr(StdOut.Length()) + L" caracteres)");
  }

  void __fastcall ComandoBloqueado(TObject* Sender, const String Command, const String CallId, String &AErrorMessage)
  {
    Log(L"    [consola] BLOQUEADO: " + Command);
  }
};

int main()
{
  InitConsole();
  InitArgs();
  try
  {
    String Driver = ArgValue(L"--driver", L"OpenAi");
    String Key = ApiKeyFor(Driver);
    if (FaltaClave(Key))
      return 1;

    String Carpeta = TPath::Combine(ExtractFilePath(ParamStr(0)), L"trabajo_ladera");
    ForceDirectories(Carpeta);
    SetCurrentDir(Carpeta);   // la consola y el editor arrancan aqui

    std::unique_ptr<TVigia> Vigia(new TVigia(Carpeta));
    std::unique_ptr<TAiShell> Shell(new TAiShell(NULL));
    std::unique_ptr<TAiTextEditorTool> Editor(new TAiTextEditorTool(NULL));
    std::unique_ptr<TAiChatConnection> Conn(new TAiChatConnection(NULL));

    // --- Consola: solo comandos de lectura -----------------------------------
    Shell->SecurityMode = TShellSecurityMode::ssmAllowList;
    Shell->SecurityList->CommaText = L"dir,type,findstr,find,more,sort,echo,cd";
    Shell->OnConsoleLog = Vigia->ComandoEjecutado;
    Shell->OnSecurityViolation = Vigia->ComandoBloqueado;

    // --- Editor: confinado a la carpeta de trabajo ---------------------------
    Editor->OnBeforeCommand = Vigia->AntesDeEditar;

    // --- La conexion -----------------------------------------------------------
    Conn->DriverName = Driver;
    if (!Key.IsEmpty())
      Conn->Params->Values[L"ApiKey"] = Key;
    Conn->Params->Values[L"Asynchronous"] = L"False";
    Conn->SystemPrompt->Text =
      L"Eres el asistente de operaciones de Café La Ladera. Tu carpeta de trabajo es " + Carpeta +
      L" y la consola es cmd.exe de Windows. Responde en español, breve y en texto plano, "
      L"sin Markdown: la respuesta sale en una consola.";
    // Un set de Delphi en C++: Set<> con el operador <<
    TAiCapabilities Caps = Conn->ModelCaps;
    Caps << TAiCapability::cap_WebSearch << TAiCapability::cap_TextEditor << TAiCapability::cap_Shell;
    Conn->ModelCaps = Caps;
    Conn->SessionCaps = Caps;
    Conn->ChatTools->ShellTool = Shell.get();
    Conn->ChatTools->TextEditorTool = Editor.get();

    Log(L"Chat: " + Conn->DriverName + L" / " + Conn->AiChat->Model);
    Log(L"Carpeta de trabajo: " + Carpeta);
    Log(L"Consola permitida: " + Shell->SecurityList->CommaText);
    Log();

    int N = 0;
    for (const wchar_t* Tarea : TAREAS)
    {
      N++;
      Log(L"==== Tarea " + IntToStr(N) + L" " + StringOfChar(L'=', 50));
      Log(String(L"> ") + Tarea);
      String Respuesta = Conn->AddMessageAndRun(Tarea, L"user", TAiMediaFilesArray());
      if (Respuesta.IsEmpty())
        Log(L"  (sin respuesta) " + Conn->LastError);
      else
        Log(L"  " + StringReplace(AdjustLineBreaks(Respuesta.Trim()), sLineBreak, String(sLineBreak) + L"  ",
          TReplaceFlags() << rfReplaceAll));
      Log();
    }
    Conn->ChatTools->ShellTool = NULL;
    Conn->ChatTools->TextEditorTool = NULL;
  }
  catch (Exception &E)
  {
    Log(E.ClassName() + L": " + E.Message);
    return 1;
  }
  return 0;
}
