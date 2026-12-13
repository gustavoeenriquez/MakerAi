// =============================================================================
// DEMO C++ 04 - Funciones C++ por MCP
// (version C++Builder del demo Delphi 100-MCPLadera)
// =============================================================================
// Las funciones de la bodega de Cafe La Ladera se publican con MCP (Model
// Context Protocol): cualquier cliente MCP las usa sin saber que son C++.
// El mismo .exe hace los dos papeles:
//
//   MCP.exe --servidor          Servidor MCP por stdio. Es lo que se configura en
//                               Claude Desktop o en Claude Code (ver CLAUDE.md).
//   MCP.exe --protocol stdio    Lo mismo (asi lo arranca InstallMCPFromPPM).
//   MCP.exe                     Chat que lanza el servidor como proceso hijo,
//                               descubre sus herramientas y las usa. Muestra
//                               cada tools/call que viaja por stdio.
//   MCP.exe --http [--port N]   El mismo chat con el transporte HTTP: arranca un
//                               TAiMCPHttpServer en http://127.0.0.1:8390/mcp y se
//                               conecta con tpHttp.
//   MCP.exe --servidor-http [--port N]   Solo el servidor HTTP (Enter para salir).
//
// Regla de stdio: en modo servidor stdout es el canal JSON-RPC. Nada de printf
// ahi; los mensajes van a stderr (Ladera::LogErr).
//
// El chat usa OpenAI por defecto (OPENAI_API_KEY) o --driver Claude, etc.
// El servidor no llama a ningun modelo.
// Empresa, productos, existencias y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.JSON.hpp>
#include <memory>
#pragma hdrstop

#include <uMakerAi.Core.hpp>
#include <uMakerAi.Chat.Messages.hpp>
#include <uMakerAi.Tools.Functions.hpp>
#include <uMakerAi.MCPClient.Core.hpp>
#include <uMakerAi.MCPServer.Core.hpp>
#include <UMakerAi.MCPServer.Stdio.hpp>
#include <UMakerAi.MCPServer.Http.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Core;
using namespace Umakerai::Chat::Messages;
using namespace Umakerai::Tools::Functions;
using namespace Umakerai::Mcpserver::Stdio;
using namespace Umakerai::Mcpserver::Http;
using namespace Umakerai::Chat::Aiconnection;

struct TCafe
{
  const wchar_t* Nombre;
  int Kilos;        // en bodega
  int PrecioKilo;   // COP, precio mayorista base
};

static const TCafe CAFES[] = {
  { L"Huila Reserva", 18, 98000 },
  { L"Nariño Altura", 6, 108000 },
  { L"Sierra Nevada Orgánico", 30, 92000 },
  { L"Descafeinado Suave", 0, 88000 }
};

static const wchar_t* PREGUNTAS[] = {
  L"¿Cuántos kilos de Nariño Altura nos quedan en bodega?",
  L"Un hotel quiere 12 kilos de Huila Reserva. ¿Los tenemos y cuánto le cobramos?",
  L"También pregunta por 5 kilos de Descafeinado Suave."
};

// Sin tildes y en minusculas: el modelo puede escribir "Narino" o "nariño"
static String Normalizar(const String &S)
{
  static const String CON = L"áéíóúüñ";
  static const String SIN = L"aeiouun";
  String R = LowerCase(S.Trim());
  for (int I = 1; I <= R.Length(); I++)
  {
    int P = CON.Pos(R[I]);
    if (P > 0)
      R[I] = SIN[P];
  }
  return R;
}

static const TCafe* BuscarCafe(const String &ANombre)
{
  String Buscado = Normalizar(ANombre);
  if (Buscado.IsEmpty())
    return NULL;
  for (const TCafe &C : CAFES)
  {
    String Nombre = Normalizar(C.Nombre);
    String Primera = Nombre.SubString(1, Nombre.Pos(L" ") - 1);
    if (StartsStr(Buscado, Nombre) || StartsStr(Primera, Buscado))
      return &C;
  }
  return NULL;
}

static String NombresCafes()
{
  String R;
  for (const TCafe &C : CAFES)
    R += (R.IsEmpty() ? L"" : L", ") + String(C.Nombre);
  return R;
}

// -----------------------------------------------------------------------------
// Las funciones de la bodega: las mismas que se usarian dentro de un chat
// -----------------------------------------------------------------------------
class TBodega : public TObject
{
public:
  void __fastcall Inventario(TObject* Sender, TFunctionActionItem* FunctionAction,
    String FunctionName, TAiToolsFunction* ToolCall, bool &Handled)
  {
    Handled = true;
    const TCafe* C = BuscarCafe(ToolCall->Params->Values[L"cafe"]);
    if (!C)
      ToolCall->Response = L"No existe ese café. Cafés de la carta: " + NombresCafes() + L".";
    else if (C->Kilos == 0)
      ToolCall->Response = String(C->Nombre) + L": agotado. Próximo tueste: martes.";
    else
      ToolCall->Response = System::Sysutils::Format(L"%s: %d kg en bodega.", ARRAYOFCONST((String(C->Nombre), C->Kilos)));
  }

  void __fastcall PrecioMayorista(TObject* Sender, TFunctionActionItem* FunctionAction,
    String FunctionName, TAiToolsFunction* ToolCall, bool &Handled)
  {
    Handled = true;
    const TCafe* C = BuscarCafe(ToolCall->Params->Values[L"cafe"]);
    if (!C)
    {
      ToolCall->Response = L"No existe ese café. Cafés de la carta: " + NombresCafes() + L".";
      return;
    }
    int Kilos = StrToIntDef(ToolCall->Params->Values[L"kilos"], 0);
    if (Kilos <= 0)
    {
      ToolCall->Response = L"Los kilos deben ser un número entero mayor que cero.";
      return;
    }
    // Descuento mayorista: 10 % desde 10 kg, 15 % desde 25 kg
    int Descuento = Kilos >= 25 ? 15 : (Kilos >= 10 ? 10 : 0);
    double Bruto = (double)Kilos * C->PrecioKilo;
    double Total = Bruto * (100 - Descuento) / 100;
    ToolCall->Response = System::Sysutils::Format(L"%d kg de %s a %s el kilo = %s; descuento %d %%; total %s.",
      ARRAYOFCONST((Kilos, String(C->Nombre), Pesos(C->PrecioKilo), Pesos(Bruto), Descuento, Pesos(Total))));
  }
};

static void Parametro(TFunctionActionItem* F, const String &ANombre, const String &ADescripcion, TToolsParamType ATipo)
{
  TFunctionParamsItem* P = F->Parameters->Add();
  P->Name = ANombre;
  P->ParamType = ATipo;
  P->Description->Text = ADescripcion;
  P->Required = true;
}

static TAiFunctions* CrearFunciones(TBodega* ABodega)
{
  TAiFunctions* R = new TAiFunctions(NULL);

  TFunctionActionItem* F = R->Functions->Add();
  F->FunctionName = L"inventario";
  F->Description->Text = L"Kilos de un café que hay en la bodega de Café La Ladera.";
  F->OnAction = ABodega->Inventario;
  Parametro(F, L"cafe", L"Nombre del café: " + NombresCafes() + L".", TToolsParamType::ptString);

  F = R->Functions->Add();
  F->FunctionName = L"precio_mayorista";
  F->Description->Text = L"Precio de una venta al por mayor, con el descuento por volumen.";
  F->OnAction = ABodega->PrecioMayorista;
  Parametro(F, L"cafe", L"Nombre del café.", TToolsParamType::ptString);
  Parametro(F, L"kilos", L"Kilos que se van a vender.", TToolsParamType::ptInteger);
  return R;
}

// -----------------------------------------------------------------------------
// Cliente: muestra las llamadas tools/call que viajan al servidor (OnLog del cliente MCP)
// -----------------------------------------------------------------------------
static String JStr(System::Json::TJSONObject* O, const String &AName)
{
  System::Json::TJSONValue* V = O ? O->GetValue(AName) : NULL;
  return V ? V->Value() : String();
}

class TTrafico : public TObject
{
private:
  std::unique_ptr<TStringList> FPendientes;   // ids de tools/call sin respuesta
public:
  TTrafico() : FPendientes(new TStringList()) {}

  // Por HTTP las llamadas en paralelo llegan en hilos distintos: una a la vez
  void __fastcall McpLog(TObject* Sender, const String Msg)
  {
    System::TMonitor::Enter(this);
    try
    {
      // Stdio: 'CLIENT -> SERVER: {...}'. HTTP: 'CLIENT -> SERVER (HTTP POST to url): {...}', y la
      // respuesta puede llegar como evento SSE ('data: {...}'): se toma de la primera { a la ultima }
      bool Envio = StartsStr(L"CLIENT -> SERVER", Msg);
      bool Respuesta = StartsStr(L"SERVER -> CLIENT", Msg);
      int A = Msg.Pos(L"{");
      int B = Msg.LastDelimiter(L"}");
      if ((Envio || Respuesta) && A > 0 && B > A)
      {
        std::unique_ptr<System::Json::TJSONValue> J(System::Json::TJSONObject::ParseJSONValue(Msg.SubString(A, B - A + 1)));
        System::Json::TJSONObject* O = dynamic_cast<System::Json::TJSONObject*>(J.get());
        if (O && Envio && JStr(O, L"method") == L"tools/call")
        {
          System::Json::TJSONObject* Params = dynamic_cast<System::Json::TJSONObject*>(O->GetValue(L"params"));
          System::Json::TJSONValue* Args = Params ? Params->GetValue(L"arguments") : NULL;
          FPendientes->Add(JStr(O, L"id"));
          Log(L"   [MCP] tools/call " + JStr(Params, L"name") + L" " + (Args ? Args->ToString() : String()));
        }
        else if (O && Respuesta && FPendientes->IndexOf(JStr(O, L"id")) >= 0)
        {
          FPendientes->Delete(FPendientes->IndexOf(JStr(O, L"id")));
          String Texto;
          System::Json::TJSONObject* Res = dynamic_cast<System::Json::TJSONObject*>(O->GetValue(L"result"));
          System::Json::TJSONArray* Contenido = Res ? dynamic_cast<System::Json::TJSONArray*>(Res->GetValue(L"content")) : NULL;
          if (Contenido && Contenido->Count > 0)
            Texto = JStr(dynamic_cast<System::Json::TJSONObject*>(Contenido->Items[0]), L"text");
          Log(L"   [MCP] resultado: " + Texto);
        }
      }
    }
    __finally
    {
      System::TMonitor::Exit(this);
    }
  }
};

// -----------------------------------------------------------------------------
// Modo servidor por stdio: lo lanza el cliente MCP (Claude Desktop, Claude Code, el chat)
// -----------------------------------------------------------------------------
static void CorrerServidor()
{
  std::unique_ptr<TBodega> Bodega(new TBodega());
  std::unique_ptr<TAiFunctions> Funciones(CrearFunciones(Bodega.get()));
  std::unique_ptr<TAiMCPStdioServer> Servidor(new TAiMCPStdioServer(NULL));
  Servidor->ServerName = L"ladera";
  Servidor->AiFunctions = Funciones.get();
  Servidor->Start();
  LogErr(L"Servidor MCP de Café La Ladera listo (stdio).");
  Servidor->WaitForInputClosed();   // termina cuando el cliente cierra stdin
  Servidor->Stop();
}

// -----------------------------------------------------------------------------
// Servidor HTTP: las mismas funciones, otro transporte (endpoint /mcp)
// -----------------------------------------------------------------------------
static TAiMCPHttpServer* CrearServidorHttp(TAiFunctions* AFunciones, int APuerto)
{
  TAiMCPHttpServer* S = new TAiMCPHttpServer(NULL);
  S->ServerName = L"ladera";
  S->Port = APuerto;               // Endpoint: '/mcp' por defecto
  S->BindAddress = L"127.0.0.1";   // solo este equipo; en la red, la IP del servidor
  S->AiFunctions = AFunciones;
  S->Start();
  return S;
}

static void CorrerServidorHttp(int APuerto)
{
  std::unique_ptr<TBodega> Bodega(new TBodega());
  std::unique_ptr<TAiFunctions> Funciones(CrearFunciones(Bodega.get()));
  std::unique_ptr<TAiMCPHttpServer> Servidor(CrearServidorHttp(Funciones.get(), APuerto));
  Log(System::Sysutils::Format(L"Servidor MCP de Café La Ladera listo: http://127.0.0.1:%d%s (Enter para salir)",
    ARRAYOFCONST((APuerto, Servidor->Endpoint))));
  String Linea;
  ReadLine(Linea);
  Servidor->Stop();
}

// -----------------------------------------------------------------------------
// Modo cliente: un chat que usa el servidor como herramienta
// -----------------------------------------------------------------------------
static int CorrerCliente(bool AHttp, int APuerto)
{
  String Driver = ArgValue(L"--driver", L"OpenAi");
  String Key = ApiKeyFor(Driver);
  if (FaltaClave(Key))
    return 1;

  std::unique_ptr<TTrafico> Trafico(new TTrafico());
  std::unique_ptr<TBodega> Bodega;
  std::unique_ptr<TAiFunctions> FuncsServidor;
  std::unique_ptr<TAiMCPHttpServer> ServidorHttp;
  if (AHttp)
  {
    // El servidor HTTP corre aqui mismo; en la vida real estaria en otro equipo
    Bodega.reset(new TBodega());
    FuncsServidor.reset(CrearFunciones(Bodega.get()));
    ServidorHttp.reset(CrearServidorHttp(FuncsServidor.get(), APuerto));
  }

  std::unique_ptr<TAiFunctions> Funciones(new TAiFunctions(NULL));
  Funciones->OnLog = Trafico->McpLog;
  TMCPClientItem* Servidor = Funciones->MCPClients->Add();
  Servidor->Name = L"ladera";
  if (AHttp)
  {
    // Cliente HTTP: solo la direccion del servidor
    Servidor->TransportType = TToolTransportType::tpHttp;
    Servidor->Params->Values[L"URL"] = System::Sysutils::Format(L"http://127.0.0.1:%d/mcp", ARRAYOFCONST((APuerto)));
  }
  else
  {
    // El servidor MCP: este mismo .exe con --servidor, como proceso hijo
    Servidor->TransportType = TToolTransportType::tpStdIo;
    Servidor->Params->Values[L"Command"] = ParamStr(0);
    Servidor->Params->Values[L"Arguments"] = L"--servidor";
  }
  Servidor->Enabled = true;
  // TAiFunctions conecta su OnLog al cliente al primer tools/call; aqui desde el arranque
  Servidor->MCPClient->OnLog = Trafico->McpLog;
  if (!(Servidor->MCPClient->Initialize() && Servidor->MCPClient->Available))
  {
    Log(L"No se pudo arrancar el servidor MCP.");
    return 2;
  }

  Log(L"Servidor MCP \"ladera\" (" + (AHttp ? Servidor->Params->Values[L"URL"] : String(L"stdio")) +
    L"). Herramientas que publica:");
  {
    std::unique_ptr<System::Json::TJSONObject> Lista(Servidor->MCPClient->ListTools());
    System::Json::TJSONArray* Tools = Lista ? dynamic_cast<System::Json::TJSONArray*>(Lista->GetValue(L"tools")) : NULL;
    for (int I = 0; Tools && I < Tools->Count; I++)
    {
      System::Json::TJSONObject* T = dynamic_cast<System::Json::TJSONObject*>(Tools->Items[I]);
      Log(L"  - " + JStr(T, L"name") + L": " + JStr(T, L"description"));
    }
  }
  Log();

  std::unique_ptr<TAiChatConnection> Chat(new TAiChatConnection(NULL));
  Chat->DriverName = Driver;
  if (!Key.IsEmpty())
    Chat->Params->Values[L"ApiKey"] = Key;
  Chat->Params->Values[L"Asynchronous"] = L"False";
  Chat->Tool_Active = true;
  Chat->SystemPrompt->Text =
    L"Eres Lucía, la asistente de ventas de Café La Ladera. Para existencias y precios "
    L"mayoristas usa siempre las herramientas de la bodega; no inventes cifras. Responde en "
    L"español, breve (máximo 3 líneas) y en texto plano sin Markdown: la respuesta sale en una consola.";
  // Las herramientas del servidor llegan al modelo junto con las locales
  Chat->AiFunctions = Funciones.get();

  for (const wchar_t* Pregunta : PREGUNTAS)
  {
    Log(String(L"Tú: ") + Pregunta);
    String R = Chat->AddMessageAndRun(Pregunta, L"user", TAiMediaFilesArray());
    if (R.IsEmpty())
      R = L"(sin respuesta) " + Chat->LastError;
    Log(L"Lucía: " + StringReplace(R.Trim(), sLineBreak, String(sLineBreak) + L"       ", TReplaceFlags() << rfReplaceAll));
    Log();
  }
  Chat->AiFunctions = NULL;
  Chat.reset();
  Funciones.reset();   // cierra stdin del hijo: el servidor termina solo
  if (ServidorHttp)
    ServidorHttp->Stop();
  return 0;
}

int main()
{
  InitArgs();
  try
  {
    int Puerto = StrToIntDef(ArgValue(L"--port", L"8390"), 8390);
    // --protocol stdio: el argumento con que TAiFunctions.InstallMCPFromPPM arranca un MCP
    if (HasFlag(L"--servidor") || SameText(ArgValue(L"--protocol", L""), L"stdio"))
    {
      CorrerServidor();   // stdout es del servidor: aqui no se llama a InitConsole
      return 0;
    }
    InitConsole();
    if (HasFlag(L"--servidor-http"))
    {
      CorrerServidorHttp(Puerto);
      return 0;
    }
    return CorrerCliente(HasFlag(L"--http"), Puerto);
  }
  catch (Exception &E)
  {
    LogErr(E.ClassName() + L": " + E.Message);
    return 2;
  }
}
