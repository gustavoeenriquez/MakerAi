// =============================================================================
// DEMO C++ 02 - Herramientas: el modelo llama funciones escritas en C++
// (version C++Builder de la consola FuncionesLadera, Demos/Libro/cap11-herramientas)
// =============================================================================
// Dos funciones de la tienda, declaradas en un TAiFunctions:
//   consultar_inventario(cafe)              -> bolsas disponibles
//   calcular_total(cafe, bolsas, ciudad)    -> subtotal, envio y total
// El modelo lee las descripciones, decide cuando llamarlas y con que argumentos;
// cada OnAction hace el trabajo y devuelve el resultado en ToolCall->Response.
//
// A. Las mismas preguntas SIN herramientas (Tool_Active = false): el modelo adivina o se disculpa.
// B. Con herramientas: cada llamada se imprime; al final, el historial con los mensajes 'tool'.
//
// Uso: Funciones.exe [--driver Claude] [--model X]     (OpenAI por defecto)
// Empresa, productos y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <memory>
#pragma hdrstop

#include <uMakerAi.Core.hpp>
#include <uMakerAi.Chat.hpp>
#include <uMakerAi.Chat.Messages.hpp>
#include <uMakerAi.Tools.Functions.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Chat::Messages;
using namespace Umakerai::Tools::Functions;
using namespace Umakerai::Chat::Aiconnection;

static const String PROMPT_SISTEMA =
  L"Eres Lucía, la barista virtual de Café La Ladera, una tienda de café de especialidad colombiano.\n"
  L"Carta (bolsa de 340 g): Huila Reserva 38.000 COP; Nariño Altura 42.000 COP; Sierra Nevada Orgánico 36.000 COP; "
  L"Descafeinado Suave 34.000 COP.\n"
  L"Tienes herramientas: consultar_inventario para saber cuántas bolsas hay de un café, y calcular_total para "
  L"cotizar un pedido con su envío. Úsalas en vez de adivinar; si un café está agotado, dilo y ofrece otro.\n"
  L"Responde en español, breve.";

static const wchar_t* PREGUNTAS[] = {
  L"¿Cuántas bolsas de Sierra Nevada Orgánico les quedan?",
  L"Quiero 2 bolsas de Huila Reserva para Pitalito. ¿Cuánto pago en total?"
};

// El inventario de hoy (ficticio). En una app real: la base de datos.
static int BolsasDe(const String &ACafe)
{
  if (ACafe.Pos(L"Huila")) return 24;
  if (ACafe.Pos(L"Nari")) return 10;
  if (ACafe.Pos(L"Sierra")) return 0;
  if (ACafe.Pos(L"Descaf")) return 15;
  return -1;
}

static int PrecioDe(const String &ACafe)
{
  if (ACafe.Pos(L"Huila")) return 38000;
  if (ACafe.Pos(L"Nari")) return 42000;
  if (ACafe.Pos(L"Sierra")) return 36000;
  if (ACafe.Pos(L"Descaf")) return 34000;
  return 0;
}

// -----------------------------------------------------------------------------
// Los manejadores de las funciones. OnAction es un __closure: metodos __fastcall
// de una clase. El modelo puede pedir varias herramientas a la vez y llegar en
// hilos distintos: Ladera::Log escribe con candado.
// -----------------------------------------------------------------------------
class TTienda : public TObject
{
public:
  int Llamadas;
  TTienda() : Llamadas(0) {}

  void __fastcall ConsultarInventario(TObject* Sender, TFunctionActionItem* FunctionAction,
    String FunctionName, TAiToolsFunction* ToolCall, bool &Handled)
  {
    Handled = true;                                   // la aplicacion atendio la llamada
    System::Syncobjs::TInterlocked::Increment(Llamadas);
    String Cafe = ToolCall->Params->Values[L"cafe"];  // los argumentos, ya parseados
    int Bolsas = BolsasDe(Cafe);
    if (Bolsas < 0)
      ToolCall->Response = L"No existe ese café en la carta.";
    else
      ToolCall->Response = Format(L"%s: %d bolsas de 340 g disponibles.", ARRAYOFCONST((Cafe, Bolsas)));
    Log(L"   [herramienta] consultar_inventario(cafe=" + Cafe + L")   argumentos crudos: " + ToolCall->Arguments +
      L"\n   [herramienta]   -> " + ToolCall->Response);
  }

  void __fastcall CalcularTotal(TObject* Sender, TFunctionActionItem* FunctionAction,
    String FunctionName, TAiToolsFunction* ToolCall, bool &Handled)
  {
    Handled = true;
    System::Syncobjs::TInterlocked::Increment(Llamadas);
    String Cafe = ToolCall->Params->Values[L"cafe"];
    int Bolsas = StrToIntDef(ToolCall->Params->Values[L"bolsas"], 0);
    String Ciudad = ToolCall->Params->Values[L"ciudad"];
    int Subtotal = PrecioDe(Cafe) * Bolsas;
    int Envio = SameText(Ciudad, L"Pitalito") ? 5000 : 12000;
    ToolCall->Response = Format(L"%d x %s = %d COP; envío a %s: %d COP; total: %d COP.",
      ARRAYOFCONST((Bolsas, Cafe, Subtotal, Ciudad, Envio, Subtotal + Envio)));
    Log(Format(L"   [herramienta] calcular_total(cafe=%s, bolsas=%d, ciudad=%s)", ARRAYOFCONST((Cafe, Bolsas, Ciudad))) +
      L"\n   [herramienta]   -> " + ToolCall->Response);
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

static TAiFunctions* CrearFunciones(TTienda* ATienda)
{
  TAiFunctions* Result = new TAiFunctions(NULL);

  TFunctionActionItem* F = Result->Functions->Add();
  F->FunctionName = L"consultar_inventario";
  F->Description->Text = L"Cuántas bolsas de 340 g hay disponibles de un café de la carta.";
  F->OnAction = ATienda->ConsultarInventario;
  Parametro(F, L"cafe", L"Nombre del café tal como está en la carta.", TToolsParamType::ptString);

  F = Result->Functions->Add();
  F->FunctionName = L"calcular_total";
  F->Description->Text = L"Cotiza un pedido de un café: precio por las bolsas más el envío a la ciudad. "
    L"Devuelve subtotal, envío y total en COP.";
  F->OnAction = ATienda->CalcularTotal;
  Parametro(F, L"cafe", L"Nombre del café tal como está en la carta.", TToolsParamType::ptString);
  Parametro(F, L"bolsas", L"Número de bolsas de 340 g.", TToolsParamType::ptInteger);
  Parametro(F, L"ciudad", L"Ciudad de entrega en Colombia.", TToolsParamType::ptString);
  return Result;
}

static void Charla(TAiChatConnection* Conn)
{
  for (const wchar_t* Pregunta : PREGUNTAS)
  {
    Log(String(L"Tú: ") + Pregunta);
    int Antes = Conn->Total_tokens;
    String R = Conn->AddMessageAndRun(Pregunta, L"user", TAiMediaFilesArray());
    if (R.IsEmpty())
      Log(L"[error] " + Conn->LastError);
    else
      Log(L"Lucía: " + R.Trim());
    Log(Format(L"   (%d tokens en este turno)", ARRAYOFCONST((Conn->Total_tokens - Antes))));
    Log();
  }
}

static void MostrarHistorial(TAiChatConnection* Conn)
{
  Log(Format(L"--- Historial: %d mensajes ---", ARRAYOFCONST((Conn->Messages->Count))));
  for (int I = 0; I < Conn->Messages->Count; I++)
  {
    TAiChatMessage* M = Conn->Messages->Items[I];
    String Texto = UnaLinea(M->Prompt, 72);
    if (Texto.IsEmpty() && !M->ToolCallId.IsEmpty())
      Texto = L"(llamada a herramienta)";
    Log(Format(L"  %d. %-9s %s", ARRAYOFCONST((I + 1, M->Role, Texto))));
  }
  Log();
}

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

    std::unique_ptr<TTienda> Tienda(new TTienda());
    std::unique_ptr<TAiFunctions> Funciones(CrearFunciones(Tienda.get()));
    std::unique_ptr<TAiChatConnection> Conn(new TAiChatConnection(NULL));
    Conn->DriverName = Driver;
    String Model = ArgValue(L"--model", L"");
    if (!Model.IsEmpty())
      Conn->Model = Model;
    if (!Key.IsEmpty())
      Conn->Params->Values[L"ApiKey"] = Key;
    Conn->Params->Values[L"Asynchronous"] = L"False";
    Conn->SystemPrompt->Text = PROMPT_SISTEMA;
    Log(L"Chat: " + Conn->DriverName + L" / " + Conn->AiChat->Model);
    Log();

    Titulo(L"A. Sin herramientas: el modelo no tiene cómo saberlo");
    Conn->Tool_Active = false;                       // las funciones no se declaran
    Charla(Conn.get());

    Titulo(L"B. Con herramientas: el modelo pregunta y la aplicación responde");
    Conn->NewChat();
    Conn->AiFunctions = Funciones.get();             // el catalogo de herramientas
    Conn->Tool_Active = true;                        // se declaran al modelo
    Charla(Conn.get());
    Log(Format(L"Llamadas a herramientas: %d", ARRAYOFCONST((Tienda->Llamadas))));
    Log();
    MostrarHistorial(Conn.get());
    Conn->AiFunctions = NULL;
  }
  catch (Exception &E)
  {
    Log(E.ClassName() + L": " + E.Message);
    return 1;
  }
  return 0;
}
