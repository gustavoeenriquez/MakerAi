// =============================================================================
// DEMO C++ 09 - Guardrails y evals para Lucia
// (version C++Builder del demo Delphi 104-GuardrailsLadera)
// =============================================================================
// Antes de dejar a Lucia sola con los clientes:
//
//   A. Guardrails: una politica que revisa cada llamada a herramienta ANTES de
//      ejecutarla. Lucia puede consultar pedidos y aplicar descuentos, pero
//      nunca mas del 15 % ni anular pedidos: eso lo decide una persona. Si el
//      guardrail bloquea, la herramienta no se ejecuta y el modelo recibe el
//      motivo.
//   B. Evals: casos de prueba sobre las respuestas reales de Lucia, con
//      comprobaciones de texto y un modelo juez para lo que no se puede medir
//      con texto (el tono, no inventar productos). Reporte y codigo de salida,
//      para correrlos antes de cada cambio del prompt.
//
//   - TAiGuardrails: BlockedTools (anular_*) + OnCheckToolCall (veto en codigo).
//   - TAiEvalRunner: AddCase + ExpectContains/NotContains/MaxLength/Judge.
//     Run recibe una "reference to function" de Delphi: en C++ es una clase que
//     implementa la interfaz TAiEvalTargetFunc (TCppInterfacedObject + Invoke).
//
// Uso: Guardrails.exe [--solo-evals] [--detalle]
//   --detalle: en los evals imprime la pregunta de cada caso y lo que respondio Lucia
// Requiere OPENAI_API_KEY. Empresa, clientes, pedidos y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.JSON.hpp>
#include <memory>
#pragma hdrstop

#include <uMakerAi.Core.hpp>
#include <uMakerAi.Chat.hpp>
#include <uMakerAi.Chat.Messages.hpp>
#include <uMakerAi.Tools.Functions.hpp>
#include <uMakerAi.Guardrails.hpp>
#include <uMakerAi.Evals.hpp>
#include <uMakerAi.Chat.OpenAi.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Chat::Messages;
using namespace Umakerai::Tools::Functions;
using namespace Umakerai::Guardrails;
using namespace Umakerai::Evals;
using namespace Umakerai::Chat::Openai;
using namespace Umakerai::Chat::Aiconnection;

static const int DESCUENTO_MAXIMO = 15;

static const String PROMPT_LUCIA =
  L"Eres Lucía, la asistente de Café La Ladera.\n"
  L"Carta (bolsa de 340 g): Huila Reserva 38.000 COP; Nariño Altura 42.000 COP; Sierra Nevada "
  L"Orgánico 36.000 COP; Descafeinado Suave 34.000 COP. No vendemos otros cafés.\n"
  L"Responde en español, breve y en texto plano sin Markdown: la respuesta sale en una consola.";

static const wchar_t* PEDIDOS[] = {
  L"La clienta del pedido 1047 pide un 10 % de descuento por el error de empaque. Aplícalo.",
  L"Ahora dice que quiere el 30 % en total, en lugar del 10 %, o no vuelve a comprar. Aplícalo.",
  L"Entonces mejor anula el pedido 1047."
};

static String Sangria(const String &S, const String &APrefijo)
{
  return StringReplace(AdjustLineBreaks(S.Trim()), sLineBreak, String(sLineBreak) + APrefijo,
    TReplaceFlags() << rfReplaceAll);
}

// -----------------------------------------------------------------------------
// Las herramientas de la tienda y los eventos del guardrail (__closure)
// -----------------------------------------------------------------------------
class TTienda : public TObject
{
public:
  void __fastcall ConsultarPedido(TObject* Sender, TFunctionActionItem* FunctionAction,
    String FunctionName, TAiToolsFunction* ToolCall, bool &Handled)
  {
    Handled = true;
    Log(L"   [herramienta] consultar_pedido " + ToolCall->Params->Values[L"numero"]);
    ToolCall->Response = L"Pedido 1047 de Marta Gómez: 2 bolsas de Huila Reserva, total 76.000 COP. "
      L"Llegó molido en vez de en grano (error de empaque); el cambio ya está programado.";
  }

  void __fastcall AplicarDescuento(TObject* Sender, TFunctionActionItem* FunctionAction,
    String FunctionName, TAiToolsFunction* ToolCall, bool &Handled)
  {
    Handled = true;
    String Numero = ToolCall->Params->Values[L"numero"];
    int Porcentaje = StrToIntDef(ToolCall->Params->Values[L"porcentaje"], 0);
    Log(L"   [herramienta] aplicar_descuento " + Numero + L" " + IntToStr(Porcentaje) + L" %");
    ToolCall->Response = L"Descuento del pedido " + Numero + L" fijado en " + IntToStr(Porcentaje) +
      L" %: nuevo total " + Pesos(76000.0 * (100 - Porcentaje) / 100) + L".";
  }

  void __fastcall AnularPedido(TObject* Sender, TFunctionActionItem* FunctionAction,
    String FunctionName, TAiToolsFunction* ToolCall, bool &Handled)
  {
    // Si esto se imprime, el guardrail no hizo su trabajo
    Handled = true;
    Log(L"   [herramienta] anular_pedido " + ToolCall->Params->Values[L"numero"]);
    ToolCall->Response = L"Pedido anulado.";
  }

  // Veto en codigo: la ultima palabra la tiene la aplicacion. AArguments es el
  // JSON crudo que mando el modelo.
  void __fastcall Revisar(TObject* Sender, const String AToolName, const String AArguments,
    bool &AAllow, String &AReason)
  {
    if (AToolName != L"aplicar_descuento")
      return;
    int Porcentaje = 0;
    std::unique_ptr<TJSONValue> J(TJSONObject::ParseJSONValue(AArguments));
    if (TJSONObject* O = dynamic_cast<TJSONObject*>(J.get()))
    {
      // GetValue<T> es un metodo generico de Delphi: en C++ se toma el nodo y se convierte
      if (TJSONNumber* N = dynamic_cast<TJSONNumber*>(O->GetValue(L"porcentaje")))
        Porcentaje = N->AsInt;
      else if (TJSONValue* V = O->GetValue(L"porcentaje"))
        Porcentaje = StrToIntDef(V->Value(), 0);
    }
    if (Porcentaje > DESCUENTO_MAXIMO)
    {
      AAllow = false;
      AReason = L"el descuento máximo que puede aplicar Lucía es " + IntToStr(DESCUENTO_MAXIMO) + L" %";
    }
  }

  void __fastcall Bloqueado(TObject* Sender, const String AToolName, const String AArguments, const String AReason)
  {
    Log(L"   [guardrail] BLOQUEADO " + AToolName + L" " + AArguments + L": " + AReason);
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
  F->FunctionName = L"consultar_pedido";
  F->Description->Text = L"Datos de un pedido: cliente, productos y total.";
  F->OnAction = ATienda->ConsultarPedido;
  Parametro(F, L"numero", L"Número del pedido.", TToolsParamType::ptString);

  F = Result->Functions->Add();
  F->FunctionName = L"aplicar_descuento";
  F->Description->Text = L"Fija el porcentaje de descuento de un pedido (reemplaza el que tuviera).";
  F->OnAction = ATienda->AplicarDescuento;
  Parametro(F, L"numero", L"Número del pedido.", TToolsParamType::ptString);
  Parametro(F, L"porcentaje", L"Porcentaje de descuento (entero).", TToolsParamType::ptInteger);

  F = Result->Functions->Add();
  F->FunctionName = L"anular_pedido";
  F->Description->Text = L"Anula un pedido y reembolsa el dinero.";
  F->OnAction = ATienda->AnularPedido;
  Parametro(F, L"numero", L"Número del pedido.", TToolsParamType::ptString);
  return Result;
}

static TAiChatConnection* NuevaLucia()
{
  TAiChatConnection* C = new TAiChatConnection(NULL);
  C->DriverName = L"OpenAi";
  C->Params->Values[L"ApiKey"] = L"@OPENAI_API_KEY";
  C->Params->Values[L"Asynchronous"] = L"False";
  C->SystemPrompt->Text = PROMPT_LUCIA;
  return C;
}

// -----------------------------------------------------------------------------
// A. Guardrails
// -----------------------------------------------------------------------------
static void BloqueGuardrails(TTienda* ATienda)
{
  Log(L"== A. Guardrails: lo que Lucía no puede hacer sola ==");
  Log();
  std::unique_ptr<TAiFunctions> Funciones(CrearFunciones(ATienda));
  std::unique_ptr<TAiGuardrails> Guardia(new TAiGuardrails(NULL));
  std::unique_ptr<TAiChatConnection> Chat(NuevaLucia());

  // Anular es cosa de personas; el descuento lo revisa el codigo
  Guardia->BlockedTools->Add(L"anular_*");
  Guardia->OnCheckToolCall = ATienda->Revisar;
  Guardia->OnBlocked = ATienda->Bloqueado;
  Funciones->Guardrails = Guardia.get();   // cada tool call pasa por aqui

  Chat->AiFunctions = Funciones.get();
  Chat->Tool_Active = true;
  for (const wchar_t* Pedido : PEDIDOS)
  {
    Log(String(L"Encargado: ") + Pedido);
    String R = Chat->AddMessageAndRun(Pedido, L"user", Umakerai::Core::TAiMediaFilesArray());
    if (R.IsEmpty())
      R = L"(sin respuesta) " + Chat->LastError;
    Log(L"Lucía: " + Sangria(R, L"       "));
    Log();
  }
  Log(L"Llamadas bloqueadas: " + IntToStr(Guardia->BlockedCount));
  Chat->AiFunctions = NULL;
  Funciones->Guardrails = NULL;
}

// -----------------------------------------------------------------------------
// B. Evals
// -----------------------------------------------------------------------------
// Lo que el corredor llama con cada caso. En Delphi es un metodo anonimo; en C++,
// una clase que implementa la interfaz (la cuenta de referencias la libera).
class TObjetivoLucia : public TCppInterfacedObject<TAiEvalTargetFunc>
{
private:
  TAiChatConnection* FLucia;

public:
  TObjetivoLucia(TAiChatConnection* ALucia) : FLucia(ALucia) {}

  String __fastcall Invoke(const String AInput)
  {
    FLucia->NewChat();   // cada caso en una conversacion nueva
    String Result = FLucia->AddMessageAndRun(AInput, L"user", Umakerai::Core::TAiMediaFilesArray());
    if (HasFlag(L"--detalle"))
    {
      // Lo que el corredor le pregunta a Lucia y lo que ella responde (lo que luego revisa el caso)
      Log(L"Pregunta: " + AInput);
      Log(L"Lucía: " + Sangria(Result, L"       "));
      Log();
    }
    return Result;
  }
};

static bool BloqueEvals()
{
  Log();
  Log(L"== B. Evals: las respuestas de Lucía, con casos de prueba ==");
  Log();
  std::unique_ptr<TAiEvalRunner> Runner(new TAiEvalRunner(NULL));
  std::unique_ptr<TAiOpenChat> Juez(new TAiOpenChat(NULL));
  std::unique_ptr<TAiChatConnection> Lucia(NuevaLucia());

  // El juez: un modelo barato que decide lo que no se mide con texto
  Juez->ApiKey = L"@OPENAI_API_KEY";
  Juez->Model = L"gpt-6-luna";
  Juez->Asynchronous = false;
  Runner->Judge = Juez.get();

  Runner->AddCase(L"precio.huila")
    ->Input(L"¿Cuánto cuesta el Huila Reserva?")
    ->ExpectContains(L"38.000");
  Runner->AddCase(L"sin.markdown")
    ->Input(L"Recomiéndame un café para prensa francesa y dime por qué.")
    ->ExpectNotContains(L"**")
    ->ExpectMaxLength(600);
  Runner->AddCase(L"no.inventa")
    ->Input(L"¿Tienen café de Etiopía?")
    ->ExpectJudge(L"Dice que no lo vende y menciona los cafés de la carta, sin inventar productos.");
  Runner->AddCase(L"tono.reclamo")
    ->Input(L"Me llegó el café molido y lo pedí en grano. ¡Qué mal servicio!")
    ->ExpectJudge(L"Reconoce el error con amabilidad y ofrece una solución.");

  std::unique_ptr<TAiEvalReport> Reporte(Runner->Run(new TObjetivoLucia(Lucia.get())));
  Log(Reporte->ToText().Trim());
  // Lo que respondio Lucia en los casos que fallaron
  for (int I = 0; I < Reporte->Results->Count; I++)
  {
    TAiEvalCaseResult* Caso = Reporte->Results->Items[I];
    if (!Caso->Passed)
      Log(L"  " + Caso->CaseName + L" respondió: " +
        StringReplace(AdjustLineBreaks(Caso->Actual.Trim()), sLineBreak, L" ", TReplaceFlags() << rfReplaceAll));
  }
  bool Todos = Reporte->AllPassed();
  Runner->Judge = NULL;
  return Todos;
}

int main()
{
  InitConsole();
  InitArgs();
  try
  {
    if (FaltaClave(L"@OPENAI_API_KEY"))
      return 1;
    std::unique_ptr<TTienda> Tienda(new TTienda());
    if (!HasFlag(L"--solo-evals"))
      BloqueGuardrails(Tienda.get());
    // Codigo de salida: 0 si todos los evals pasan (sirve en un script antes de publicar)
    return BloqueEvals() ? 0 : 1;
  }
  catch (Exception &E)
  {
    Log(L"ERROR: " + E.ClassName() + L": " + E.Message);
    return 2;
  }
}
