// =============================================================================
// DEMO C++ 01 - Streaming, prompt de sistema e historial
// (version C++Builder del demo Delphi 094-ChatStreaming)
// =============================================================================
// Tres ideas que todo chat necesita, con la barista virtual de Cafe La Ladera:
//
//   1. PROMPT DE SISTEMA : SystemPrompt fija quien es el asistente, que sabe
//                          (la carta de la tienda) y que reglas sigue.
//   2. STREAMING         : con Asynchronous=True la respuesta llega por pedazos
//                          en OnReceiveData; OnReceiveDataEnd avisa el final.
//   3. HISTORIAL         : Messages guarda la conversacion. Por eso el modelo
//                          entiende "y ese cuanto cuesta?". NewChat la olvida;
//                          Messages->SaveToFile / LoadFromFile la guardan y la
//                          recuperan.
//
// Uso:
//   ChatStreaming.exe                          OpenAI (OPENAI_API_KEY)
//   ChatStreaming.exe --driver Claude          cualquier driver registrado
//   ChatStreaming.exe --driver Ollama --model gemma4
//   ChatStreaming.exe --sin-streaming          misma charla, respuesta completa
//   ChatStreaming.exe --interactivo            charla libre: /nuevo /guardar
//                                              /cargar /historial /salir
//
// Empresa, productos y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.Diagnostics.hpp>
#include <System.JSON.hpp>
#include <System.Net.HttpClient.hpp>
#include <memory>
#pragma hdrstop

#include <uMakerAi.Chat.hpp>
#include <uMakerAi.Chat.Messages.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
// Sin esta linea el enlazador deja fuera la unidad que registra los drivers
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Chat;
using namespace Umakerai::Chat::Messages;
using namespace Umakerai::Chat::Aiconnection;

static const String ARCHIVO_HISTORIAL = L"historial_ladera.json";

static const String PROMPT_SISTEMA =
  L"Eres Lucía, la barista virtual de Café La Ladera, una tienda de café de especialidad colombiano.\n"
  L"Carta (bolsa de 340 g): Huila Reserva 38.000 COP (panela, frutos rojos); "
  L"Nariño Altura 42.000 COP (cítricos, caramelo); Sierra Nevada Orgánico 36.000 COP "
  L"(chocolate amargo, nuez); Descafeinado Suave 34.000 COP (cacao suave).\n"
  L"Reglas: responde en español, cálido y breve (máximo 4 líneas), en texto plano sin Markdown. "
  L"Solo hablas de café y de la tienda; si te preguntan otra cosa, vuelve con amabilidad al café. "
  L"No inventes productos ni precios fuera de la carta.";

// -----------------------------------------------------------------------------
// Recibe los eventos del chat. Los eventos de MakerAI son "of object" en Delphi:
// en C++ son __closure y se asignan con metodos __fastcall de una clase.
// -----------------------------------------------------------------------------
class TOyente : public TObject
{
private:
  std::unique_ptr<System::Syncobjs::TEvent> FFin;
  String FError;
  bool FPrimerPedazo;
  System::Diagnostics::TStopwatch FReloj;
  __int64 FMsPrimerPedazo;

public:
  TOyente() : FFin(new System::Syncobjs::TEvent(NULL, true, false, L"", false)), FPrimerPedazo(true), FMsPrimerPedazo(0) {}

  void Preparar()
  {
    FError = L"";
    FPrimerPedazo = true;
    FMsPrimerPedazo = 0;
    FFin->ResetEvent();
    FReloj = System::Diagnostics::TStopwatch::StartNew();
  }

  // Cada pedazo se escribe apenas llega. Puede llegar desde el hilo de la peticion HTTP:
  // Ladera::Write escribe con candado.
  void __fastcall AlRecibir(TObject* const Sender, TAiChatMessage* aMsg, System::Json::TJSONObject* aResponse,
    String aRole, String aText)
  {
    if (aText.IsEmpty())
      return;
    if (FPrimerPedazo)
    {
      FPrimerPedazo = false;
      FMsPrimerPedazo = FReloj.ElapsedMilliseconds;
    }
    Write(aText);
  }

  void __fastcall AlTerminar(TObject* const Sender, TAiChatMessage* aMsg, System::Json::TJSONObject* aResponse,
    String aRole, String aText)
  {
    FFin->SetEvent();
  }

  void __fastcall AlFallar(TObject* Sender, const String ErrorMsg, Exception* AException,
    const System::Net::Httpclient::_di_IHTTPResponse AResponse)
  {
    FError = ErrorMsg;
    FFin->SetEvent();
  }

  // Hay drivers que entregan los eventos con TThread::Queue: en una consola el hilo
  // principal tiene que atenderlos con CheckSynchronize mientras espera.
  bool Esperar()
  {
    while (FFin->WaitFor(0) != System::Types::TWaitResult::wrSignaled)
      CheckSynchronize(50);
    return FError.IsEmpty();
  }

  String Error() const { return FError; }
  __int64 MsPrimerPedazo() const { return FMsPrimerPedazo; }
};

static TAiChatConnection* Conn = NULL;
static TOyente* Oyente = NULL;
static bool Streaming = true;

static void Preguntar(const String &APregunta)
{
  Log(L"Tú: " + APregunta);
  Write(L"Lucía: ");
  if (Streaming)
  {
    Oyente->Preparar();
    Conn->AddMessageAndRun(APregunta, L"user", TAiMediaFilesArray());   // vuelve enseguida
    if (!Oyente->Esperar())
      Log(L"[error] " + Oyente->Error());
    else
    {
      Log();
      Log(Format(L"  (primer pedazo a los %d ms)", ARRAYOFCONST(((int)Oyente->MsPrimerPedazo()))));
    }
  }
  else
  {
    System::Diagnostics::TStopwatch Reloj = System::Diagnostics::TStopwatch::StartNew();
    String Respuesta = Conn->AddMessageAndRun(APregunta, L"user", TAiMediaFilesArray());   // bloquea hasta el final
    if (Respuesta.IsEmpty())
      Log(L"[error] " + Conn->LastError);
    else
    {
      Log(Respuesta.Trim());
      Log(Format(L"  (respuesta completa a los %d ms)", ARRAYOFCONST(((int)Reloj.ElapsedMilliseconds))));
    }
  }
  Log();
}

static void MostrarHistorial()
{
  Log(Format(L"--- Historial: %d mensajes ---", ARRAYOFCONST((Conn->Messages->Count))));
  for (int I = 0; I < Conn->Messages->Count; I++)
  {
    TAiChatMessage* M = Conn->Messages->Items[I];
    String Texto = UnaLinea(M->Prompt, 70);
    Log(Format(L"  %d. %-9s %s", ARRAYOFCONST((I + 1, M->Role, Texto))));
  }
  Log(Format(L"  Tokens: %d de entrada, %d de salida", ARRAYOFCONST((Conn->Prompt_tokens, Conn->Completion_tokens))));
  Log();
}

static void CharlaGuiada()
{
  Titulo(L"1. Prompt de sistema");
  Log(L"SystemPrompt:");
  Log(L"  " + StringReplace(Conn->SystemPrompt->Text.Trim(), sLineBreak, String(sLineBreak) + L"  ",
    TReplaceFlags() << rfReplaceAll));
  Log();
  Preguntar(L"Hola, ¿qué café me recomiendas si me gusta el chocolate?");

  Titulo(L"2. Las reglas se cumplen");
  Preguntar(L"¿Me ayudas con la tarea de matemáticas?");

  Titulo(L"3. Historial: el modelo recuerda");
  Preguntar(L"¿Y cuánto cuestan dos bolsas de ese?");
  MostrarHistorial();

  Titulo(L"4. Guardar, olvidar y recuperar");
  Conn->Messages->SaveToFile(ARCHIVO_HISTORIAL);
  Log(L"Historial guardado en " + ARCHIVO_HISTORIAL);
  Conn->NewChat();
  Log(Format(L"NewChat: el historial queda con %d mensajes.", ARRAYOFCONST((Conn->Messages->Count))));
  Log();
  Preguntar(L"¿Qué café te pregunté hace un momento?");

  Conn->NewChat();
  Conn->Messages->LoadFromFile(ARCHIVO_HISTORIAL);
  Log(Format(L"Historial cargado de %s: %d mensajes.", ARRAYOFCONST((ARCHIVO_HISTORIAL, Conn->Messages->Count))));
  Log();
  Preguntar(L"¿Qué café te pregunté hace un momento?");
}

static void CharlaLibre()
{
  Log(L"Escribe tu pregunta. Comandos: /nuevo /guardar /cargar /historial /salir");
  Log();
  String Linea;
  while (true)
  {
    Write(L"> ");
    if (!ReadLine(Linea) || SameText(Linea, L"/salir"))
      break;
    if (Linea.IsEmpty())
      continue;
    if (SameText(Linea, L"/nuevo"))
    {
      Conn->NewChat();
      Log(L"Conversación nueva.");
      Log();
    }
    else if (SameText(Linea, L"/guardar"))
    {
      Conn->Messages->SaveToFile(ARCHIVO_HISTORIAL);
      Log(L"Guardado en " + ARCHIVO_HISTORIAL);
      Log();
    }
    else if (SameText(Linea, L"/cargar"))
    {
      if (FileExists(ARCHIVO_HISTORIAL))
      {
        Conn->NewChat();
        Conn->Messages->LoadFromFile(ARCHIVO_HISTORIAL);
        Log(Format(L"Cargados %d mensajes.", ARRAYOFCONST((Conn->Messages->Count))));
      }
      else
        Log(L"No hay historial guardado todavía.");
      Log();
    }
    else if (SameText(Linea, L"/historial"))
      MostrarHistorial();
    else
      Preguntar(Linea);
  }
}

int main()
{
  InitConsole();
  InitArgs();
  std::unique_ptr<TOyente> OyentePtr(new TOyente());
  std::unique_ptr<TAiChatConnection> ConnPtr(new TAiChatConnection(NULL));
  Oyente = OyentePtr.get();
  Conn = ConnPtr.get();
  try
  {
    String Driver = ArgValue(L"--driver", L"OpenAi");
    String Model = ArgValue(L"--model", L"");
    String Key = ApiKeyFor(Driver);
    if (FaltaClave(Key))
    {
      Log(L"Defínela o usa --driver Ollama.");
      return 1;
    }
    Streaming = !HasFlag(L"--sin-streaming");

    Conn->DriverName = Driver;
    if (!Model.IsEmpty())
      Conn->Model = Model;
    if (!Key.IsEmpty())
      Conn->Params->Values[L"ApiKey"] = Key;
    Conn->Params->Values[L"Asynchronous"] = BoolToStr(Streaming, true);
    Conn->Tool_Active = false;   // esta charla no usa herramientas
    Conn->SystemPrompt->Text = PROMPT_SISTEMA;
    Conn->OnReceiveData = Oyente->AlRecibir;
    Conn->OnReceiveDataEnd = Oyente->AlTerminar;
    Conn->OnError = Oyente->AlFallar;

    Log(Format(L"Chat: %s / %s, %s", ARRAYOFCONST((Conn->DriverName, Conn->AiChat->Model,
      Streaming ? String(L"con streaming") : String(L"sin streaming")))));
    Log();

    if (HasFlag(L"--interactivo"))
      CharlaLibre();
    else
      CharlaGuiada();
  }
  catch (Exception &E)
  {
    Log(E.ClassName() + L": " + E.Message);
    return 1;
  }
  return 0;
}
