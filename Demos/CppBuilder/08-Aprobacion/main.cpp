// =============================================================================
// DEMO C++ 08 - El humano en el ciclo, con checkpoints
// (version C++Builder del demo Delphi 103-AprobacionLadera)
// =============================================================================
// Un pedido grande no se despacha sin que lo apruebe el encargado. El grafo se
// detiene en el nodo Aprobar, guarda su estado en disco y el programa termina:
// nada queda esperando en memoria. Horas despues (otra corrida del .exe) llega
// la respuesta del encargado y el grafo sigue donde quedo.
//
//   Cotizar (codigo) -> Aprobar (TAiWaitApprovalTool) -> Decidir (codigo)
//                                                     -> Redactar (TLLMNode)
//
//   - TAiWaitApprovalTool : suspende el grafo y dispara OnSuspend con la pregunta
//                           y el contexto (la cotizacion del blackboard).
//   - TAiFileCheckpointer : guarda el hilo suspendido en checkpoints\.
//   - ResumeThread        : reanuda el hilo con la respuesta humana como Input.
//
// Uso:
//   Aprobacion.exe                       cotiza y queda esperando aprobacion
//   Aprobacion.exe --responder "texto"   el encargado responde; el grafo sigue
//   --driver Claude                      el Redactor con otro proveedor
//
// Requiere la clave del driver (OPENAI_API_KEY por defecto) para el Redactor.
// Empresa, clientes y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.IOUtils.hpp>
#include <memory>
#pragma hdrstop

#include <uMakerAi.Agents.hpp>
#include <uMakerAi.Agents.Checkpoint.hpp>
#include <uMakerAi.Agents.Tools.Approval.hpp>
#include <uMakerAi.Agents.Node.LLM.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"   // drivers para el TLLMNode

using namespace Ladera;
using namespace Umakerai::Agents;
using namespace Umakerai::Agents::Checkpoint;
using namespace Umakerai::Agents::Tools::Approval;
using namespace Umakerai::Agents::Node::Llm;

static const String NODO_APROBACION = L"Aprobar";
static const __int64 TOPE_SIN_APROBACION = 1500000;   // COP: por encima, decide el encargado
static const String PEDIDO = L"Hotel Casa Verde: 25 kilos de Sierra Nevada Orgánico";
static const __int64 PRECIO_KILO = 92000;
static const int KILOS = 25;
static const int DESCUENTO = 15;                       // % desde 25 kg

// Los nodos y los eventos del grafo: metodos __fastcall de una clase
class TVenta : public TObject
{
public:
  bool Suspendido = false;

  void __fastcall Cotizar(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    __int64 Bruto = KILOS * PRECIO_KILO;
    __int64 Total = Bruto * (100 - DESCUENTO) / 100;
    Output = Input + L". Subtotal " + Pesos(Bruto) + L", descuento " + IntToStr(DESCUENTO) +
      L" %, total " + Pesos(Total) + L".";
    Node->Graph->Blackboard->SetString(L"cotizacion", Output);
    Log(L"  [Cotizar] " + Output);
    if (Total > TOPE_SIN_APROBACION)
      Log(L"  [Cotizar] supera " + Pesos(TOPE_SIN_APROBACION) + L": necesita aprobación del encargado");
  }

  // La respuesta humana llega como Input: se arma el pedido de redaccion
  void __fastcall Decidir(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    Log(L"  [Decidir] respuesta del encargado: " + Input.Trim());
    Output = L"Cotización: " + Node->Graph->Blackboard->GetString(L"cotizacion") + sLineBreak +
      L"Respuesta del encargado: " + Input.Trim();
  }

  void __fastcall Suspende(TObject* Sender, const String AThreadID, const String ANodeName,
    const String AReason, const String AContext)
  {
    Suspendido = true;
    Log(L"  [" + ANodeName + L"] " + AReason);
    Log(L"  El grafo se detiene y guarda su estado. Hilo: " + AThreadID);
  }

  void __fastcall SaleNodo(TObject* Sender, TAIAgentsNode* Node)
  {
    if (dynamic_cast<TLLMNode*>(Node))
      Log(L"  [" + Node->Name + L"] " + StringReplace(AdjustLineBreaks(Node->Output.Trim()), sLineBreak,
        String(sLineBreak) + L"  ", TReplaceFlags() << rfReplaceAll));
  }
};

static void Esperar(TAIAgentManager* AGrafo)
{
  while (AGrafo->Busy)
    CheckSynchronize(50);
  CheckSynchronize();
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

    std::unique_ptr<TVenta> Venta(new TVenta());
    std::unique_ptr<TAIAgentManager> Grafo(new TAIAgentManager(NULL));

    // El mismo grafo en las dos corridas: el checkpoint guarda el estado, no el codigo
    Grafo->Name = L"VentaMayorista";
    Grafo->AddNode(L"Cotizar", Venta->Cotizar)
      ->AddNode(NODO_APROBACION, NULL)
      ->AddNode(L"Decidir", Venta->Decidir);

    // Aprobar: suspende el grafo y deja la cotizacion como contexto de la pregunta
    TAIAgentsNode* NodoAprobar = Grafo->FindNode(NODO_APROBACION);
    TAiWaitApprovalTool* Aprobacion = new TAiWaitApprovalTool(NodoAprobar);   // el nodo es su dueño
    Aprobacion->SuspendReason = L"Pedido mayor a " + Pesos(TOPE_SIN_APROBACION) + L": ¿lo apruebas?";
    Aprobacion->ContextKey = L"cotizacion";
    NodoAprobar->Tool = Aprobacion;

    TLLMNode* Redactar = new TLLMNode(Grafo.get());
    Redactar->Name = L"Redactar";
    Redactar->DriverName = Driver;
    Redactar->ApiKey = Key;
    Redactar->SystemPrompt =
      L"Eres Lucía, de Café La Ladera. Con la cotización y la respuesta del encargado, escribe el "
      L"mensaje para el cliente: si aprobó, confirma el pedido con el total y lo que diga el encargado; "
      L"si no, explícalo con amabilidad. Máximo 3 frases, texto plano, sin inventar datos.";
    Grafo->AddNode(Redactar)
      ->AddEdge(L"Cotizar", NODO_APROBACION)
      ->AddEdge(NODO_APROBACION, L"Decidir")
      ->AddEdge(L"Decidir", L"Redactar")
      ->SetEntryPoint(L"Cotizar")
      ->SetFinishPoint(L"Redactar");

    // La suspension va a disco: sobrevive al cierre del programa.
    // TAiFileCheckpointer es un TInterfacedObject: se entrega como interfaz
    // (_di_IAiCheckpointer) y la cuenta de referencias lo libera.
    String Carpeta = System::Ioutils::TPath::Combine(ExtractFilePath(ParamStr(0)), L"checkpoints");
    ForceDirectories(Carpeta);
    _di_IAiCheckpointer Checkpointer;
    (new TAiFileCheckpointer(Carpeta))->GetInterface(Checkpointer);
    Grafo->Checkpointer = Checkpointer;
    Grafo->OnSuspend = Venta->Suspende;
    Grafo->OnExitNode = Venta->SaleNodo;

    String Respuesta = ArgValue(L"--responder", L"");
    System::DynamicArray<String> Pendientes = Grafo->GetActiveThreads();
    if (Respuesta.IsEmpty())
    {
      Log(L"Pedido: " + PEDIDO);
      Grafo->Run(PEDIDO, _di_TAiBlackboardSeed());
      Esperar(Grafo.get());
      if (Venta->Suspendido)
        Log(L"  Checkpoint en checkpoints\\. El programa termina; nada queda esperando en memoria.");
    }
    else if (Pendientes.Length == 0)
      Log(L"No hay pedidos esperando aprobación.");
    else
    {
      Log(L"Hilo recuperado del checkpoint: " + Pendientes[0]);
      if (!Grafo->ResumeThread(Pendientes[0], NODO_APROBACION, Respuesta))
        throw Exception(L"No se pudo reanudar el hilo " + Pendientes[0]);
      Esperar(Grafo.get());
      Log(L"  Pedidos esperando aprobación: " + IntToStr(Grafo->GetActiveThreads().Length));
    }
  }
  catch (Exception &E)
  {
    Log(L"ERROR: " + E.ClassName() + L": " + E.Message);
    return 2;
  }
  return 0;
}
