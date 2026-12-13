// =============================================================================
// DEMO C++ 05 - Orquestacion: el pedido de Cafe La Ladera como grafo de agentes
// (version C++Builder del demo Delphi 098-AgentGraphLadera)
// =============================================================================
// Un pedido pasa por varios pasos. Unos pueden ir en paralelo, otros deciden
// el camino. Todo se arma con la API fluida de TAIAgentManager:
//
//   Recibir --+--> Inventario --+
//             +--> Cotizar -----+--> Consolidar (jmAll: espera las 3 ramas)
//             +--> Envio -------+         |
//                                         | expresion: 'faltantes > 0'
//                         +---------------+---------------+
//                         v                               v (fallback)
//                      Avisar                         Despachar
//                         |                    condicional (next_route)
//                         |                  'local' /            \ 'nacional'
//                         |               Mensajero          Transportadora
//                         +-----------------+----------------------+
//                                           v
//                                 Redactor (TLLMNode, jmAny)
//
//   - Fanout    : varios AddEdge desde el mismo nodo = ramas en paralelo.
//   - Join      : SetJoinMode(jmAll) espera todas las ramas.
//   - Blackboard: memoria compartida del grafo (faltantes, total, zona...).
//   - Expresion : AddExpressionEdge evalua contra el blackboard;
//                 AddFallbackEdge es el camino si ninguna se cumple.
//   - Condicional: AddConditionalEdge elige por el valor de 'next_route'.
//   - TLLMNode  : el ultimo nodo es un LLM que redacta el mensaje al cliente
//                 (sin la clave del proveedor, o con --sin-llm, lo redacta el codigo).
//
// Uso: GrafoAgentes.exe [--driver Claude] [--sin-llm]     (OpenAI por defecto)
// Empresa, productos y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.Generics.Collections.hpp>
#include <memory>
#pragma hdrstop

#include <uMakerAi.Agents.hpp>
#include <uMakerAi.Agents.Node.LLM.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"   // drivers para el TLLMNode

using namespace Ladera;
using namespace Umakerai::Agents;
using namespace Umakerai::Agents::Node::Llm;

struct TProducto
{
  const wchar_t* Nombre;
  int Precio, Existencias;
};

static const TProducto CATALOGO[] = {
  { L"Huila Reserva", 38000, 24 },
  { L"Nariño Altura", 42000, 10 },
  { L"Sierra Nevada Orgánico", 36000, 0 },
  { L"Descafeinado Suave", 34000, 15 }
};

// "cantidad producto, cantidad producto | ciudad"
static const wchar_t* PEDIDOS[] = {
  L"2 Huila Reserva, 1 Nariño Altura | Pitalito",
  L"3 Descafeinado Suave | Bogotá",
  L"1 Sierra Nevada Orgánico, 1 Huila Reserva | Medellín"
};

static const String CIUDAD_LOCAL = L"Pitalito";

static const TProducto* BuscarProducto(const String &ANombre)
{
  for (const TProducto &P : CATALOGO)
    if (SameText(P.Nombre, ANombre))
      return &P;
  return NULL;
}

// "2 Huila Reserva" -> cantidad 2, nombre "Huila Reserva"
static void PartirItem(const String &AItem, int &ACantidad, String &ANombre)
{
  String T = AItem.Trim();
  int Espacio = T.Pos(L" ");
  ACantidad = StrToIntDef(T.SubString(1, Espacio - 1), 0);
  ANombre = T.SubString(Espacio + 1, T.Length());
}

static TStringDynArray Partir(const String &S, const String &ASeparador)
{
  return SplitString(S, ASeparador);
}

// -----------------------------------------------------------------------------
// Los nodos del grafo. OnExecute es un __closure: metodos __fastcall de una clase.
// Las ramas corren en hilos del pool: Ladera::Log escribe con candado.
// -----------------------------------------------------------------------------
class TPedido : public TObject
{
public:
  void __fastcall Recibir(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    // Separa productos y ciudad, y los deja en el blackboard para todas las ramas
    TStringDynArray Partes = Partir(Input, L"|");
    Node->Graph->Blackboard->SetString(L"items", Partes[0].Trim());
    Node->Graph->Blackboard->SetString(L"ciudad", Partes[1].Trim());
    Log(L"  [Recibir] productos: " + Partes[0].Trim() + L"  ciudad: " + Partes[1].Trim());
    Output = Input;
  }

  void __fastcall Inventario(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    int Faltantes = 0;
    String Faltan;
    TStringDynArray Items = Partir(Node->Graph->Blackboard->GetString(L"items"), L",");
    for (int I = 0; I < Items.Length; I++)
    {
      int Cant;
      String Nombre;
      PartirItem(Items[I], Cant, Nombre);
      const TProducto* P = BuscarProducto(Nombre);
      if (!P || P->Existencias < Cant)
      {
        Faltantes++;
        Faltan += (Faltan.IsEmpty() ? L"" : L", ") + Nombre;
      }
    }
    Node->Graph->Blackboard->SetInteger(L"faltantes", Faltantes);
    Node->Graph->Blackboard->SetString(L"agotados", Faltan);
    Log(System::Sysutils::Format(L"  [Inventario] faltantes: %d %s", ARRAYOFCONST((Faltantes, Faltan))));
    Output = L"faltantes=" + IntToStr(Faltantes);
  }

  void __fastcall Cotizar(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    int Subtotal = 0;
    TStringDynArray Items = Partir(Node->Graph->Blackboard->GetString(L"items"), L",");
    for (int I = 0; I < Items.Length; I++)
    {
      int Cant;
      String Nombre;
      PartirItem(Items[I], Cant, Nombre);
      if (const TProducto* P = BuscarProducto(Nombre))
        Subtotal += Cant * P->Precio;
    }
    Node->Graph->Blackboard->SetInteger(L"subtotal", Subtotal);
    Log(L"  [Cotizar] subtotal: " + Pesos(Subtotal));
    Output = L"subtotal=" + IntToStr(Subtotal);
  }

  void __fastcall Envio(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    int Costo = SameText(Node->Graph->Blackboard->GetString(L"ciudad"), CIUDAD_LOCAL) ? 5000 : 15000;
    Node->Graph->Blackboard->SetInteger(L"envio", Costo);
    Log(L"  [Envio] costo: " + Pesos(Costo));
    Output = L"envio=" + IntToStr(Costo);
  }

  void __fastcall Consolidar(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    // jmAll: llega aqui una sola vez, cuando las tres ramas terminaron
    TAIBlackboard* BB = Node->Graph->Blackboard;
    int Total = BB->GetInteger(L"subtotal") + BB->GetInteger(L"envio");
    BB->SetInteger(L"total", Total);
    Log(System::Sysutils::Format(L"  [Consolidar] total %s, faltantes %d", ARRAYOFCONST((Pesos(Total), BB->GetInteger(L"faltantes")))));
    Output = Input;
  }

  void __fastcall Avisar(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    TAIBlackboard* BB = Node->Graph->Blackboard;
    Log(L"  [Avisar] no se despacha: falta " + BB->GetString(L"agotados"));
    Output = System::Sysutils::Format(L"Pedido en espera. Productos agotados: %s. Pedido: %s. Ciudad: %s.",
      ARRAYOFCONST((BB->GetString(L"agotados"), BB->GetString(L"items"), BB->GetString(L"ciudad"))));
  }

  void __fastcall Despachar(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    // El link condicional de este nodo lee 'next_route' (su ConditionalKey por defecto)
    String Zona = SameText(Node->Graph->Blackboard->GetString(L"ciudad"), CIUDAD_LOCAL) ? L"local" : L"nacional";
    Node->Graph->Blackboard->SetString(L"next_route", Zona);
    Log(L"  [Despachar] zona: " + Zona);
    Output = Input;
  }

  void __fastcall Mensajero(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    TAIBlackboard* BB = Node->Graph->Blackboard;
    Log(L"  [Mensajero] entrega hoy en " + BB->GetString(L"ciudad"));
    Output = System::Sysutils::Format(L"Pedido confirmado: %s. Total %s con envío. Entrega hoy con mensajero en %s.",
      ARRAYOFCONST((BB->GetString(L"items"), Pesos(BB->GetInteger(L"total")), BB->GetString(L"ciudad"))));
  }

  void __fastcall Transportadora(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    TAIBlackboard* BB = Node->Graph->Blackboard;
    Log(L"  [Transportadora] guía nacional a " + BB->GetString(L"ciudad"));
    Output = System::Sysutils::Format(L"Pedido confirmado: %s. Total %s con envío. Sale por transportadora a %s, llega en 2 a 3 días.",
      ARRAYOFCONST((BB->GetString(L"items"), Pesos(BB->GetInteger(L"total")), BB->GetString(L"ciudad"))));
  }

  void __fastcall RedactarSinLLM(TAIAgentsNode* Node, TAIAgentsNode* BeforeNode, TAIAgentsLink* Link, String Input, String &Output)
  {
    Output = L"Hola, te escribimos de Café La Ladera. " + Input;
  }
};

// Las ramas corren en el pool de hilos; la consola atiende lo sincronizado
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
    bool ConLLM = !HasFlag(L"--sin-llm") &&
      (Key.IsEmpty() || !GetEnvironmentVariable(Key.SubString(2, Key.Length())).IsEmpty());

    std::unique_ptr<TPedido> Pedido(new TPedido());
    std::unique_ptr<TAIAgentManager> Grafo(new TAIAgentManager(NULL));
    // La lista de rutas del condicional: un TDictionary<string, string> de Delphi
    std::unique_ptr<System::Generics::Collections::TDictionary__2<String, String> > Rutas(
      new System::Generics::Collections::TDictionary__2<String, String>(16));   // capacidad inicial
    Grafo->Name = L"PedidoLadera";

    // --- Nodos ---------------------------------------------------------------
    Grafo->AddNode(L"Recibir", Pedido->Recibir)
      ->AddNode(L"Inventario", Pedido->Inventario)
      ->AddNode(L"Cotizar", Pedido->Cotizar)
      ->AddNode(L"Envio", Pedido->Envio)
      ->AddNode(L"Consolidar", Pedido->Consolidar)
      ->AddNode(L"Avisar", Pedido->Avisar)
      ->AddNode(L"Despachar", Pedido->Despachar)
      ->AddNode(L"Mensajero", Pedido->Mensajero)
      ->AddNode(L"Transportadora", Pedido->Transportadora);

    // El ultimo nodo: un LLM que redacta el mensaje al cliente (el grafo es su dueño)
    if (ConLLM)
    {
      TLLMNode* Redactor = new TLLMNode(Grafo.get());
      Redactor->Name = L"Redactor";
      Redactor->DriverName = Driver;
      Redactor->ApiKey = Key;
      Redactor->SystemPrompt =
        L"Eres Lucía, de Café La Ladera. Convierte el estado del pedido en un mensaje de WhatsApp "
        L"para el cliente: cálido, en español, máximo 3 líneas, sin inventar datos.";
      Grafo->AddNode(Redactor);
    }
    else
      Grafo->AddNode(L"Redactor", Pedido->RedactarSinLLM);

    // --- Aristas -------------------------------------------------------------
    // Fanout: tres AddEdge desde Recibir = tres ramas en paralelo
    Grafo->AddEdge(L"Recibir", L"Inventario")
      ->AddEdge(L"Recibir", L"Cotizar")
      ->AddEdge(L"Recibir", L"Envio")
      // Join: las tres ramas llegan a Consolidar, que espera a todas
      ->AddEdge(L"Inventario", L"Consolidar")
      ->AddEdge(L"Cotizar", L"Consolidar")
      ->AddEdge(L"Envio", L"Consolidar")
      ->SetJoinMode(L"Consolidar", TJoinMode::jmAll)
      // Expresion contra el blackboard, con camino por defecto
      ->AddExpressionEdge(L"Consolidar", L"Avisar", L"faltantes > 0")
      ->AddFallbackEdge(L"Consolidar", L"Despachar");

    // Condicional: el valor de 'next_route' elige la rama
    Rutas->Add(L"local", L"Mensajero");
    Rutas->Add(L"nacional", L"Transportadora");
    Grafo->AddConditionalEdge(L"Despachar", L"PorZona", Rutas.get());

    // Todos los finales llegan al Redactor; corre con la primera llegada
    Grafo->AddEdge(L"Avisar", L"Redactor")
      ->AddEdge(L"Mensajero", L"Redactor")
      ->AddEdge(L"Transportadora", L"Redactor")
      ->SetJoinMode(L"Redactor", TJoinMode::jmAny)
      ->SetEntryPoint(L"Recibir")
      ->SetFinishPoint(L"Redactor");

    Log(L"Redactor: " + (ConLLM ? L"TLLMNode (" + Driver + L")" : String(L"código (sin LLM)")));
    Log();

    for (const wchar_t* Texto : PEDIDOS)
    {
      Log(String(L"==== Pedido: ") + Texto + L" " + StringOfChar(L'=', 20));
      // Corrida limpia: blackboard y estado de nodos en cero para cada pedido
      Grafo->Run(Texto, _di_TAiBlackboardSeed());
      Esperar(Grafo.get());
      String Resultado = AdjustLineBreaks(Grafo->FindNode(L"Redactor")->Output.Trim());
      Log(L"  >> " + StringReplace(Resultado, sLineBreak, String(sLineBreak) + L"     ", TReplaceFlags() << rfReplaceAll));
      Log();
    }
  }
  catch (Exception &E)
  {
    Log(E.ClassName() + L": " + E.Message);
    return 1;
  }
  return 0;
}
