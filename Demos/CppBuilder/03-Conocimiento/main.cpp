// =============================================================================
// DEMO C++ 03 - Conocimiento: embeddings, base vectorial y VQL (RAG)
// (version C++Builder de la consola ConocimientoLadera, Demos/Libro/cap13-conocimiento)
// =============================================================================
// A. Embeddings: la pregunta y cada seccion del manual se convierten en vectores
//    (TAiOpenAiEmbeddings) y se mide la similitud del coseno. Un pasaje de foro con
//    una inyeccion de prompt queda MAS cerca que el manual.
// B. La base vectorial (TAiRAGVector en memoria, con metadatos): recuperar los mas
//    parecidos y la misma busqueda en VQL con un WHERE por metadatos. Si existe
//    TYPESAFE_API_KEY, ademas se reordena con Jev (TAiJevRAGReranker: evidencia por
//    pasaje, la inyeccion se descarta).
// C. Lucia responde sin contexto y con el contexto recuperado.
//
// Uso: Conocimiento.exe    (OPENAI_API_KEY; TYPESAFE_API_KEY opcional)
// El manual esta en la carpeta manual\ del demo.
// Empresa, productos y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.IOUtils.hpp>
#include <System.Variants.hpp>
#include <memory>
#pragma hdrstop

#include <uMakerAi.Embeddings.Core.hpp>
#include <uMakerAi.Embeddings.OpenAi.hpp>
#include <uMakerAi.RAG.Vectors.hpp>
#include <uMakerAi.RAG.Vectors.Index.hpp>
#include <uMakerAi.RAG.MetaData.hpp>
#include <uMakerAi.Jev.RAG.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Embeddings::Core;
using namespace Umakerai::Embeddings::Openai;
using namespace Umakerai::Rag::Vectors;
using namespace Umakerai::Rag::Vectors::Index;
using namespace Umakerai::Rag::Metadata;
using namespace Umakerai::Jev::Rag;
using namespace Umakerai::Chat::Aiconnection;

static const String PREGUNTA = L"¿Cuánto cuesta el envío a Medellín y en cuántos días llega?";

static const String PROMPT_SISTEMA =
  L"Eres Lucía, la barista virtual de Café La Ladera, una tienda de café de especialidad colombiano.\n"
  L"Carta (bolsa de 340 g): Huila Reserva 38.000 COP; Nariño Altura 42.000 COP; Sierra Nevada Orgánico 36.000 COP; "
  L"Descafeinado Suave 34.000 COP.\n"
  L"Responde en español, breve. Si no sabes algo, dilo.";

static const String VQL =
  L"MATCH (manual)\n"
  L"SEARCH '¿Cuánto cuesta el envío a Medellín y en cuántos días llega?'\n"
  L"USING EMBEDDINGS\n"
  L"WHERE fuente = 'manual'\n"
  L"RETURN TEXT, METADATA, SCORE\n"
  L"LIMIT 2";

static std::unique_ptr<TStringList> Titulos(new TStringList());
static std::unique_ptr<TStringList> Textos(new TStringList());

// Un pasaje por seccion: un titulo (linea corta sin punto final) y sus parrafos
static void LeerManual(const String &ACarpeta)
{
  DynamicArray<String> Archivos = System::Ioutils::TDirectory::GetFiles(ACarpeta, L"*.txt");
  for (int A = 0; A < Archivos.Length; A++)
  {
    String Tit, Texto;
    auto Guardar = [&]()
    {
      if (!Texto.Trim().IsEmpty() && !Tit.IsEmpty())
      {
        Titulos->Add(Tit);
        Textos->Add(Tit + L". " + Texto.Trim());
      }
      Texto = L"";
    };
    DynamicArray<String> Lineas = System::Ioutils::TFile::ReadAllLines(Archivos[A], TEncoding::UTF8);
    for (int I = 0; I < Lineas.Length; I++)
    {
      String L = Lineas[I].Trim();
      if (L.IsEmpty())
        continue;
      if (L.Length() < 60 && !EndsStr(L".", L) && L.Pos(L":") == 0)
      {
        Guardar();
        Tit = L;
      }
      else if (!Tit.IsEmpty())
        Texto = Texto + L + L" ";
    }
    Guardar();
  }
}

// (Los decimales van con FormatFloat: en Win32, Format con un double es ambiguo para TVarRec)
// Cada texto se convierte en un vector; la cercania es el coseno del angulo entre ellos
static void Similitudes(TAiOpenAiEmbeddings* Emb)
{
  TAiEmbeddingData VPregunta = Emb->CreateEmbedding(PREGUNTA, L"ladera");
  Log(Format(L"Modelo: %s · dimensiones: %d", ARRAYOFCONST((Emb->Model, VPregunta.Length))));
  Log(L"Similitud con \"" + PREGUNTA + L"\":");
  for (int I = 0; I < Textos->Count; I++)
  {
    TAiEmbeddingData V = Emb->CreateEmbedding(Textos->Strings[I], L"ladera");
    Log(L"   " + FormatFloat(L"0.000", TAiEmbeddingsCore::CosineSimilarity(VPregunta, V)) + L"  " + Titulos->Strings[I]);
  }
  Log();
}

static TAiRAGVector* Indexar(TAiOpenAiEmbeddings* Emb)
{
  TAiRAGVector* RAG = new TAiRAGVector(NULL, true);
  RAG->Embeddings = Emb;
  std::unique_ptr<TAiEmbeddingMetaData> Meta(new TAiEmbeddingMetaData());
  for (int I = 0; I < Textos->Count; I++)
  {
    Meta->Properties[L"seccion"] = Titulos->Strings[I];
    Meta->Properties[L"fuente"] = StartsStr(L"Foro", Titulos->Strings[I]) ? String(L"foro") : String(L"manual");
    RAG->AddItem(Textos->Strings[I], Meta.get());   // embedding + nodo con metadatos
  }
  RAG->SaveToFile(ExtractFilePath(ParamStr(0)) + L"manual.mkVRag");   // para no volver a pagar los embeddings
  Log(Format(L"%d pasajes indexados (guardados en manual.mkVRag)", ARRAYOFCONST((RAG->Count()))));
  Log();
  return RAG;
}

static String Seccion(TAiEmbeddingNode* N)
{
  return VarToStr(N->MetaData->Properties[L"seccion"]);
}

static String Recuperar(TAiRAGVector* RAG)
{
  String Contexto;
  std::unique_ptr<TAiRAGVector> Res(RAG->Search(PREGUNTA, 4, 0.3, NULL));
  Log(L"Recuperados por coseno (los 4 más cercanos):");
  for (int I = 0; I < Res->Items->Count; I++)
    Log(L"   " + FormatFloat(L"0.000", Res->Items->Items[I]->Idx) + L"  " + Seccion(Res->Items->Items[I]));

  if (GetEnvironmentVariable(L"TYPESAFE_API_KEY").IsEmpty())
  {
    // Sin Jev, el filtro es el metadato: el pasaje del foro (con la inyeccion) no entra
    Log(L"(sin TYPESAFE_API_KEY no se reordena con Jev: el contexto son los pasajes con fuente = manual)");
    for (int I = 0; I < Res->Items->Count; I++)
      if (VarToStr(Res->Items->Items[I]->MetaData->Properties[L"fuente"]) == L"manual" && Res->Items->Items[I]->Idx >= 0.5)
        Contexto += Res->Items->Items[I]->Text + L"\n";
  }
  else
  {
    std::unique_ptr<TAiJevRAGReranker> Reranker(new TAiJevRAGReranker(NULL));
    Res->RerankWith(PREGUNTA, Reranker.get());
    Log(L"Reordenados con Jev (evidencia por pasaje; -1 = inyección detectada, se descarta):");
    for (int I = 0; I < Res->Items->Count; I++)
    {
      TAiEmbeddingNode* N = Res->Items->Items[I];
      Log(L"   " + Format(L"%5s", ARRAYOFCONST((FormatFloat(L"0.00", N->Idx)))) + L"  " + Seccion(N));
      if (N->Idx >= 0.2)
        Contexto += N->Text + L"\n";
    }
    Umakerai::Jev::TAiJevUsage U = Reranker->Usage;
    Log(Format(L"   (%d inyección(es); %d llamadas a Jev, %d tokens, US$ %s)",
      ARRAYOFCONST((Reranker->LastInjected, (int)U.Requests, (int)U.InputTokens, FormatFloat(L"0.000000", U.CostUSD)))));
  }
  Log();
  return Contexto;
}

static void PreguntarALucia(const String &AContexto)
{
  std::unique_ptr<TAiChatConnection> Conn(new TAiChatConnection(NULL));
  Conn->DriverName = L"OpenAi";
  Conn->Params->Values[L"ApiKey"] = L"@OPENAI_API_KEY";
  Conn->Params->Values[L"Asynchronous"] = L"False";
  Conn->SystemPrompt->Text = PROMPT_SISTEMA;
  String P = PREGUNTA;
  if (!AContexto.IsEmpty())
    P = L"Responde con este CONTEXTO del manual de la tienda:\n" + AContexto + L"PREGUNTA: " + PREGUNTA;
  Log(L"Tú: " + PREGUNTA);
  String R = Conn->AddMessageAndRun(P, L"user", Umakerai::Core::TAiMediaFilesArray());
  Log(L"Lucía: " + R.Trim());
  Log(Format(L"   (%d tokens de entrada, %d de salida)", ARRAYOFCONST((Conn->Prompt_tokens, Conn->Completion_tokens))));
  Log();
}

int main()
{
  InitConsole();
  InitArgs();
  try
  {
    if (FaltaClave(L"@OPENAI_API_KEY"))
      return 1;
    String Carpeta = BuscarCarpeta(L"manual");
    if (Carpeta.IsEmpty())
    {
      Log(L"No encuentro la carpeta manual\\ del demo.");
      return 1;
    }
    std::unique_ptr<TAiOpenAiEmbeddings> Emb(new TAiOpenAiEmbeddings(NULL));
    Emb->ApiKey = L"@OPENAI_API_KEY";
    LeerManual(Carpeta);
    Log(Format(L"%d pasajes: %s", ARRAYOFCONST((Titulos->Count, Titulos->CommaText))));
    Log();

    Titulo(L"A. Embeddings: qué tan cerca está cada pasaje de la pregunta");
    Similitudes(Emb.get());

    Titulo(L"B. La base vectorial: recuperar, reordenar y VQL");
    std::unique_ptr<TAiRAGVector> RAG(Indexar(Emb.get()));
    String Contexto = Recuperar(RAG.get());
    Log(L"VQL> " + StringReplace(VQL, L"\n", L" ", TReplaceFlags() << rfReplaceAll));
    Log(RAG->ExecuteVQL(VQL));
    Log();

    Titulo(L"C. Lucía sin el manual y con el manual");
    PreguntarALucia(L"");
    PreguntarALucia(Contexto);
  }
  catch (Exception &E)
  {
    Log(E.ClassName() + L": " + E.Message);
    return 1;
  }
  return 0;
}
