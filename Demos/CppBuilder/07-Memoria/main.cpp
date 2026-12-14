// =============================================================================
// DEMO C++ 07 - Memoria persistente en el chat
// (version C++Builder del demo Delphi 097-ChatMemoryLadera)
// =============================================================================
// El historial (Messages) dura lo que dura la conversacion. La memoria
// persistente sobrevive: Marta vuelve otro dia, con un chat nuevo, y Lucia la
// recuerda.
//
//   - TAiMemory       : memorias en SQLite (FTS5; con embeddings, ademas busqueda
//                       hibrida). Namespace por cliente.
//   - PersistentMemory: asignada al chat, en cada turno busca lo relevante y
//                       lo inyecta antes del prompt (MemoryTokenBudget).
//   - Analyzer        : un modelo barato lee la conversacion y decide que vale
//                       la pena recordar (preferencias, hechos). Aqui se llama
//                       AnalyzeNow al cerrar la sesion; con AnalysisInterval = N
//                       lo hace solo cada N turnos.
//
// TAiMemory esta en el paquete MakerAi.RAG.Drivers y usa FireDAC con SQLite.
//
// Uso:
//   Memoria.exe            sesion 1 + sesion 2 (base nueva)
//   Memoria.exe --sesion2  solo la sesion 2, con lo que quedo guardado
//
// Requiere OPENAI_API_KEY y un sqlite3.dll con FTS5 (en Win32, el de
// https://sqlite.org/download.html junto al .exe: el de RAD Studio no sirve).
// Empresa, clientes, productos y precios ficticios.
// =============================================================================
#include "..\Common\Ladera.h"
#include <System.IOUtils.hpp>
#include <memory>
#pragma hdrstop

// FireDAC: el driver de SQLite y las factories. Vienen en los paquetes de FireDAC
// (FireDAC, FireDACCommon, FireDACSqliteDriver...), que se inicializan al cargar
// el programa: basta con los includes, sin #pragma link.
#include <FireDAC.Stan.Def.hpp>
#include <FireDAC.Stan.Async.hpp>
#include <FireDAC.Stan.ExprFuncs.hpp>
#include <FireDAC.Phys.SQLite.hpp>
#include <FireDAC.Phys.SQLiteDef.hpp>
#include <FireDAC.DApt.hpp>
#include <FireDAC.Comp.Client.hpp>

#include <uMakerAi.Memory.Types.hpp>
#include <uMakerAi.Memory.hpp>
#include <uMakerAi.Embeddings.OpenAi.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Memory;
using namespace Umakerai::Memory::Types;
using namespace Umakerai::Embeddings::Openai;
using namespace Umakerai::Chat::Aiconnection;

static const String PROMPT_SISTEMA =
  L"Eres Lucía, la barista virtual de Café La Ladera.\n"
  L"Carta (bolsa de 340 g): Huila Reserva 38.000 COP (panela, frutos rojos, acidez brillante); "
  L"Nariño Altura 42.000 COP (cítricos, caramelo, acidez alta); Sierra Nevada Orgánico 36.000 COP "
  L"(chocolate amargo, nuez, acidez baja); Descafeinado Suave 34.000 COP (cacao suave).\n"
  L"Si el mensaje trae un bloque \"Contexto de memoria\", son cosas que el cliente te contó en "
  L"visitas anteriores: úsalas con naturalidad. Responde en español, cálido y breve (máximo 5 líneas), "
  L"en texto plano sin Markdown: la respuesta sale en una consola.";

static const wchar_t* SESION_1[] = {
  L"Hola, soy Marta. En casa preparo el café en prensa francesa y lo tomo sin azúcar.",
  L"Me encantan los cafés frutales. Ah, y la semana pasada compré el Nariño Altura y me pareció demasiado ácido.",
  L"Listo, por hoy no compro nada. ¡Gracias!"
};

static const String SESION_2 = L"Hola Lucía, volví. ¿Qué café me recomiendas esta vez y cómo lo preparo?";

static TAiChatConnection* NuevoChat(TAiMemory* AMemoria)
{
  TAiChatConnection* C = new TAiChatConnection(NULL);
  C->DriverName = L"OpenAi";
  C->Params->Values[L"ApiKey"] = L"@OPENAI_API_KEY";
  C->Params->Values[L"Asynchronous"] = L"False";
  C->Tool_Active = false;
  C->SystemPrompt->Text = PROMPT_SISTEMA;
  // La memoria se consulta en cada turno y lo relevante viaja con el prompt
  C->PersistentMemory = AMemoria;
  C->MemoryTokenBudget = 400;
  return C;
}

static void Charlar(TAiChatConnection* AChat, const String &APregunta)
{
  Log(L"Marta: " + APregunta);
  String R = AChat->AddMessageAndRun(APregunta, L"user", Umakerai::Core::TAiMediaFilesArray());
  if (R.IsEmpty())
    R = L"(sin respuesta) " + AChat->LastError;
  Log(L"Lucía: " + StringReplace(AdjustLineBreaks(R.Trim()), sLineBreak, String(sLineBreak) + L"       ",
    TReplaceFlags() << rfReplaceAll));
  Log();
}

static void MostrarMemorias(TAiMemory* AMemoria)
{
  std::unique_ptr<TMemoryEntryList> Lista(AMemoria->Recall(1, 20));
  Log(Format(L"--- %d memorias de Marta en %s ---", ARRAYOFCONST((Lista->Count, ExtractFileName(AMemoria->DbPath)))));
  for (int I = 0; I < Lista->Count; I++)
    Log(Format(L"  imp=%d  %s", ARRAYOFCONST((Lista->Items[I]->Importance, Lista->Items[I]->Content))));
  Log();
}

// TAiMemory necesita FTS5. El sqlite3.dll de 32 bits que trae RAD Studio en
// bin es la 3.8.10 (2015), sin FTS5: se comprueba antes de gastar llamadas.
static bool SqliteConFts5(String &AVersion)
{
  std::unique_ptr<TFDConnection> Con(new TFDConnection(NULL));
  Con->DriverName = L"SQLite";
  Con->Params->Values[L"Database"] = L":memory:";
  Con->LoginPrompt = false;
  Con->Open();
  AVersion = Con->ExecSQLScalar(L"select sqlite_version()");
  try
  {
    Con->ExecSQL(L"create virtual table prueba_fts5 using fts5(texto)");
    return true;
  }
  catch (Exception &)
  {
    return false;
  }
}

static void AvisarSinFts5(const String &AVersion)
{
#if defined(_WIN64)
  const String Bits = L"64 bits", Zip = L"sqlite-dll-win-x64-*.zip";
#else
  const String Bits = L"32 bits", Zip = L"sqlite-dll-win-x86-*.zip";
#endif
  LogErr(L"El sqlite3.dll que se cargó (SQLite " + AVersion + L") no trae FTS5, y TAiMemory lo necesita.");
  LogErr(L"Descarga el de " + Bits + L" de https://sqlite.org/download.html (\"Precompiled Binaries");
  LogErr(L"for Windows\", " + Zip + L") y pon su sqlite3.dll junto a Memoria.exe.");
}

int main()
{
  InitConsole();
  InitArgs();
  try
  {
    String VersionSqlite;
    if (!SqliteConFts5(VersionSqlite))
    {
      AvisarSinFts5(VersionSqlite);
      return 1;
    }
    if (FaltaClave(L"@OPENAI_API_KEY"))
      return 1;
    String DbPath = System::Ioutils::TPath::Combine(ExtractFilePath(ParamStr(0)), L"memoria_ladera.db");
    if (!HasFlag(L"--sesion2") && FileExists(DbPath))
      DeleteFile(DbPath);

    std::unique_ptr<TAiMemory> Memoria(new TAiMemory(NULL));
    std::unique_ptr<TAiOpenAiEmbeddings> Embedder(new TAiOpenAiEmbeddings(NULL));
    std::unique_ptr<TAiChatConnection> Analizador(new TAiChatConnection(NULL));

    // Embeddings: la busqueda encuentra "preparo en prensa" aunque la
    // pregunta diga "como lo preparo" (por significado, no solo palabras)
    Embedder->ApiKey = L"@OPENAI_API_KEY";
    Memoria->Embedder = Embedder.get();
    Memoria->Namespace = L"cliente-marta";   // cada cliente, su memoria
    Memoria->DbPath = DbPath;

    // El que decide que recordar: un modelo barato, sincrono
    Analizador->DriverName = L"OpenAi";
    Analizador->Model = L"gpt-6-luna";
    Analizador->Params->Values[L"ApiKey"] = L"@OPENAI_API_KEY";
    Analizador->Params->Values[L"Asynchronous"] = L"False";
    Analizador->Tool_Active = false;
    Memoria->Analyzer = Analizador.get();
    Memoria->AnalysisInterval = 0;   // a mano, al cerrar la sesion

    if (!HasFlag(L"--sesion2"))
    {
      Log(L"==== Sesión 1: Marta llega por primera vez " + StringOfChar(L'=', 20));
      Log();
      {
        std::unique_ptr<TAiChatConnection> Chat(NuevoChat(Memoria.get()));
        for (const wchar_t* Pregunta : SESION_1)
          Charlar(Chat.get(), Pregunta);
        Log(Format(L"(historial de la sesión: %d mensajes; se pierde al cerrar)", ARRAYOFCONST((Chat->Messages->Count))));
      }
      int Guardadas = Memoria->AnalyzeNow();
      Log(Format(L"(el analizador guardó %d memorias al cerrar la sesión)", ARRAYOFCONST((Guardadas))));
      Log();
      MostrarMemorias(Memoria.get());
    }

    Log(L"==== Sesión 2: otro día, chat nuevo " + StringOfChar(L'=', 27));
    Log();
    Log(L"Lo que la memoria inyecta para esta pregunta:");
    Log(L"  " + StringReplace(AdjustLineBreaks(Memoria->BuildContext(SESION_2, 400).Trim()), sLineBreak,
      String(sLineBreak) + L"  ", TReplaceFlags() << rfReplaceAll));
    Log();
    {
      std::unique_ptr<TAiChatConnection> Chat(NuevoChat(Memoria.get()));
      Log(Format(L"(historial al empezar: %d mensajes)", ARRAYOFCONST((Chat->Messages->Count))));
      Log();
      Charlar(Chat.get(), SESION_2);
    }
    Memoria->Analyzer = NULL;
  }
  catch (Exception &E)
  {
    Log(E.ClassName() + L": " + E.Message);
    return 1;
  }
  return 0;
}
