// =============================================================================
// C++ DEMO 01 - Streaming, system prompt and history
// (C++Builder version of the Delphi demo 094-ChatStreaming, English copy)
// =============================================================================
// Three ideas every chat needs, with the virtual barista of Café La Ladera:
//
//   1. SYSTEM PROMPT : SystemPrompt sets who the assistant is, what it knows
//                      (the shop's menu) and which rules it follows.
//   2. STREAMING     : with Asynchronous=True the answer arrives in chunks
//                      in OnReceiveData; OnReceiveDataEnd signals the end.
//   3. HISTORY       : Messages keeps the conversation. That is why the model
//                      understands "and how much is that one?". NewChat forgets
//                      it; Messages->SaveToFile / LoadFromFile save and restore it.
//
// Usage:
//   ChatStreaming.exe                          OpenAI (OPENAI_API_KEY)
//   ChatStreaming.exe --driver Claude          any registered driver
//   ChatStreaming.exe --driver Ollama --model gemma4
//   ChatStreaming.exe --no-streaming           same chat, complete answer
//   ChatStreaming.exe --interactive            free chat: /new /save /load
//                                              /history /exit
//
// Fictional company, products and prices.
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
// Without this line the linker leaves out the unit that registers the drivers
#pragma link "uMakerAi.Chat.Initializations"

using namespace Ladera;
using namespace Umakerai::Chat;
using namespace Umakerai::Chat::Messages;
using namespace Umakerai::Chat::Aiconnection;

static const String HISTORY_FILE = L"ladera_history.json";

static const String SYSTEM_PROMPT =
  L"You are Lucía, the virtual barista of Café La Ladera, a Colombian specialty coffee shop.\n"
  L"Menu (340 g bag): Huila Reserve 38,000 COP (panela (raw cane sugar), red berries); "
  L"Nariño Altura 42,000 COP (citrus, caramel); Sierra Nevada Organic 36,000 COP "
  L"(dark chocolate, walnut); Smooth Decaf 34,000 COP (smooth cacao).\n"
  L"Rules: answer in English, warm and brief (4 lines at most), in plain text without Markdown. "
  L"You only talk about coffee and the shop; if asked about anything else, kindly steer back to coffee. "
  L"Do not make up products or prices that are not on the menu.";

// -----------------------------------------------------------------------------
// Receives the chat events. MakerAI events are "of object" in Delphi:
// in C++ they are __closure and are assigned with __fastcall methods of a class.
// -----------------------------------------------------------------------------
class TListener : public TObject
{
private:
  std::unique_ptr<System::Syncobjs::TEvent> FDone;
  String FError;
  bool FFirstChunk;
  System::Diagnostics::TStopwatch FClock;
  __int64 FMsFirstChunk;

public:
  TListener() : FDone(new System::Syncobjs::TEvent(NULL, true, false, L"", false)), FFirstChunk(true), FMsFirstChunk(0) {}

  void Prepare()
  {
    FError = L"";
    FFirstChunk = true;
    FMsFirstChunk = 0;
    FDone->ResetEvent();
    FClock = System::Diagnostics::TStopwatch::StartNew();
  }

  // Each chunk is written as soon as it arrives. It may come from the HTTP request
  // thread: Ladera::Write writes under a lock.
  void __fastcall OnChunk(TObject* const Sender, TAiChatMessage* aMsg, System::Json::TJSONObject* aResponse,
    String aRole, String aText)
  {
    if (aText.IsEmpty())
      return;
    if (FFirstChunk)
    {
      FFirstChunk = false;
      FMsFirstChunk = FClock.ElapsedMilliseconds;
    }
    Write(aText);
  }

  void __fastcall OnFinished(TObject* const Sender, TAiChatMessage* aMsg, System::Json::TJSONObject* aResponse,
    String aRole, String aText)
  {
    FDone->SetEvent();
  }

  void __fastcall OnFailed(TObject* Sender, const String ErrorMsg, Exception* AException,
    const System::Net::Httpclient::_di_IHTTPResponse AResponse)
  {
    FError = ErrorMsg;
    FDone->SetEvent();
  }

  // Some drivers deliver events with TThread::Queue: in a console the main thread
  // has to serve them with CheckSynchronize while it waits.
  bool Wait()
  {
    while (FDone->WaitFor(0) != System::Types::TWaitResult::wrSignaled)
      CheckSynchronize(50);
    return FError.IsEmpty();
  }

  String Error() const { return FError; }
  __int64 MsFirstChunk() const { return FMsFirstChunk; }
};

static TAiChatConnection* Conn = NULL;
static TListener* Listener = NULL;
static bool Streaming = true;

static void Ask(const String &AQuestion)
{
  Log(L"You: " + AQuestion);
  Write(L"Lucía: ");
  if (Streaming)
  {
    Listener->Prepare();
    Conn->AddMessageAndRun(AQuestion, L"user", TAiMediaFilesArray());   // returns right away
    if (!Listener->Wait())
      Log(L"[error] " + Listener->Error());
    else
    {
      Log();
      Log(Format(L"  (first chunk after %d ms)", ARRAYOFCONST(((int)Listener->MsFirstChunk()))));
    }
  }
  else
  {
    System::Diagnostics::TStopwatch Clock = System::Diagnostics::TStopwatch::StartNew();
    String Answer = Conn->AddMessageAndRun(AQuestion, L"user", TAiMediaFilesArray());   // blocks until the end
    if (Answer.IsEmpty())
      Log(L"[error] " + Conn->LastError);
    else
    {
      Log(Answer.Trim());
      Log(Format(L"  (complete answer after %d ms)", ARRAYOFCONST(((int)Clock.ElapsedMilliseconds))));
    }
  }
  Log();
}

static void ShowHistory()
{
  Log(Format(L"--- History: %d messages ---", ARRAYOFCONST((Conn->Messages->Count))));
  for (int I = 0; I < Conn->Messages->Count; I++)
  {
    TAiChatMessage* M = Conn->Messages->Items[I];
    String Text = OneLine(M->Prompt, 70);
    Log(Format(L"  %d. %-9s %s", ARRAYOFCONST((I + 1, M->Role, Text))));
  }
  Log(Format(L"  Tokens: %d input, %d output", ARRAYOFCONST((Conn->Prompt_tokens, Conn->Completion_tokens))));
  Log();
}

static void GuidedChat()
{
  Title(L"1. System prompt");
  Log(L"SystemPrompt:");
  Log(L"  " + StringReplace(Conn->SystemPrompt->Text.Trim(), sLineBreak, String(sLineBreak) + L"  ",
    TReplaceFlags() << rfReplaceAll));
  Log();
  Ask(L"Hi, which coffee do you recommend if I like chocolate?");

  Title(L"2. The rules are followed");
  Ask(L"Can you help me with my math homework?");

  Title(L"3. History: the model remembers");
  Ask(L"And how much are two bags of that one?");
  ShowHistory();

  Title(L"4. Save, forget and restore");
  Conn->Messages->SaveToFile(HISTORY_FILE);
  Log(L"History saved to " + HISTORY_FILE);
  Conn->NewChat();
  Log(Format(L"NewChat: the history now has %d messages.", ARRAYOFCONST((Conn->Messages->Count))));
  Log();
  Ask(L"Which coffee did I ask you about a moment ago?");

  Conn->NewChat();
  Conn->Messages->LoadFromFile(HISTORY_FILE);
  Log(Format(L"History loaded from %s: %d messages.", ARRAYOFCONST((HISTORY_FILE, Conn->Messages->Count))));
  Log();
  Ask(L"Which coffee did I ask you about a moment ago?");
}

static void FreeChat()
{
  Log(L"Type your question. Commands: /new /save /load /history /exit");
  Log();
  String Line;
  while (true)
  {
    Write(L"> ");
    if (!ReadLine(Line) || SameText(Line, L"/exit"))
      break;
    if (Line.IsEmpty())
      continue;
    if (SameText(Line, L"/new"))
    {
      Conn->NewChat();
      Log(L"New conversation.");
      Log();
    }
    else if (SameText(Line, L"/save"))
    {
      Conn->Messages->SaveToFile(HISTORY_FILE);
      Log(L"Saved to " + HISTORY_FILE);
      Log();
    }
    else if (SameText(Line, L"/load"))
    {
      if (FileExists(HISTORY_FILE))
      {
        Conn->NewChat();
        Conn->Messages->LoadFromFile(HISTORY_FILE);
        Log(Format(L"Loaded %d messages.", ARRAYOFCONST((Conn->Messages->Count))));
      }
      else
        Log(L"No saved history yet.");
      Log();
    }
    else if (SameText(Line, L"/history"))
      ShowHistory();
    else
      Ask(Line);
  }
}

int main()
{
  InitConsole();
  InitArgs();
  std::unique_ptr<TListener> ListenerPtr(new TListener());
  std::unique_ptr<TAiChatConnection> ConnPtr(new TAiChatConnection(NULL));
  Listener = ListenerPtr.get();
  Conn = ConnPtr.get();
  try
  {
    String Driver = ArgValue(L"--driver", L"OpenAi");
    String Model = ArgValue(L"--model", L"");
    String Key = ApiKeyFor(Driver);
    if (MissingKey(Key))
    {
      Log(L"Set it or use --driver Ollama.");
      return 1;
    }
    Streaming = !HasFlag(L"--no-streaming");

    Conn->DriverName = Driver;
    if (!Model.IsEmpty())
      Conn->Model = Model;
    if (!Key.IsEmpty())
      Conn->Params->Values[L"ApiKey"] = Key;
    Conn->Params->Values[L"Asynchronous"] = BoolToStr(Streaming, true);
    Conn->Tool_Active = false;   // this chat uses no tools
    Conn->SystemPrompt->Text = SYSTEM_PROMPT;
    Conn->OnReceiveData = Listener->OnChunk;
    Conn->OnReceiveDataEnd = Listener->OnFinished;
    Conn->OnError = Listener->OnFailed;

    Log(Format(L"Chat: %s / %s, %s", ARRAYOFCONST((Conn->DriverName, Conn->AiChat->Model,
      Streaming ? String(L"with streaming") : String(L"without streaming")))));
    Log();

    if (HasFlag(L"--interactive"))
      FreeChat();
    else
      GuidedChat();
  }
  catch (Exception &E)
  {
    Log(E.ClassName() + L": " + E.Message);
    return 1;
  }
  return 0;
}
