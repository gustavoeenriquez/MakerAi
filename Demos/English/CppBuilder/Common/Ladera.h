// =============================================================================
// Ladera.h - common helpers for the MakerAI C++Builder demos (English copy)
// =============================================================================
// UTF-8 console (accents), command-line arguments, the environment variable of
// each provider and thread-safe console output (MakerAI events can arrive from
// another thread).
// =============================================================================
#ifndef LaderaH
#define LaderaH

#include <System.hpp>
#include <System.SysUtils.hpp>
#include <System.Classes.hpp>
#include <System.SyncObjs.hpp>
#include <windows.h>
// windows.h defines SetPort as SetPortA (winspool). The Port property of the MakerAI
// MCP servers uses a SetPort method: with the macro active, the linker looks for SetPortA.
#ifdef SetPort
#undef SetPort
#endif
#include <stdio.h>
#include <string>
#include <vector>

namespace Ladera
{
  // --- Arguments ------------------------------------------------------------
  inline std::vector<String>& Args()
  {
    static std::vector<String> A;
    return A;
  }

  // RTL ParamStr: Unicode arguments, without depending on _UNICODE
  inline void InitArgs()
  {
    Args().clear();
    for (int i = 0; i <= ParamCount(); i++)
      Args().push_back(ParamStr(i));
  }

  inline bool HasFlag(const String &AName)
  {
    for (size_t i = 1; i < Args().size(); i++)
      if (SameText(Args()[i], AName))
        return true;
    return false;
  }

  inline String ArgValue(const String &AName, const String &ADefault)
  {
    for (size_t i = 1; i + 1 < Args().size(); i++)
      if (SameText(Args()[i], AName))
        return Args()[i + 1];
    return ADefault;
  }

  // --- Console ----------------------------------------------------------------
  inline System::Syncobjs::TCriticalSection* ConsoleLock()
  {
    static System::Syncobjs::TCriticalSection* L = new System::Syncobjs::TCriticalSection();
    return L;
  }

  // Accents in the console and unbuffered output: streaming shows chunk by chunk
  // also when the output goes to a file or a pipe.
  inline void InitConsole()
  {
    SetConsoleOutputCP(CP_UTF8);
    SetConsoleCP(CP_UTF8);
    setvbuf(stdout, NULL, _IONBF, 0);
  }

  inline void WriteTo(FILE* F, const String &S)
  {
    UTF8String U = UTF8String(S);
    ConsoleLock()->Enter();
    try
    {
      fwrite(U.c_str(), 1, U.Length(), F);
      fflush(F);
    }
    __finally
    {
      ConsoleLock()->Leave();
    }
  }

  inline void Write(const String &S) { WriteTo(stdout, S); }
  inline void Log(const String &S = String()) { WriteTo(stdout, S + "\n"); }
  // In a stdio MCP server, stdout is the JSON-RPC channel: messages go to stderr
  inline void LogErr(const String &S) { WriteTo(stderr, S + "\n"); }

  inline void Title(const String &S)
  {
    int N = 62 - S.Length();
    Log("==== " + S + " " + StringOfChar(L'=', N > 0 ? N : 3));
    Log();
  }

  // Reads a line from the user (UTF-16 in a real console, UTF-8 from a pipe)
  inline bool ReadLine(String &ALine)
  {
    HANDLE H = GetStdHandle(STD_INPUT_HANDLE);
    DWORD Mode;
    if (GetConsoleMode(H, &Mode))
    {
      wchar_t Buf[4096];
      DWORD Read = 0;
      if (!ReadConsoleW(H, Buf, 4095, &Read, NULL) || Read == 0)
        return false;
      Buf[Read] = 0;
      ALine = String(Buf).Trim();
      return true;
    }
    char Buf[4096];
    if (!fgets(Buf, sizeof(Buf), stdin))
      return false;
    ALine = UTF8ToString(Buf).Trim();
    return true;
  }

  // --- Providers --------------------------------------------------------------
  // The key goes as '@VARIABLE': MakerAI reads it from the environment when calling the API
  inline String ApiKeyFor(const String &ADriver)
  {
    if (SameText(ADriver, "Ollama") || SameText(ADriver, "LMStudio") || SameText(ADriver, "GenericLLM"))
      return "";
    if (SameText(ADriver, "OpenAi"))
      return "@OPENAI_API_KEY";
    return "@" + UpperCase(ADriver) + "_API_KEY";
  }

  // True if the key is needed and the variable does not exist (and says so)
  inline bool MissingKey(const String &AKey)
  {
    if (AKey.Pos("@") == 1 && GetEnvironmentVariable(AKey.SubString(2, AKey.Length())).IsEmpty())
    {
      Log("Missing variable " + AKey.SubString(2, AKey.Length()) + ".");
      return true;
    }
    return false;
  }

  // A text on a single line, trimmed (to list the history)
  inline String OneLine(const String &S, int AMax)
  {
    String T = StringReplace(S, L"\r", L"", TReplaceFlags() << rfReplaceAll);
    T = StringReplace(T, L"\n", L" ", TReplaceFlags() << rfReplaceAll).Trim();
    if (T.Length() > AMax)
      T = T.SubString(1, AMax) + L"...";
    return T;
  }
}

#endif
