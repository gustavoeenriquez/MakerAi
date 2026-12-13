// =============================================================================
// Ladera.h - utilidades comunes de los demos C++Builder de MakerAI
// =============================================================================
// Consola en UTF-8 (tildes y eñes), argumentos de la linea de comandos, la
// variable de entorno de cada proveedor y una escritura a la consola segura
// entre hilos (los eventos de MakerAI pueden llegar desde otro hilo).
// =============================================================================
#ifndef LaderaH
#define LaderaH

#include <System.hpp>
#include <System.SysUtils.hpp>
#include <System.Classes.hpp>
#include <System.SyncObjs.hpp>
#include <windows.h>
// windows.h define SetPort como SetPortA (winspool). La propiedad Port de los servidores
// MCP de MakerAI usa un metodo SetPort: con la macro activa, el enlazador busca SetPortA.
#ifdef SetPort
#undef SetPort
#endif
#include <stdio.h>
#include <string>
#include <vector>

namespace Ladera
{
  // --- Argumentos -----------------------------------------------------------
  inline std::vector<String>& Args()
  {
    static std::vector<String> A;
    return A;
  }

  // ParamStr del RTL: los argumentos en Unicode, sin depender de _UNICODE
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

  // --- Consola ----------------------------------------------------------------
  inline System::Syncobjs::TCriticalSection* ConsoleLock()
  {
    static System::Syncobjs::TCriticalSection* L = new System::Syncobjs::TCriticalSection();
    return L;
  }

  // Tildes en la consola y salida sin buffer: el streaming se ve pedazo a pedazo
  // tambien cuando la salida va a un archivo o a un pipe.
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
  // En un servidor MCP por stdio, stdout es el canal JSON-RPC: los mensajes van a stderr
  inline void LogErr(const String &S) { WriteTo(stderr, S + "\n"); }

  inline void Titulo(const String &S)
  {
    int N = 62 - S.Length();
    Log("==== " + S + " " + StringOfChar(L'=', N > 0 ? N : 3));
    Log();
  }

  // Lee una linea del usuario (UTF-16 en una consola real, UTF-8 si viene de un pipe)
  inline bool ReadLine(String &ALine)
  {
    HANDLE H = GetStdHandle(STD_INPUT_HANDLE);
    DWORD Mode;
    if (GetConsoleMode(H, &Mode))
    {
      wchar_t Buf[4096];
      DWORD Leidos = 0;
      if (!ReadConsoleW(H, Buf, 4095, &Leidos, NULL) || Leidos == 0)
        return false;
      Buf[Leidos] = 0;
      ALine = String(Buf).Trim();
      return true;
    }
    char Buf[4096];
    if (!fgets(Buf, sizeof(Buf), stdin))
      return false;
    ALine = UTF8ToString(Buf).Trim();
    return true;
  }

  // --- Proveedores ------------------------------------------------------------
  // La clave va como '@VARIABLE': MakerAI la lee del entorno al llamar al API
  inline String ApiKeyFor(const String &ADriver)
  {
    if (SameText(ADriver, "Ollama") || SameText(ADriver, "LMStudio") || SameText(ADriver, "GenericLLM"))
      return "";
    if (SameText(ADriver, "OpenAi"))
      return "@OPENAI_API_KEY";
    return "@" + UpperCase(ADriver) + "_API_KEY";
  }

  // True si la clave hace falta y la variable no existe (y lo avisa)
  inline bool FaltaClave(const String &AKey)
  {
    if (AKey.Pos("@") == 1 && GetEnvironmentVariable(AKey.SubString(2, AKey.Length())).IsEmpty())
    {
      Log("Falta la variable " + AKey.SubString(2, AKey.Length()) + ".");
      return true;
    }
    return false;
  }

  // Un texto en una sola linea, recortado (para listar el historial)
  inline String UnaLinea(const String &S, int AMax)
  {
    String T = StringReplace(S, L"\r", L"", TReplaceFlags() << rfReplaceAll);
    T = StringReplace(T, L"\n", L" ", TReplaceFlags() << rfReplaceAll).Trim();
    if (AMax > 0 && T.Length() > AMax)
      T = T.SubString(1, AMax) + L"...";
    return T;
  }

  // Precio en pesos con punto de miles: 1.058.400 COP
  inline String Pesos(double AValor)
  {
    return StringReplace(FormatFloat("#,##0", AValor), ",", ".", TReplaceFlags() << rfReplaceAll) + " COP";
  }

  // Busca una carpeta de datos junto al .exe o en las carpetas de arriba
  // (el .exe queda en <demo>\<Plataforma>\<Config>\)
  inline String BuscarCarpeta(const String &ANombre)
  {
    String Dir = ExtractFilePath(ParamStr(0));
    for (int i = 0; i < 4; i++)
    {
      String Candidata = IncludeTrailingPathDelimiter(Dir) + ANombre;
      if (DirectoryExists(Candidata))
        return Candidata;
      Dir = ExtractFileDir(ExcludeTrailingPathDelimiter(Dir));
    }
    return "";
  }
}

#endif
