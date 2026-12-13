// =============================================================================
// DEMO C++ 10 - Chat con ventana (FMX): punto de entrada
// El formulario y todo lo del chat estan en uChatVentana.cpp / .fmx
// =============================================================================
#include <fmx.h>
#pragma hdrstop
#include <System.StartUpCopy.hpp>

USEFORM("uChatVentana.cpp", FormChatVentana);

extern "C" int FMXmain()
{
  try
  {
    Application->Initialize();
    Application->CreateForm(__classid(TFormChatVentana), &FormChatVentana);
    Application->Run();
  }
  catch (Exception &E)
  {
    Application->ShowException(&E);
  }
  return 0;
}
