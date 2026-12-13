// =============================================================================
// DEMO C++ 10 - Chat con ventana: TAIChatView + TAIChatInput (FMX)
// (version C++Builder del demo Delphi 095-ChatViewLadera)
// =============================================================================
#ifndef uChatVentanaH
#define uChatVentanaH

#include <System.Classes.hpp>
#include <System.Diagnostics.hpp>
#include <System.Threading.hpp>
#include <System.JSON.hpp>
#include <System.Net.HttpClient.hpp>
#include <FMX.Controls.hpp>
#include <FMX.Forms.hpp>
#include <FMX.Types.hpp>
#include <FMX.StdCtrls.hpp>
#include <FMX.Layouts.hpp>
#include <FMX.ListBox.hpp>
#include <FMX.Controls.Presentation.hpp>

#include <AIChat.Types.hpp>
#include <AIChat.Control.FMX.hpp>
#include <AIChat.Input.hpp>
#include <uMakerAi.Core.hpp>
#include <uMakerAi.Chat.hpp>
#include <uMakerAi.Chat.Messages.hpp>
#include <uMakerAi.Chat.AiConnection.hpp>
#include <uMakerAi.OpenAI.Audio.Tool.hpp>
#include <uMakerAi.Utils.VoiceMonitor.hpp>

class TFormChatVentana : public TForm
{
__published:   // los componentes del .fmx y sus eventos
  TLayout* LayoutTop;
  TComboBox* ComboDriver;
  TButton* btnNueva;
  TButton* btnGuardar;
  TButton* btnAbrir;
  TLabel* lblEstado;
  Aichat::Control::Fmx::TAIChatView* ChatView1;
  Aichat::Input::TAIChatInput* ChatInput1;
  Umakerai::Utils::Voicemonitor::TAIVoiceMonitor* AIVoiceMonitor1;
  void __fastcall FormCreate(TObject* Sender);
  void __fastcall FormDestroy(TObject* Sender);
  void __fastcall FormCloseQuery(TObject* Sender, bool &CanClose);
  void __fastcall ChatInput1SendEvent(TObject* Sender, String APrompt,
    Umakerai::Core::TAiMediaFiles* aMediaFiles, TMemoryStream* aAudioStream);
  void __fastcall ChatInput1Cancel(TObject* Sender);
  void __fastcall ChatInput1MicToggle(TObject* Sender, bool AActivate);
  void __fastcall ComboDriverChange(TObject* Sender);
  void __fastcall btnNuevaClick(TObject* Sender);
  void __fastcall btnGuardarClick(TObject* Sender);
  void __fastcall btnAbrirClick(TObject* Sender);

private:
  Umakerai::Chat::Aiconnection::TAiChatConnection* FConn;
  Umakerai::Openai::Audio::Tool::TAiOpenAiSpeechTool* FSpeech;
  int FBurbuja;          // burbuja del asistente que se esta escribiendo
  int FBurbujaUsuario;   // burbuja del ultimo mensaje del usuario
  bool FPensando;
  bool FCerrando;
  System::Diagnostics::TStopwatch FReloj;
  System::Threading::_di_ITask FTarea;   // el turno en curso (corre fuera del hilo principal)

  // Prueba automatica: --prueba "pregunta" "@archivo|pregunta" ... [--captura x.png]
  TStringList* FPrueba;
  String FCaptura;
  TTimer* FTimerPrueba;
  unsigned FFinTurno;

  void ConfigurarConexion(const String &ADriver);
  void Saludar();
  void MostrarModelo();
  void TerminarPensando();
  void MostrarTranscripcion();
  void SetEstado(const String &AText);
  String CarpetaDatos();
  void IniciarPrueba();
  void __fastcall PasoPrueba(TObject* Sender);

  // Eventos de la conexion: llegan desde el hilo de la peticion HTTP
  void __fastcall AlPensar(TObject* const Sender, Umakerai::Chat::Messages::TAiChatMessage* aMsg,
    System::Json::TJSONObject* aResponse, String aRole, String aText);
  void __fastcall AlRecibir(TObject* const Sender, Umakerai::Chat::Messages::TAiChatMessage* aMsg,
    System::Json::TJSONObject* aResponse, String aRole, String aText);
  void __fastcall AlTerminar(TObject* const Sender, Umakerai::Chat::Messages::TAiChatMessage* aMsg,
    System::Json::TJSONObject* aResponse, String aRole, String aText);
  void __fastcall AlFallar(TObject* Sender, const String ErrorMsg, Exception* AException,
    const System::Net::Httpclient::_di_IHTTPResponse AResponse);

public:
  __fastcall TFormChatVentana(TComponent* Owner);
};

extern PACKAGE TFormChatVentana* FormChatVentana;

#endif
