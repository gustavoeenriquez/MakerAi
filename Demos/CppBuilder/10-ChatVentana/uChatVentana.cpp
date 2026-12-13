// =============================================================================
// DEMO C++ 10 - Chat con ventana: TAIChatView + TAIChatInput (FMX)
// (version C++Builder del demo Delphi 095-ChatViewLadera)
// =============================================================================
// La barista virtual de Cafe La Ladera, ahora con ventana:
//
//   - TAIChatView    : burbujas con Markdown, streaming token a token
//                      (BeginAssistantMessage / AppendToken / FinishMessage),
//                      pasos (AddStep: "Pensando") y pie con tokens y tiempo.
//   - TAIChatInput   : texto, adjuntos (imagen y PDF) y microfono.
//   - TAIVoiceMonitor: graba la voz; cuando el usuario calla, TAIChatInput
//                      manda el WAV por OnSendEvent.
//   - Audio          : el modelo de chat no escucha audio, asi que la sesion
//                      pide cap_Audio y el framework lo transcribe antes
//                      (gap SessionCaps - ModelCaps) con el SpeechTool de
//                      ChatTools: gpt-transcribe.
//
// Los componentes visuales van en el .fmx; la conexion se arma en codigo
// (FormCreate) para que se lea completa. Los eventos de la conexion llegan
// desde otro hilo: la UI se toca con TThread::Queue y una lambda (C++Builder
// convierte la lambda en el metodo anonimo que espera Delphi).
//
// Prueba sin teclado: --prueba "pregunta" "@C:\ruta\foto.png|pregunta" --captura x.png
// Empresa, productos y precios ficticios.
// =============================================================================
#include <fmx.h>
#include <System.IOUtils.hpp>
#include <memory>
#pragma hdrstop

#include "uChatVentana.h"
#include <uMakerAi.OpenAI.Audio.hpp>
#include <uMakerAi.Chat.Initializations.hpp>
#pragma link "uMakerAi.Chat.Initializations"   // registra todos los drivers
#pragma package(smart_init)
#if !defined(_WIN64)
// Win32 enlaza MakerAI estatico: la unidad TLS de WebSocket (SChannel) llama a
// secur32.dll y el enlazador necesita su biblioteca de importacion
#pragma comment(lib, "secur32.lib")
#endif
#pragma resource "*.fmx"

using namespace Umakerai::Core;
using namespace Umakerai::Chat::Messages;
using namespace Umakerai::Chat::Aiconnection;
using namespace Umakerai::Openai::Audio;
using namespace Umakerai::Openai::Audio::Tool;
// TPath: el de System.IOUtils (rutas), no el de FMX.Graphics (figuras)
typedef System::Ioutils::TPath TRutas;

TFormChatVentana* FormChatVentana;

static const String PROMPT_SISTEMA =
  L"Eres Lucía, la barista virtual de Café La Ladera, una tienda de café de especialidad colombiano.\n"
  L"Carta (bolsa de 340 g): Huila Reserva 38.000 COP (panela, frutos rojos); "
  L"Nariño Altura 42.000 COP (cítricos, caramelo); Sierra Nevada Orgánico 36.000 COP "
  L"(chocolate amargo, nuez); Descafeinado Suave 34.000 COP (cacao suave).\n"
  L"Si te mandan una foto, descríbela y relaciónala con el café. Si te mandan un PDF "
  L"(una factura, una ficha técnica), resume lo importante. Usa Markdown: listas y negritas.\n"
  L"Responde en el idioma en que te escriba el cliente, cálido y breve. Solo hablas de café y de la tienda. "
  L"No inventes productos ni precios fuera de la carta.";

static const String MICROFONO = L"\U0001F3A4 ";

static String ApiKeyFor(const String &ADriver)
{
  if (SameText(ADriver, L"Ollama") || SameText(ADriver, L"LMStudio") || SameText(ADriver, L"GenericLLM"))
    return L"";
  if (SameText(ADriver, L"OpenAi"))
    return L"@OPENAI_API_KEY";
  return L"@" + UpperCase(ADriver) + L"_API_KEY";
}

static String Segundos(__int64 AMs)
{
  return FormatFloat(L"0.0", AMs / 1000.0) + L" s";
}

//---------------------------------------------------------------------------
__fastcall TFormChatVentana::TFormChatVentana(TComponent* Owner)
  : TForm(Owner), FConn(NULL), FSpeech(NULL), FBurbuja(-1), FBurbujaUsuario(-1),
    FPensando(false), FCerrando(false), FPrueba(NULL), FTimerPrueba(NULL), FFinTurno(0)
{
}

void __fastcall TFormChatVentana::FormCreate(TObject* Sender)
{
  // Transcripcion de las notas de voz: gpt-transcribe de OpenAI
  FSpeech = new TAiOpenAiSpeechTool(this);
  FSpeech->ApiKey = L"@OPENAI_API_KEY";
  FSpeech->TranscriptionModel = TAiTranscriptionModel::tmGptTranscribe;
  FSpeech->TranscriptionLanguage = L"es";

  FConn = new TAiChatConnection(this);
  FConn->OnReceiveThinking = AlPensar;
  FConn->OnReceiveData = AlRecibir;
  FConn->OnReceiveDataEnd = AlTerminar;
  FConn->OnError = AlFallar;

  ComboDriver->Items->CommaText = L"OpenAi,Claude,Gemini,Ollama";
  ComboDriver->ItemIndex = 0;   // dispara ComboDriverChange -> ConfigurarConexion

  ChatInput1->ValidExtensions = L"jpg,jpeg,png,webp,pdf,wav,mp3,m4a";
  Saludar();
  IniciarPrueba();
}

void TFormChatVentana::Saludar()
{
  ChatView1->AddMessage(Aichat::Types::TChatRole::crAssistant,
    L"¡Hola! Soy **Lucía**, de Café La Ladera \u2615\n\n"
    L"Pregúntame por nuestros cafés, mándame una foto o un PDF, o háblame con el micrófono.");
}

void TFormChatVentana::MostrarModelo()
{
  String Key = ApiKeyFor(FConn->DriverName);
  if (Key.Pos(L"@") == 1 && GetEnvironmentVariable(Key.SubString(2, Key.Length())).IsEmpty())
    SetEstado(L"Falta la variable " + Key.SubString(2, Key.Length()));
  else
    SetEstado(FConn->DriverName + L" / " + FConn->AiChat->Model);
}

void __fastcall TFormChatVentana::FormCloseQuery(TObject* Sender, bool &CanClose)
{
  // Cerrar a mitad de un turno: la tarea todavia usa FConn (por ejemplo,
  // transcribiendo la nota de voz). Se desconectan los eventos, se aborta y se
  // espera a que termine; mientras, CheckSynchronize atiende lo ya encolado.
  FCerrando = true;
  AIVoiceMonitor1->Active = false;
  FConn->OnReceiveThinking = NULL;
  FConn->OnReceiveData = NULL;
  FConn->OnReceiveDataEnd = NULL;
  FConn->OnError = NULL;
  FConn->Abort();
  if (FTarea)
    while (!FTarea->Wait(50))
      CheckSynchronize();
  CheckSynchronize();
  CanClose = true;
}

void __fastcall TFormChatVentana::FormDestroy(TObject* Sender)
{
  delete FPrueba;
}

void TFormChatVentana::ConfigurarConexion(const String &ADriver)
{
  // Cambiar DriverName recrea el chat interno: el historial empieza de cero
  FConn->DriverName = ADriver;
  String Key = ApiKeyFor(ADriver);
  if (!Key.IsEmpty())
    FConn->Params->Values[L"ApiKey"] = Key;
  FConn->Params->Values[L"Asynchronous"] = L"True";   // streaming
  FConn->SystemPrompt->Text = PROMPT_SISTEMA;
  FConn->Tool_Active = false;

  // Lo que el modelo entiende directo (ModelCaps) y lo que la sesion pide
  // (SessionCaps). Lo que falta (SessionCaps - ModelCaps) lo resuelve el
  // framework antes de llamar al modelo: aqui, cap_Audio -> transcribir.
  if (SameText(ADriver, L"OpenAi"))
    // gpt-6-sol lee imagenes y PDF (input_file de la API Responses)
    FConn->ModelCaps = TAiCapabilities() << TAiCapability::cap_Image << TAiCapability::cap_Pdf
      << TAiCapability::cap_Reasoning;
  FConn->SessionCaps = FConn->ModelCaps << TAiCapability::cap_Audio;
  FConn->ChatTools->SpeechTool = FSpeech;
  MostrarModelo();
}

void __fastcall TFormChatVentana::ComboDriverChange(TObject* Sender)
{
  if (ComboDriver->ItemIndex < 0)
    return;
  ConfigurarConexion(ComboDriver->Items->Strings[ComboDriver->ItemIndex]);
  ChatView1->ClearMessages();
}

void __fastcall TFormChatVentana::ChatInput1SendEvent(TObject* Sender, String APrompt,
  TAiMediaFiles* aMediaFiles, TMemoryStream* aAudioStream)
{
  // aMediaFiles y aAudioStream se liberan al volver de este evento:
  // ToMediaFileArray devuelve copias, y el audio se copia en un TAiMediaFile.
  TAiMediaFilesArray Archivos = aMediaFiles->ToMediaFileArray();
  bool EsNota = false;
  if (aAudioStream && aAudioStream->Size > 100)
  {
    TAiMediaFile* Nota = new TAiMediaFile();
    aAudioStream->Position = 0;
    Nota->LoadFromStream(L"nota_de_voz.wav", aAudioStream);
    Archivos.Length = Archivos.Length + 1;
    Archivos[Archivos.High] = Nota;
    if (APrompt.IsEmpty())
    {
      APrompt = MICROFONO + L"(nota de voz)";
      EsNota = true;
    }
  }

  ChatView1->AddUserMessage(APrompt, aMediaFiles);
  FBurbujaUsuario = ChatView1->MessageCount - 1;
  ChatView1->BeginAssistantMessage();
  FBurbuja = ChatView1->MessageCount - 1;
  FPensando = false;
  FReloj = System::Diagnostics::TStopwatch::StartNew();
  SetEstado(L"Lucía está escribiendo...");

  // El puente de audio (transcribir) corre antes de la llamada al modelo y
  // es sincrono: en un hilo aparte la ventana no se congela.
  String Texto = EsNota ? String() : APrompt;
  TAiChatConnection* Conn = FConn;
  FTarea = System::Threading::TTask::Run([this, Conn, Texto, Archivos]() {
    try
    {
      Conn->AddMessageAndRun(Texto, L"user", Archivos);
    }
    catch (Exception &E)
    {
      String Msg = E.Message;
      TThread::Queue(NULL, [this, Msg]() { AlFallar(FConn, Msg, NULL, NULL); });
    }
  });
}

void __fastcall TFormChatVentana::AlPensar(TObject* const Sender, TAiChatMessage* aMsg,
  System::Json::TJSONObject* aResponse, String aRole, String aText)
{
  // El razonamiento no se muestra: solo un paso "Pensando" mientras dura
  TThread::Queue(NULL, [this]() {
    if (FCerrando)
      return;
    if (FBurbuja >= 0 && !FPensando)
    {
      FPensando = true;
      ChatView1->AddStep(FBurbuja, L"pensar", L"Pensando");
    }
  });
}

void TFormChatVentana::TerminarPensando()
{
  if (FPensando)
  {
    FPensando = false;
    ChatView1->FinishStep(FBurbuja, L"pensar", true, FReloj.ElapsedMilliseconds, L"");
  }
}

void __fastcall TFormChatVentana::AlRecibir(TObject* const Sender, TAiChatMessage* aMsg,
  System::Json::TJSONObject* aResponse, String aRole, String aText)
{
  // Llega desde el hilo de la peticion HTTP: la UI se toca en el principal
  if (aText.IsEmpty())
    return;
  TThread::Queue(NULL, [this, aText]() {
    if (FCerrando || FBurbuja < 0)
      return;
    TerminarPensando();
    ChatView1->AppendToken(FBurbuja, aText);
  });
}

void __fastcall TFormChatVentana::AlTerminar(TObject* const Sender, TAiChatMessage* aMsg,
  System::Json::TJSONObject* aResponse, String aRole, String aText)
{
  String Pie;
  if (aMsg)
  {
    // Los contadores del framework son disjuntos: Prompt_tokens son los nuevos y
    // Cached_tokens/Cache_write_tokens los del cache. La entrada es la suma.
    int Entrada = aMsg->Prompt_tokens + aMsg->Cached_tokens + aMsg->Cache_write_tokens;
    Pie = IntToStr(Entrada) + L" tokens de entrada";
    if (aMsg->Cached_tokens > 0)
      Pie += L" (" + IntToStr(aMsg->Cached_tokens) + L" en caché)";
    Pie += L" · " + IntToStr(aMsg->Completion_tokens) + L" de salida · " + Segundos(FReloj.ElapsedMilliseconds);
  }
  else
    Pie = Segundos(FReloj.ElapsedMilliseconds);
  TThread::Queue(NULL, [this, Pie]() {
    if (FCerrando || FBurbuja < 0)
      return;
    TerminarPensando();
    MostrarTranscripcion();
    ChatView1->FinishMessage(FBurbuja);
    ChatView1->SetMessageFooter(FBurbuja, Pie);
    FBurbuja = -1;
    ChatInput1->Busy = false;
    MostrarModelo();
  });
}

void TFormChatVentana::MostrarTranscripcion()
{
  // Si el usuario mando una nota de voz, su burbuja muestra lo que se entendio
  for (int I = FConn->Messages->Count - 1; I >= 0; I--)
  {
    TAiChatMessage* Msg = FConn->Messages->Items[I];
    if (Msg->Role != L"user")
      continue;
    String Texto = Msg->GetMediaTranscription();
    if (!Texto.IsEmpty() && FBurbujaUsuario >= 0)
      ChatView1->SetMessageText(FBurbujaUsuario, MICROFONO + Texto.Trim());
    break;
  }
}

void __fastcall TFormChatVentana::AlFallar(TObject* Sender, const String ErrorMsg, Exception* AException,
  const System::Net::Httpclient::_di_IHTTPResponse AResponse)
{
  String Msg = ErrorMsg;
  TThread::Queue(NULL, [this, Msg]() {
    if (FCerrando)
      return;
    if (FBurbuja >= 0)
    {
      TerminarPensando();
      ChatView1->SetMessageText(FBurbuja, L"\u26A0\uFE0F " + Msg);
      ChatView1->FinishMessage(FBurbuja);
      FBurbuja = -1;
    }
    ChatInput1->Busy = false;
    SetEstado(L"Error: " + Msg);
  });
}

void __fastcall TFormChatVentana::ChatInput1Cancel(TObject* Sender)
{
  FConn->Abort();
  if (FBurbuja >= 0)
  {
    TerminarPensando();
    ChatView1->SetMessageFooter(FBurbuja, L"cancelado");
    ChatView1->FinishMessage(FBurbuja);
    FBurbuja = -1;
  }
  ChatInput1->Busy = false;
  SetEstado(L"Cancelado");
}

void __fastcall TFormChatVentana::ChatInput1MicToggle(TObject* Sender, bool AActivate)
{
  // El boton del microfono solo cambia su dibujo: el que graba es el monitor
  AIVoiceMonitor1->Active = AActivate;
}

void __fastcall TFormChatVentana::btnNuevaClick(TObject* Sender)
{
  FConn->NewChat();
  ChatView1->ClearMessages();
  SetEstado(L"Conversación nueva");
}

String TFormChatVentana::CarpetaDatos()
{
  String Result = TRutas::Combine(TRutas::GetDocumentsPath(), L"CafeLaLadera");
  ForceDirectories(Result);
  return Result;
}

void __fastcall TFormChatVentana::btnGuardarClick(TObject* Sender)
{
  // Dos cosas distintas: lo que se ve (ChatView) y lo que el modelo recuerda (Messages)
  {
    std::unique_ptr<TFileStream> St(new TFileStream(TRutas::Combine(CarpetaDatos(), L"pantalla.json"), fmCreate));
    ChatView1->SaveToStream(St.get());
  }
  FConn->Messages->SaveToFile(TRutas::Combine(CarpetaDatos(), L"historial.json"));
  SetEstado(L"Guardado en " + CarpetaDatos());
}

void __fastcall TFormChatVentana::btnAbrirClick(TObject* Sender)
{
  if (!FileExists(TRutas::Combine(CarpetaDatos(), L"historial.json")))
  {
    SetEstado(L"No hay conversación guardada");
    return;
  }
  {
    std::unique_ptr<TFileStream> St(new TFileStream(TRutas::Combine(CarpetaDatos(), L"pantalla.json"), fmOpenRead));
    ChatView1->ClearMessages();
    ChatView1->LoadFromStream(St.get());
  }
  FConn->NewChat();
  FConn->Messages->LoadFromFile(TRutas::Combine(CarpetaDatos(), L"historial.json"));
  SetEstado(L"Conversación recuperada: " + IntToStr(FConn->Messages->Count) + L" mensajes");
}

// -----------------------------------------------------------------------------
// Prueba automatica: envia cada pregunta como si la escribiera el usuario
// -----------------------------------------------------------------------------
void TFormChatVentana::IniciarPrueba()
{
  for (int I = 1; I <= ParamCount(); I++)
  {
    if (SameText(ParamStr(I), L"--captura") && I < ParamCount())
      FCaptura = ParamStr(++I);
    else if (!SameText(ParamStr(I), L"--prueba"))
    {
      if (!FPrueba)
        FPrueba = new TStringList();
      FPrueba->Add(ParamStr(I));
    }
  }
  if (!FPrueba)
    return;
  FTimerPrueba = new TTimer(this);
  FTimerPrueba->Interval = 50;
  FFinTurno = TThread::GetTickCount() + 1500;   // que se vea la ventana antes de la primera pregunta
  FTimerPrueba->OnTimer = PasoPrueba;
}

void __fastcall TFormChatVentana::PasoPrueba(TObject* Sender)
{
  if (ChatInput1->Busy || TThread::GetTickCount() < FFinTurno)
    return;
  if (FPrueba->Count == 0)
  {
    FTimerPrueba->Enabled = false;
    if (!FCaptura.IsEmpty())
    {
      std::unique_ptr<TBitmap> Foto(ChatView1->MakeScreenshot());
      Foto->SaveToFile(FCaptura);
    }
    Close();
    return;
  }
  String Linea = FPrueba->Strings[0];
  FPrueba->Delete(0);
  String Pregunta = Linea, Archivo;
  // "@ruta|pregunta": adjunta un archivo
  if (Linea.Pos(L"@") == 1 && Linea.Pos(L"|") > 0)
  {
    Pregunta = Linea.SubString(Linea.Pos(L"|") + 1, Linea.Length());
    Archivo = Linea.SubString(2, Linea.Pos(L"|") - 2);
  }
  std::unique_ptr<TAiMediaFiles> Archivos(new TAiMediaFiles());
  if (!Archivo.IsEmpty())
  {
    TAiMediaFile* MF = new TAiMediaFile();
    MF->LoadFromfile(Archivo);   // asi se llama en Delphi: C++ distingue mayusculas
    Archivos->Add(MF);
  }
  ChatInput1->PromptText = L"";
  ChatInput1->Busy = true;
  FFinTurno = TThread::GetTickCount() + 500;
  ChatInput1SendEvent(ChatInput1, Pregunta, Archivos.get(), NULL);
}

void TFormChatVentana::SetEstado(const String &AText)
{
  lblEstado->Text = AText;
}
