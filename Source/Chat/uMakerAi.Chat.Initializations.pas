// MIT License
//
// Copyright (c) <year> <copyright holders>
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in
// all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
// THE SOFTWARE.
//
// Nombre: Gustavo Enr?quez
// Redes Sociales:
// - Email: gustavoeenriquez@gmail.com

// - Telegram: https://t.me/MakerAi_Suite_Delphi
// - Telegram: https://t.me/MakerAi_Delphi_Suite_English

// - LinkedIn: https://www.linkedin.com/in/gustavo-enriquez-3937654a/
// - Youtube: https://www.youtube.com/@cimamaker3945
// - GitHub: https://github.com/gustavoeenriquez/



unit uMakerAi.Chat.Initializations;

interface

uses
  System.SysUtils, uMakerAi.ParamsRegistry, uMakerAi.Embeddings;

implementation

// Estos imports activan los initialization de cada driver de Chat,
// que registran tanto TAiChatFactory (chat) como TAiEmbeddingFactory (embeddings).
// Centralizado aquí para que cualquier app que use uMakerAi.Chat.Initializations
// tenga todos los drivers disponibles automáticamente.
uses
  uMakerAi.Chat.OpenAi,
  uMakerAi.Chat.Claude,
  uMakerAi.Chat.Gemini,
  uMakerAi.Chat.Ollama,
  uMakerAi.Chat.Groq,
  uMakerAi.Chat.DeepSeek,
  uMakerAi.Chat.GLM,
  uMakerAi.Chat.MiniMax,
  uMakerAi.Chat.Qwen,
  uMakerAi.Chat.Kimi,
  uMakerAi.Chat.Grok,
  uMakerAi.Chat.Mistral,
  uMakerAi.Chat.Cohere,
  uMakerAi.Chat.LMStudio,
  uMakerAi.Chat.GenericLLM,
  uMakerAi.Chat.MakerAi,
  // uMakerAi.Chat.Llamacpp,      // Solo demos — requiere makerai.gen.dll (Windows)
  uMakerAi.Embeddings.OpenAi,
  uMakerAi.Embeddings.Gemini,
  uMakerAi.Embeddings.Ollama,
  uMakerAi.Embeddings.Mistral,
  uMakerAi.Embeddings.Qwen,
  uMakerAi.Embeddings.Cohere,
  uMakerAi.Embeddings.LMStudio,
  uMakerAi.Embeddings.Generic;
  // uMakerAi.Embeddings.Llamacpp; // Solo demos — requiere makerai.gen.dll (Windows)

// Los "for Model in" recorren TArray<string>.Create(...) y no una lista literal
// ['a', 'b']: con tres o mas de esos bucles en un procedimiento, el compilador
// Win32 de Delphi 13 genera un .obj que ilink32 rechaza ("Invalid object file"),
// y C++Builder Win32 no puede enlazar MakerAI.
Procedure InitChatModels;
Var
  Model: String;
Begin


  // ===================================================================
  // CONFIGURACION GLOBAL DE OLLAMA
  // https://ollama.com/library
  // Ultima actualizacion: May 2026
  // ===================================================================
  // Por defecto: texto puro, sin tools nativos (conservador)
  TAiChatFactory.Instance.RegisterUserParam('Ollama', 'Max_Tokens',   '8000');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', 'Temperature',  '0.7');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', 'Asynchronous', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', 'Tool_Active',  'False');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', 'ModelCaps',    '[]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', 'SessionCaps',  '[]');

  // ------- Llama 3.3 (texto + tools, 128K ctx) ------
  Model := 'llama3.3:latest';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active', 'True');

  // ------- Qwen 2.5 (texto + tools, 128K ctx) ------
  Model := 'qwen2.5:latest';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active', 'True');

  // ------- Qwen3 (texto + tools + reasoning, 128K ctx) ------
  Model := 'qwen3:latest';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active',   'True');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ThinkingLevel', 'tlMedium');

  // ------- DeepSeek R1 (reasoning via <think>, sin tools) ------
  Model := 'deepseek-r1:latest';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ThinkingLevel', 'tlMedium');

  // ------- Llama 3.2 Vision (vision, 11B, 128K ctx) ------
  Model := 'llama3.2-vision:latest';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps', '[cap_Image]');

  // ------- Qwen 2.5 VL (vision avanzada + tools, 128K ctx) ------
  Model := 'qwen2.5vl:latest';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active', 'True');

  // ------- Gemma 3 (vision + tools, tamanios: 1b/4b/12b/27b) ------
  // Todos los tamanios comparten las mismas capacidades
  Model := 'gemma3:1b';  // = gemma3:4b
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active', 'False');

  Model := 'gemma3:4b';  // = gemma3:4b
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active', 'False');

  Model := 'gemma3:12b';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active', 'False');

  Model := 'gemma3:27b';
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active', 'False');

  // ------- Gemma 4 (vision + audio + reasoning nativo, tamaños: e4b / 4b / 12b / 27b) ------
  // gemma4 soporta imagen, audio y reasoning de forma nativa.
  for Model in TArray<string>.Create('gemma4', 'gemma4:latest',
                'gemma4:e2b', 'gemma4:e4b',
                'gemma4:4b',  'gemma4:12b', 'gemma4:27b') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ModelCaps',    '[cap_Image, cap_Audio, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'SessionCaps',  '[cap_Image, cap_Audio, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'ThinkingLevel', 'tlMedium');
    TAiChatFactory.Instance.RegisterUserParam('Ollama', Model, 'Tool_Active',  'True');
  end;


  // ------------------------- OPENAI ----------------------------------
  // https://platform.openai.com/docs/models
  // Ultima actualizacion: May 2026
  // ------------------------- OPENAI ----------------------------------

  // --- Valores globales por defecto para todos los modelos OpenAI ---
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', 'Max_Tokens', '16000');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', 'Temperature', '1');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', 'SessionCaps', '[cap_Image]');

  // deprecated feb 2026 — mantenidos por backward compatibility
  // ------- GPT-4.1 (Apr 2025) -- 1M ctx, 32K output, vision + tools ------
  // https://platform.openai.com/docs/models/gpt-4.1
  Model := 'gpt-4.1';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image]');

  Model := 'gpt-4.1-mini';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image]');

  Model := 'gpt-4.1-nano';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image]');

  // ------- GPT-4o -- 128K ctx, 16K output, vision + tools ------
  // https://platform.openai.com/docs/models/gpt-4o
  Model := 'gpt-4o';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '16384');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image]');

  Model := 'gpt-4o-mini';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '16384');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image]');

  // ------- Razonamiento: o3 / o4-mini -- 200K ctx, 100K output ------
  // https://platform.openai.com/docs/models/o3
  Model := 'o3';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '100000');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  // o3-pro: APAGADO (model_not_found, verificado oct 27/2026). Alias del
  // razonador pro vigente para no romper configuraciones guardadas.
  TAiChatFactory.Instance.RegisterCustomModel('OpenAi', 'o3-pro', 'gpt-5.5-pro');
  Model := 'o3-pro';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');

  // https://platform.openai.com/docs/models/o4-mini
  Model := 'o4-mini';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '100000');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  // ------- Deep Research: APAGADOS (model_not_found, verificado oct 27/2026) ------
  // No hay sucesor "deep research" en el API; quedan como alias de gpt-6.1-sol
  // con las mismas tools (web search + code interpreter) y timeout largo.
  for Model in TArray<string>.Create('o3-deep-research', 'o4-mini-deep-research') do
  begin
    TAiChatFactory.Instance.RegisterCustomModel('OpenAi', Model, 'gpt-6.1-sol');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning, cap_WebSearch, cap_CodeInterpreter]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning, cap_WebSearch, cap_CodeInterpreter]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ResponseTimeOut', '120000');
  end;

  // ------- Busqueda web nativa via Responses API ------
  // Nota: gpt-4o-search-preview solo funciona via Chat Completions API (no Responses API)
  // Para Responses API usar gpt-4.1 + tool web_search (recomendado)
  TAiChatFactory.Instance.RegisterCustomModel('OpenAi', 'aa_gpt-4.1-web-search', 'gpt-4.1');
  Model := 'aa_gpt-4.1-web-search';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  // Legacy Chat Completions search models (pueden no funcionar via Responses API)
  Model := 'gpt-4o-search-preview';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  Model := 'gpt-4o-mini-search-preview';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  // ------- Familia GPT-5 (2026) ------
  // https://platform.openai.com/docs/models/gpt-5

  // --- GPT-5.4 (May 2026) -- 1M ctx, vision + tools, produccion estandar ---
  Model := 'gpt-5.4';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'True');

  Model := 'gpt-5.4-mini';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'True');

  // --- GPT-5.5 (Abr 2026) -- 1M ctx, reasoning + vision + tools + computer use ---
  // https://platform.openai.com/docs/models/gpt-5.5
  // reasoning.effort mapeado desde ThinkingLevel via Responses API
  Model := 'gpt-5.5';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  Model := 'gpt-5.5-pro';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');

  // --- GPT-5.6 Sol/Terra/Luna (Jul 2026) -- 1.05M ctx, 128K out ---
  // Toda la familia: vision + reasoning + tools + prompt caching.
  // Sol = flagship; Terra = balance costo/capacidad; Luna = tier economico.
  // El alias 'gpt-5.6' enruta a Sol en el API.
  for Model in TArray<string>.Create('gpt-5.6', 'gpt-5.6-sol') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');
  end;

  Model := 'gpt-5.6-terra';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  Model := 'gpt-5.6-luna';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlLow');

  // --- GPT-6 Astra (ago 27/2026) -- 1.05M ctx (272K sin recargo), 128K out ---
  // https://developers.openai.com/api/docs/models/gpt-6-astra
  // Vision + reasoning + tools. $10/$50 por 1M ($1 cached). Por encima de 272K
  // tokens de entrada el input se cobra 2x y el output 1.5x.
  //
  // COMPUTER USE: astra trae el tool nativo 'computer' (sustituye al modelo
  // dedicado computer-use-preview, apagado el 23-jul-2026). NO se activa por
  // defecto: cap_ComputerUse le da al modelo el raton y el teclado de la
  // maquina, asi que es opt-in explicito (mismo criterio que Claude y que
  // gemini-3.5-flash). Para habilitarlo, sobreescribir en la app:
  //   TAiChatFactory.Instance.RegisterUserParam('OpenAi', 'gpt-6-astra',
  //     'ModelCaps',   '[cap_Image, cap_Reasoning, cap_ComputerUse]');
  //   TAiChatFactory.Instance.RegisterUserParam('OpenAi', 'gpt-6-astra',
  //     'SessionCaps', '[cap_Image, cap_Reasoning, cap_ComputerUse]');
  //
  // Effort: la familia GPT-6 acepta low/medium/high/xhigh/max; desde v3.8
  // TAiThinkingLevel los expresa todos (tlXHigh/tlMax). Astra NO acepta
  // 'none' (el driver pide tlNone como low).
  Model := 'gpt-6-astra';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');

  // --- GPT-6 Sol / Luna (sep 2026) -- 1.05M ctx, 128K out, texto + imagen ---
  // https://developers.openai.com/api/docs/models/gpt-6-sol (y gpt-6-luna)
  // Revisado sep 29/2026 contra la doc oficial. Ambos: reasoning.effort
  // none..max (default medium), function calling, web/file search, code
  // interpreter, computer use, structured outputs y prompt caching. Por
  // encima de 272K de entrada: input 2x y output 1.5x.
  // Sol: codigo y agentes, $2/$10 ($0.2 cached) -- DEFAULT DEL DRIVER desde
  //      v3.8 (sucesor natural de gpt-5.1 en la misma franja de precio).
  Model := 'gpt-6-sol';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  // Luna: alto volumen y tareas acotadas, $0.10/$0.50 ($0.01 cached). OJO: por
  // Chat Completions solo acepta function calling con reasoning_effort=none
  // (el driver usa Responses API, donde no hay esa restriccion).
  Model := 'gpt-6-luna';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlLow');

  // --- GPT-6.1 Sol / Terra (sep 29 y oct 26/2026) -- 1.05M ctx, 128K out ---
  // https://developers.openai.com/api/docs/models/gpt-6.1-sol (y gpt-6.1-terra)
  // Texto + imagen, reasoning.effort default medium, tools solo por Responses
  // API (el que usa el driver). Rechazan temperature/top_p (400); por encima
  // de 272K de entrada: input 2x y output 1.5x. Verificado contra el API
  // oct 27/2026.
  // Sol 6.1: codigo complejo y trabajo profesional, $2/$10 ($0.10 cached,
  //   $2.50 cache write). Effort low..max: NO acepta 'none' (el driver pide
  //   tlNone como low). Admite service_tier "ultrafast" (6x precio).
  Model := 'gpt-6.1-sol';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  // Terra 6.1: rapido y eficiente (razonamiento visual, computer use preciso,
  //   redaccion), $1/$5 ($0.05 cached), la mitad que gpt-5.6-terra. Effort
  //   none..max.
  Model := 'gpt-6.1-terra';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  // --- GPT-6.2 Sol / Astra (oct 31 y nov 3/2026) y GPT-6.3 Astra (dic 11/2026) ---
  // https://developers.openai.com/api/docs/models/gpt-6.2-sol (gpt-6.2-astra,
  // gpt-6.3-astra). 1.05M ctx (922K de entrada), 128K out. Responses, Chat
  // Completions y Batch. Verificado contra el API dic 12/2026: effort SOLO
  // low/medium/high/xhigh/max ('none' y 'minimal' dan 400; el driver pide
  // tlNone/tlMinimal como low) y temperature da 400 (el gate gpt-6 de
  // ModelRequiresDefaultSampling ya lo omite). Por encima de 272K de entrada:
  // input 2x y output 1.5x. Fast 2x; ultrafast 3x hasta feb 28/2027 (luego 6x).
  // Sol 6.2: texto + imagen, $2/$10 ($0.10 cached).
  Model := 'gpt-6.2-sol';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlMedium');

  // Astra 6.2 y 6.3: el "general-purpose" de OpenAI, $8/$40 ($0.40 cached).
  // 6.3 acepta ademas audio de entrada (el driver no lo declara: Responses API
  // sin cap_Audio probado). Computer use igual que gpt-6-astra: opt-in con
  // cap_ComputerUse.
  for Model in TArray<string>.Create('gpt-6.2-astra', 'gpt-6.3-astra') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Max_Tokens',    '32768');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'True');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');
  end;

  // ------- Generacion de imagenes ------
  // https://platform.openai.com/docs/guides/images
  // ModelCaps=[]: usa endpoint dedicado; Gap=[cap_GenImage] activa InternalRunImageGeneration
  // Familia gpt-image-2.5 (sep 2026): flare = rapido y de alta calidad,
  // sunburst = premium para edicion fina. Ambos con fondo transparente real
  // y calidad xhigh/max. Endpoints: /images/generations y /images/edits.
  // gpt-image-2.6-flare / -sunburst (oct 29/2026): mismos endpoints; agregan
  // un ajuste de complejidad, ediciones guiadas por marcas, salida SVG y GIF
  // animado (ver la guia de imagen). Flare: $8 entrada / $30 salida por 1M de
  // tokens de imagen.
  for Model in TArray<string>.Create('gpt-image-2.6-flare', 'gpt-image-2.6-sunburst',
                'gpt-image-2.5-flare', 'gpt-image-2.5-flare-2026-09-08',
                'gpt-image-2.5-sunburst', 'gpt-image-2.5-sunburst-2026-09-08') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',       '[]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',     '[cap_GenImage]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',     'False');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ResponseTimeOut', '36000');
  end;

  // gpt-image-2 (y gpt-image-2-2026-04-21) se APAGAN el 10 feb 2027;
  // reemplazo: gpt-image-2.6-sunburst o -flare. Convertir en alias despues.
  Model := 'gpt-image-2';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',       '[]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',     '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',     'False');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ResponseTimeOut', '36000');

  Model := 'gpt-image-1';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',      '[]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',    '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',    'False');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ResponseTimeOut', '36000');

  // dall-e-2 / dall-e-3: APAGADOS ("The model does not exist", verificado oct
  // 27/2026). Alias de gpt-image-1 para no romper configuraciones guardadas:
  // GetBaseModel lo resuelve antes de armar el payload, asi que no se mandan
  // los parametros propios de dall-e.
  for Model in TArray<string>.Create('dall-e-3', 'dall-e-2') do
  begin
    TAiChatFactory.Instance.RegisterCustomModel('OpenAi', Model, 'gpt-image-1');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',       '[]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',     '[cap_GenImage]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',     'False');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ResponseTimeOut', '36000');
  end;

  Model := 'gpt-image-1.5';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',       '[]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',     '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',     'False');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ResponseTimeOut', '36000');

  // Resto de la familia gpt-image visible en /v1/models (jul 2026). Sin estas
  // entradas heredan los defaults del driver (ModelCaps=[cap_Image]) -> gap
  // vacio -> la peticion sale por /responses -> "model was not found".
  for Model in TArray<string>.Create('chatgpt-image-latest', 'gpt-image-1-mini', 'gpt-image-2-2026-04-21') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',       '[]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',     '[cap_GenImage]');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',     'False');
    TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ResponseTimeOut', '36000');
  end;

  // ------- Audio TTS -- ModelCaps=[]: usa endpoint TTS dedicado ------
  // Gap=[cap_GenAudio] activa InternalRunSpeechGeneration
  // https://platform.openai.com/docs/guides/audio
  // DEPRECADO por OpenAI el 2026-10-01 (junto con tts-1 / tts-1-hd), apagado
  // el 2027-01-06. OpenAI recomienda gpt-realtime-2.1-mini (realtime).
  Model := 'gpt-4o-mini-tts';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',    '[]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps',  '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active',  'False');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Voice',        'alloy');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Voice_Format', 'mp3');

  // ------- Transcripcion (STT) -- cap_Audio: procesa audio nativo ------
  // Usar con ChatMode = cmTranscription
  // gpt-transcribe: recomendado para archivos/batch (WER 8.98% vs 15.21% whisper)
  Model := 'gpt-transcribe';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  // gpt-live-transcribe: transcripcion en vivo de baja latencia (Realtime)
  Model := 'gpt-live-transcribe';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  // gpt-4o-transcribe, gpt-4o-mini-transcribe, gpt-4o-transcribe-diarize y
  // whisper-1: DEPRECADOS por OpenAI el 2026-08-26, apagado el 2027-02-26.
  // Se mantienen registrados mientras funcionen; migrar a los dos de arriba.
  Model := 'gpt-4o-transcribe';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  Model := 'gpt-4o-mini-transcribe';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  Model := 'gpt-4o-transcribe-diarize';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  // whisper-1 -- STT legacy via /v1/audio/transcriptions
  Model := 'whisper-1';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'Tool_Active', 'False');

  // gpt-4o-audio-preview / gpt-4o-mini-audio-preview: APAGADOS (model_not_found,
  // verificado oct 27/2026); entradas eliminadas. Sus sucesores (gpt-audio*)
  // solo hablan audio por Chat Completions y este driver usa Responses API:
  // para voz usar GPT-Live (TAiOpenAiLiveChat) o el Realtime.

  // ------- Perfiles personalizados (aa_*) ------
  // GPT-4.1 con soporte PDF nativo (file API de OpenAI)
  TAiChatFactory.Instance.RegisterCustomModel('OpenAi', 'aa_gpt-4.1-pdf', 'gpt-4.1');
  Model := 'aa_gpt-4.1-pdf';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ModelCaps',   '[cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'SessionCaps', '[cap_Image, cap_Pdf]');

  // o3 con nivel de razonamiento alto
  TAiChatFactory.Instance.RegisterCustomModel('OpenAi', 'aa_o3-high', 'o3');
  Model := 'aa_o3-high';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');

  // o4-mini -- niveles de razonamiento alto y bajo
  TAiChatFactory.Instance.RegisterCustomModel('OpenAi', 'aa_o4-mini-high', 'o4-mini');
  Model := 'aa_o4-mini-high';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlHigh');

  TAiChatFactory.Instance.RegisterCustomModel('OpenAi', 'aa_o4-mini-low', 'o4-mini');
  Model := 'aa_o4-mini-low';
  TAiChatFactory.Instance.RegisterUserParam('OpenAi', Model, 'ThinkingLevel', 'tlLow');

  // ------------------------- GEMINI ----------------------------------
  // https://ai.google.dev/gemini-api/docs/models
  // Ultima actualizacion: Sep 29 2026 (contra la doc oficial, SIN prueba
  // runtime: no habia API key). Default del driver: gemini-3.8-flash.
  // La familia 2.5 sigue registrada pero Google la limita a cuentas que ya
  // la usaban; para un usuario nuevo falla.
  // ------------------------- GEMINI ----------------------------------

  // --- Valores globales por defecto para todos los modelos Gemini ---
  TAiChatFactory.Instance.RegisterUserParam('Gemini', 'Max_Tokens',  '32768');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', 'SessionCaps', '[cap_Image]');

  // ------- Familia Gemini 3.x (2026) ------

  // ------- Gemini 3.1 Pro Preview -- flagship, 2M ctx, multimodal completo + reasoning ------
  Model := 'gemini-3.1-pro-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlHigh');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // ------- Gemini 3 Flash Preview -- balance velocidad/calidad, multimodal + reasoning ------
  Model := 'gemini-3-flash-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // ------- Gemini 3.1 Flash Lite -- economico, multimodal + reasoning ------
  Model := 'gemini-3.1-flash-lite';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlLow');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // ------- Familia Gemini 3.5/3.6 (may-jul 2026, GA) ------
  // Sampling params (temperature/topP/topK) deprecados en esta familia:
  // el driver los omite automaticamente.

  // gemini-3.5-flash -- DEPRECADO oct 8/2026: el API ya enruta sus peticiones
  // a gemini-3.6-flash (sin fecha de apagado). Alias del sucesor para que los
  // params y la facturacion correspondan al modelo que de verdad responde.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-3.5-flash', 'gemini-3.6-flash');
  Model := 'gemini-3.5-flash';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // gemini-flash-latest -- alias movil del API que apunta al flash GA mas
  // reciente (lo resuelve Google, no el registro)
  Model := 'gemini-flash-latest';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // gemini-3.6-flash -- GA (jul 21/2026): mejor eficiencia de tokens y
  // planificacion agentica, mas barato que 3.5 Flash
  Model := 'gemini-3.6-flash';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // gemini-3.5-flash-lite -- GA (jul 21/2026): baja latencia, subagentes
  Model := 'gemini-3.5-flash-lite';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlLow');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // ------- Familia Gemini 3.7/3.8 (ago-sep 2026, estables) ------
  // 1M ctx, 65K output; entrada texto/imagen/video/audio/PDF; function calling,
  // Google Search, code execution, url context, structured output y computer
  // use (preview). Thinking solo low/medium/high: 'minimal' da error y no se
  // puede apagar (el driver lleva tlMinimal/tlNone a LOW). Sampling omitido
  // (familia 3.5+). Sin prueba runtime.

  // gemini-3.8-flash -- estable (sep 2026): DEFAULT DEL DRIVER
  Model := 'gemini-3.8-flash';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // gemini-3.7-flash -- DEPRECADO oct 8/2026: el API ya enruta sus peticiones
  // a gemini-3.8-flash (sin fecha de apagado). Alias del sucesor.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-3.7-flash', 'gemini-3.8-flash');
  Model := 'gemini-3.7-flash';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // ------- Gemini 4 Argon (GA oct 13/2026) -- razonador flagship ------
  // https://ai.google.dev/gemini-api/docs/generate-content/latest-model
  // SIN prueba runtime (no hay cuenta de Gemini): revisado contra la doc oct
  // 27/2026. Diferencias con 3.x que maneja el driver:
  //  - ventana UNIFICADA de 1M tokens (entrada + thinking + salida). Tope de
  //    salida por peticion: 32K sin streaming, 64K en streaming.
  //  - thinkingLevel LOW/MEDIUM/HIGH (default MEDIUM); thinkingBudget
  //    deprecado. El driver manda thinkingLevel (gate por version >= 3).
  //  - temperature/topP/topK/candidateCount deprecados: el driver no los manda
  //    (version >= 3.5).
  //  - cache EXPLICITO (cachedContents) NO soportado: da error. Solo cache
  //    implicito (>= 4096 tokens). No usar MediaFile.CacheName con este modelo.
  //  - el thinking cuenta dentro de maxOutputTokens.
  //  - la doc pide timeouts de cliente de al menos 20 minutos.
  // Precio intro hasta nov 30/2026: $2/$10 (luego $4/$20); sin free tier.
  // cap_CodeInterpreter no se declara: la doc de Argon no lo menciona.
  //
  // DEPRECADO dic 1/2026: desde el 15 dic 2026 el API enruta gemini-4-argon a
  // gemini-4-carbon, cobrado a tarifa de Carbon. Queda como alias de Carbon
  // (GetBaseModel lo resuelve antes de armar el request) con sus mismos params.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-4-argon', 'gemini-4-carbon');
  Model := 'gemini-4-argon';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel',   'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'True');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '1200000');

  // ------- Gemini 4 Carbon / Neon / Hydrogen (GA nov 10, 18 y 12/2026) ------
  // https://ai.google.dev/gemini-api/docs/models (revisado dic 12/2026, SIN
  // prueba runtime: la GEMINI_API_KEY da "API key not valid").
  // 1M ctx, entrada texto/imagen/audio/video/documentos. Misma superficie que
  // Argon (thinkingLevel, sin sampling; el gate por version >= 3 los cubre).
  //  - Carbon: el de mas razonamiento (sucesor de Argon). Puede gastar mas
  //    tokens de thinking: la doc pide revisar max_output_tokens y timeouts.
  //  - Neon: frontier y mas rapido que Carbon; thinking low/medium/high/xhigh
  //    (default high).
  //  - Hydrogen: codigo y agentes del dia a dia, rapido y eficiente; el que la
  //    doc recomienda para proyectos nuevos. Thinking hasta xhigh.
  // XHIGH: el driver lo manda solo a neon/hydrogen (tlXHigh/tlMax).
  // Desde ene 12/2027 la escritura de cache en Gemini 4 cuesta 1.25x.
  Model := 'gemini-4-carbon';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel',   'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'True');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '1200000');

  for Model in TArray<string>.Create('gemini-4-neon', 'gemini-4-hydrogen') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '32768');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
      '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
      '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel',   'tlMedium');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'True');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '600000');
  end;

  // ------- Gemini 3.8 TTS (estables, sep 22 2026) ------
  // Reemplazo oficial de gemini-2.5-flash-preview-tts. Mismo schema en ambos.
  // La doc presenta la API nueva /interactions, pero la guia de migracion
  // sigue cubriendo generateContent, que es lo que usa el driver.
  Model := 'gemini-3.8-flash-tts';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',       '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',     '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'False');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Voice',           'Sol=Kore,Gustavo=Puck');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '36000');

  Model := 'gemini-3.8-flash-lite-tts';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',       '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',     '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'False');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Voice',           'Sol=Kore,Gustavo=Puck');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '36000');

  // ------- Gemini 3.1 Flash TTS Preview -- TTS nueva generacion ------
  // Desde jun 17/2026 soporta streaming via streamGenerateContent
  Model := 'gemini-3.1-flash-tts-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',       '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',     '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'False');

  // ------- Gemini 3.1 Flash Image Preview -- imagen + chat ------
  Model := 'gemini-3.1-flash-image-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // ------- Familia Nano Banana GA (may-jun 2026) ------
  // OJO: los Imagen 4.0 (imagen-4.0-*-generate-001) se APAGAN el 17 ago 2026.
  // Nano Banana 2.1 (GA oct 6/2026): generacion y edicion conversacional.
  // Resoluciones 1K/2K/4K (ImageParams.Params 'imageSize') y relaciones
  // extremas 1:4, 4:1, 1:8, 8:1 ('aspectRatio'). Sin prueba runtime.
  // Nano Banana 3 (GA dic 8/2026, solo tier pago): transparencia, capas,
  // edicion con mascara y salida hasta 8K. Nano Banana 2.1 sigue sin fecha
  // de apagado. Sin prueba runtime.
  Model := 'gemini-nano-banana-3';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  Model := 'gemini-nano-banana-2.1';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // Nano Banana 2 (GA del flash-image, may 28/2026); soporta video-to-image.
  // DEPRECADO oct 6/2026 sin fecha de apagado: migrar a gemini-nano-banana-2.1
  Model := 'gemini-3.1-flash-image';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // Nano Banana Pro (GA may 28/2026)
  Model := 'gemini-3-pro-image';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // Nano Banana 2 Lite (GA jun 30/2026): imagen ultra-rapida y economica
  Model := 'gemini-3.1-flash-lite-image';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // ------- Veo 3.1 -- video nueva generacion ------
  // OJO: veo-2.0 y veo-3.0 fueron APAGADOS el 30 jun 2026 — usar solo 3.1
  Model := 'veo-3.1-generate-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // ------- Gemini Omni 1.2 Flash (GA nov 5/2026) -- video con audio nativo ------
  // Generacion, edicion y extension de video. Sin prueba runtime.
  Model := 'gemini-omni-1.2-flash';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // gemini-omni-1.1-flash: DEPRECADO; el API lo enruta a omni-1.2-flash desde
  // el 10 dic 2026. Alias.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-omni-1.1-flash', 'gemini-omni-1.2-flash');
  Model := 'gemini-omni-1.1-flash';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // ------- Gemini Omni Flash (preview jun 30/2026) -- video 3-10s 720p ------
  // Ya no figura en la lista de modelos (oct 2026); sucesor gemini-omni-1.1-flash
  Model := 'gemini-omni-flash-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // ------- Gemini 2.5 Computer Use -- APAGADO (lista de modelos, oct 2026) ------
  // https://ai.google.dev/gemini-api/docs/computer-use
  // Era el modelo dedicado del tool nativo computerUse. Queda como alias de
  // gemini-3.8-flash, que trae computer use (preview); el driver decide el
  // tool por cap_ComputerUse, no por el nombre del modelo.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-2.5-computer-use-preview-10-2025', 'gemini-3.8-flash');
  Model := 'gemini-2.5-computer-use-preview-10-2025';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',    '[cap_Image, cap_ComputerUse]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',  '[cap_Image, cap_ComputerUse]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',  'True');

  // ------- Familia 2.5 ------
  // DEPRECADOS dic 1/2026: el API enruta gemini-2.5-pro a gemini-3.8-flash y
  // gemini-2.5-flash a gemini-3.5-flash-lite, con cambios que rompen
  // (thinking_level en vez de thinking_budget, sin sampling). Quedan como alias
  // de su destino para que el driver arme el request de la familia 3.x.
  // gemini-2.5-flash-lite NO esta deprecado.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-2.5-flash', 'gemini-3.5-flash-lite');
  Model := 'gemini-2.5-flash';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlLow');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'True');

  // ------- Gemini 2.5 Flash Lite -- budget/rapido, multimodal ------
  Model := 'gemini-2.5-flash-lite';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '32768');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf]');

  // gemini-2.5-pro -> alias de gemini-3.8-flash (ver arriba)
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-2.5-pro', 'gemini-3.8-flash');
  Model := 'gemini-2.5-pro';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'True');

  // ------- Gemini 3 Pro Preview -- APAGADO por Google ------
  // Queda como alias de gemini-3.1-pro-preview (su sucesor) para no romper
  // configuraciones existentes: el driver envia el modelo base.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'gemini-3-pro-preview', 'gemini-3.1-pro-preview');
  Model := 'gemini-3-pro-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Max_Tokens',   '65536');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch, cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlHigh');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',   'True');

  // ------- TTS -- ModelCaps=[]: usa endpoint TTS dedicado ------
  // Gap=[cap_GenAudio] activa InternalRunSpeechGeneration
  // https://ai.google.dev/gemini-api/docs/speech-generation
  Model := 'gemini-2.5-flash-preview-tts';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',       '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',     '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'False');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Voice',           'Sol=Kore,Gustavo=Puck');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '36000');

  Model := 'gemini-2.5-pro-preview-tts';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',       '[]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',     '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'False');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Voice',           'Sol=Kore,Gustavo=Puck');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '36000');

  // ------- Generacion de imagenes via completions ------
  // cap_GenImage en ModelCaps y SessionCaps: InternalRunCompletions + responseModalities=[IMAGE]
  // https://ai.google.dev/gemini-api/docs/image-generation
  // Nota: 'gemini-2.5-flash-image-preview' (nombre anterior, devuelve 404 en v1beta)
  Model := 'gemini-2.5-flash-image';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // OJO: se anuncio su apagado para el 2 oct 2026, pero la lista de modelos
  // de oct 27/2026 todavia lo muestra (sin estado). No se convierte en alias
  // hasta poder verificarlo con una llamada real (no hay cuenta de Gemini).

  // ------- Gemini 3 Pro Image (Nano Banana Pro) -- generacion de imagenes avanzada ------
  // https://ai.google.dev/gemini-api/docs/image-generation
  // Nota: no soporta ThinkingLevel (INVALID_ARGUMENT si se envía)
  Model := 'gemini-3-pro-image-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active', 'False');

  // ------- Imagen 4 (via Gemini API :predict endpoint) ------
  // ModelCaps=[]: usa endpoint :predict; Gap=[cap_GenImage] activa InternalRunNativeImageGeneration
  // https://ai.google.dev/gemini-api/docs/imagen
  // Params via ImageParams.Params: aspectRatio (1:1 3:4 4:3 9:16 16:9), imageSize (1K 2K), personGeneration
  // APAGADOS el 17 ago 2026. Los tres nombres quedan como alias de Nano
  // Banana 2.1 (gemini-nano-banana-2.1; antes de oct 27/2026 apuntaban a
  // gemini-3.1-flash-image, hoy deprecado) con sus capacidades: la generacion
  // pasa del endpoint :predict a completions con responseModalities=[IMAGE],
  // y el codigo existente sigue funcionando. ImageParams.aspectRatio se sigue
  // enviando (imageConfig); personGeneration puede no aplicar.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'imagen-4.0-generate-001',       'gemini-nano-banana-2.1');
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'imagen-4.0-fast-generate-001',  'gemini-nano-banana-2.1');
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'imagen-4.0-ultra-generate-001', 'gemini-nano-banana-2.1');
  for Model in TArray<string>.Create('imagen-4.0-generate-001', 'imagen-4.0-fast-generate-001', 'imagen-4.0-ultra-generate-001') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',       '[cap_Image, cap_GenImage]');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',     '[cap_Image, cap_GenImage]');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',     'False');
    TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ResponseTimeOut', '120000');
  end;

  // ------- Generacion de video (Veo) ------
  // ModelCaps=[cap_Image]: acepta imagen de entrada
  // SessionCaps agrega cap_GenVideo: Gap activa InternalRunImageVideoGeneration
  // https://ai.google.dev/gemini-api/docs/video
  // RETIRADOS: veo-2.0-generate-001 y veo-3.0-generate-preview fueron APAGADOS
  // por Google el 30 jun 2026 — los perfiles aa_veo-2.0/aa_veo-3.0 se eliminan
  // del registro; usar aa_veo-3.1-generate-preview.

  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_veo-3.1-generate-preview', 'veo-3.1-generate-preview');
  Model := 'aa_veo-3.1-generate-preview';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',    '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',  '[cap_Image, cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Tool_Active',  'False');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'Asynchronous', 'False');

  // ------- Perfiles personalizados (aa_*) ------
  // Los aa_gemini-2.5-* apuntan desde dic 2026 a gemini-3.8-flash: la familia
  // 2.5 se enruta a la 3.x y GetBaseModel no encadena alias.
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-2.5-pro-pdf', 'gemini-3.8-flash');
  Model := 'aa_gemini-2.5-pro-pdf';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_Pdf]');

  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-2.5-flash-pdf', 'gemini-3.8-flash');
  Model := 'aa_gemini-2.5-flash-pdf';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_Pdf]');

  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-2.5-flash-code-interpreter', 'gemini-3.8-flash');
  Model := 'aa_gemini-2.5-flash-code-interpreter';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Pdf, cap_CodeInterpreter, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Pdf, cap_CodeInterpreter, cap_WebSearch]');

  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-2.5-flash-web-search', 'gemini-3.8-flash');
  Model := 'aa_gemini-2.5-flash-web-search';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_WebSearch]');

  // Los mismos perfiles sobre gemini-3.8-flash (los de 2.5 solo sirven a
  // cuentas que ya usaban esa familia)
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-3.8-flash-pdf', 'gemini-3.8-flash');
  Model := 'aa_gemini-3.8-flash-pdf';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_Pdf]');

  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-3.8-flash-code-interpreter', 'gemini-3.8-flash');
  Model := 'aa_gemini-3.8-flash-code-interpreter';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Pdf, cap_CodeInterpreter, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Pdf, cap_CodeInterpreter, cap_WebSearch]');

  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-3.8-flash-web-search', 'gemini-3.8-flash');
  Model := 'aa_gemini-3.8-flash-web-search';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',   '[cap_Image, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps', '[cap_Image, cap_WebSearch]');

  // Gemini 3 Pro: thinking bajo (respuesta rapida, bajo costo de tokens de razonamiento)
  // gemini-3-pro-preview fue apagado: el perfil apunta a su sucesor (el
  // alias no se encadena, GetBaseModel resuelve un solo nivel)
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-3-pro-fast', 'gemini-3.1-pro-preview');
  Model := 'aa_gemini-3-pro-fast';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlLow');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch]');

  // Gemini 3.1 Pro: thinking bajo (respuesta rapida)
  TAiChatFactory.Instance.RegisterCustomModel('Gemini', 'aa_gemini-3.1-pro-fast', 'gemini-3.1-pro-preview');
  Model := 'aa_gemini-3.1-pro-fast';
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ThinkingLevel', 'tlLow');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'ModelCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('Gemini', Model, 'SessionCaps',
    '[cap_Image, cap_Audio, cap_Video, cap_Pdf, cap_WebSearch]');

  // ------------------------- GROQ ----------------------------------
  // https://console.groq.com/docs/models
  // Ultima actualizacion: Sep 28 2026 — verificado contra GET /models y con
  // llamadas reales. Groq retiro los llama-3.x (model_not_found): quedan
  // alias hacia gpt-oss para que el codigo previo siga funcionando.
  // ------------------------- GROQ ----------------------------------

  // --- Valores globales por defecto para todos los modelos Groq ---
  TAiChatFactory.Instance.RegisterUserParam('Groq', 'Max_Tokens',    '8192');
  TAiChatFactory.Instance.RegisterUserParam('Groq', 'Tool_Active',   'True');
  TAiChatFactory.Instance.RegisterUserParam('Groq', 'ModelCaps',     '[]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', 'SessionCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', 'ThinkingLevel', 'tlDefault'); // Reset al cambiar modelo
  TAiChatFactory.Instance.RegisterUserParam('Groq', 'Format',        '');          // Reset reasoning_format al cambiar modelo

  // ------- Modelos de produccion -- texto/chat ------
  // RETIRADOS sep 2026 (model_not_found, fuera de /models): llama-3.1-8b-instant
  // y llama-3.3-70b-versatile. Alias al reemplazo mas cercano: el rapido y el
  // de calidad. Los alias heredan solo los params globales de Groq.
  TAiChatFactory.Instance.RegisterCustomModel('Groq', 'llama-3.1-8b-instant',    'openai/gpt-oss-20b');
  TAiChatFactory.Instance.RegisterCustomModel('Groq', 'llama-3.3-70b-versatile', 'openai/gpt-oss-120b');

  // gpt-oss-20b (default del driver desde sep 2026): 131K ctx, 65K output, ~1000 t/s, reasoning + code_interpreter (include_reasoning API)
  Model := 'openai/gpt-oss-20b';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Max_Tokens',    '65536');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ModelCaps',    '[cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'SessionCaps',  '[cap_Reasoning, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ThinkingLevel', 'tlMedium');

  // gpt-oss-120b: 131K ctx, 65K output, ~500 t/s, reasoning (include_reasoning API)
  // OJO ago 2026: NO acepta imagenes ("content must be a string") — verificado
  // runtime; cap_Image eliminado. Con llama-4-scout retirado, Groq NO tiene
  // modelo de chat con vision actualmente.
  Model := 'openai/gpt-oss-120b';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Max_Tokens',    '65536');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ThinkingLevel', 'tlMedium');

  // gpt-oss-safeguard-20b: 131K ctx, 65K output, ~1000 t/s, moderacion/seguridad
  // Tool calling: si (no parallel). Sin built-in tools. Sin reasoning ni vision.
  Model := 'openai/gpt-oss-safeguard-20b';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Max_Tokens', '65536');

  // ------- Modelos de razonamiento ------
  // qwen3.6-27b (ago 2026): 131K ctx, reasoning nativo (reasoning_format API).
  // Mismo contrato que el retirado qwen3-32b (verificado runtime): sin params deja
  // <think> crudo en content; 'parsed' -> campo message.reasoning; effort 'none' apaga.
  // reasoning_format: 'parsed' (message.reasoning), 'raw' (<think> tags), 'hidden' (solo resp)
  // reasoning_effort: 'default' (thinking activo), 'none' (non-thinking)
  // Max_Tokens: la API rechaza max_completion_tokens > 16384 (400; verificado
  // sep 28 2026 — antes estaba en 40960 y el modelo no respondia)
  Model := 'qwen/qwen3.6-27b';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Max_Tokens',    '16384');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Format',        'parsed');

  // qwen3.8-27b (sep 2026): 131K ctx. Verificado runtime: responde sin
  // razonamiento visible (ni message.reasoning con 'parsed' ni <think> crudo),
  // asi que se registra como modelo de chat, sin cap_Reasoning. La API rechaza
  // max_completion_tokens > 16384 (400 invalid_request_error).
  Model := 'qwen/qwen3.8-27b';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Max_Tokens', '16384');

  // RETIRADO ago 2026: qwen/qwen3-32b — alias hacia qwen3.6-27b para codigo previo
  TAiChatFactory.Instance.RegisterCustomModel('Groq', 'qwen/qwen3-32b', 'qwen/qwen3.6-27b');

  // DEPRECATED 10/02/25 — usar llama-3.3-70b-versatile
  // deepseek-r1-distill-llama-70b eliminado
  // DEPRECATED 07/14/25 — reemplazado por qwen (hoy qwen3.6-27b)
  // qwen-qwq-32b eliminado

  // ------- Vision ------
  // RETIRADOS: llama-4-scout (ago 2026) y llama-4-maverick (03/09/26).
  // Groq NO tiene modelo de chat con vision actualmente (gpt-oss-120b es solo texto).

  // RETIRADOS 04/15/26: moonshotai/kimi-k2-instruct y kimi-k2-instruct-0905
  // (usar openai/gpt-oss-120b, o el driver Kimi nativo con kimi-k3)

  // ------- Arabe ------
  // allam-2-7b: 4K ctx, bilingue arabe/ingles (SDAIA), sin tools
  Model := 'allam-2-7b';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Max_Tokens',  '4000');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Tool_Active', 'False');

  // meta-llama/llama-prompt-guard-2-22m/-86m: clasificadores de seguridad de
  // prompts (512 ctx) — no son modelos de chat, no se registran

  // ------- Sistemas agentes con herramientas integradas ------
  // NO DISPONIBLES sep 2026: groq/compound y groq/compound-mini (web search +
  // code execution server-side) responden model_not_found y no aparecen en
  // GET /models. Sin alias a proposito: no hay reemplazo con web search, y
  // redirigirlos cambiaria el comportamiento en silencio. Para ejecutar codigo
  // queda openai/gpt-oss-20b (cap_CodeInterpreter).

  // ------- Audio STT -- cap_Audio: procesa audio nativo ------
  // Usar con ChatMode = cmTranscription
  // https://console.groq.com/docs/speech-text
  Model := 'whisper-large-v3';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Tool_Active', 'False');

  Model := 'whisper-large-v3-turbo';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Tool_Active', 'False');

  // ------- Audio TTS -- ModelCaps=[]: usa endpoint TTS dedicado ------
  // Gap=[cap_GenAudio] activa InternalRunSpeechGeneration
  // https://console.groq.com/docs/text-to-speech
  // Orpheus TTS (Canopy Labs) -- unico TTS disponible en Groq (playai-tts decommissioned 12/31/25)
  // https://console.groq.com/docs/text-to-speech/orpheus
  // Voces ingles: autumn, diana, hannah, austin, daniel, troy
  Model := 'canopylabs/orpheus-v1-english';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Tool_Active', 'False');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Voice',       'austin');

  // Voces arabe: fahad, sultan, lulwa, noura
  Model := 'canopylabs/orpheus-arabic-saudi';
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Tool_Active', 'False');
  TAiChatFactory.Instance.RegisterUserParam('Groq', Model, 'Voice',       'lulwa');

  // playai-tts y playai-tts-arabic: ELIMINADOS (decommissioned 12/31/25)

  // ===========================================================================
  // CLAUDE — CONFIGURACION GLOBAL
  // Fuente: https://platform.claude.com/docs/en/about-claude/models/overview
  // Todos los modelos actuales soportan de forma nativa:
  //   - Vision (imagenes + PDF)
  //   - Extended Thinking (razonamiento CoT)
  //   - Web Search (via tool nativa de Anthropic)
  //   - Tool calling
  // Contexto estandar: 200K tokens
  // Contexto extendido (1M, beta): Opus 4.6, Sonnet 4.6, Sonnet 4.5, Sonnet 4
  //   Requiere header: context-1m-2025-08-07
  //
  // ModelCaps  = capacidades nativas del modelo (SetModelCaps sincroniza NativeInputFiles + ChatMediaSupports)
  // SessionCaps = capacidades deseadas en la sesion (SetSessionCaps sincroniza NativeOutputFiles + EnabledFeatures)
  //   Gap = SessionCaps - ModelCaps -> determina que bridges/tools se activan en RunNew
  //   Sin gap (SessionCaps = ModelCaps) -> llamada directa a InternalRunCompletions
  // ===========================================================================
  // Busqueda web OPT-IN (desde v4.0, nov 2026). Con cap_WebSearch en ModelCaps el
  // driver declara web_search_20260209 en CADA llamada, y Anthropic le suma su
  // code_execution: una pregunta trivial pasaba de ~220 a ~2.400 tokens de
  // entrada en haiku-4-5 y a ~6.000 en fable-5-2. Ningun modelo la trae ya por
  // defecto (salvo los perfiles aa_*-agent). Para activarla, agregar
  // cap_WebSearch a ModelCaps Y a SessionCaps (en la conexion o con
  // RegisterUserParam por modelo); solo en SessionCaps abriria el puente de
  // busqueda externo (gap) en lugar de la busqueda nativa de Claude.
  TAiChatFactory.Instance.RegisterUserParam('Claude', 'Max_Tokens', '16000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', 'Tool_Active', 'False');
  TAiChatFactory.Instance.RegisterUserParam('Claude', 'Asynchronous', 'False');

  // ===========================================================================
  // CLAUDE HAIKU 4.5  |  Alias: claude-haiku-4-5
  // El mas rapido, inteligencia cercana a frontera
  // Contexto:     200K tokens
  // Max output:   64K tokens
  // Thinking:     Extended thinking (SIN Adaptive thinking)
  // Precio:       $1 / $5 MTok (input / output)
  // Cutoff datos: Jul 2025 (conocimiento fiable: Feb 2025)
  // ===========================================================================
  Model := 'claude-haiku-4-5-20251001';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '16000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // CLAUDE HAIKU 5.5  |  claude-haiku-5-5  [HAIKU ACTUAL, oct 7 2026]
  // Sucesor de Haiku 4.5: 1M ctx / 128K out. $0.10 / $0.50 MTok con prompts
  // de hasta 100K tokens; $0.50 / $2.50 por encima.
  // Cambios que rompen frente a Haiku 4.5 (el driver los maneja):
  //  - thinking solo adaptativo: {enabled, budget_tokens} = 400. Viene
  //    ACTIVO por defecto; effort por defecto MEDIUM (low..max).
  //  - temperature/top_p/top_k distintos del default = 400: no se envian.
  //  - clasificadores (refusal) SIN fallback server-side: una lista de
  //    fallbacks = 400, el driver omite RefusalFallbackModel.
  //  - tokenizer nuevo: ~30% mas tokens que Haiku 4.5 para el mismo texto.
  // Acepta mensajes system a mitad de conversacion, web_search_20260209 y
  // forzar una tool (a diferencia de Opus/Sonnet 5.5).
  // Verificado contra el API oct 27/2026.
  // ===========================================================================
  Model := 'claude-haiku-5-5';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '16000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // CLAUDE SONNET 4 y OPUS 4 (claude-*-4-20250514)  |  RETIRADOS
  // El API responde not_found_error (verificado oct 27/2026). Sus nombres
  // quedan como alias del sucesor actual de cada linea para no romper
  // configuraciones guardadas.
  // ===========================================================================
  TAiChatFactory.Instance.RegisterCustomModel('Claude', 'claude-sonnet-4-20250514', 'claude-sonnet-5-5');
  TAiChatFactory.Instance.RegisterCustomModel('Claude', 'claude-sonnet-4-0',        'claude-sonnet-5-5');
  TAiChatFactory.Instance.RegisterCustomModel('Claude', 'claude-opus-4-20250514',   'claude-opus-5-5');
  TAiChatFactory.Instance.RegisterCustomModel('Claude', 'claude-opus-4-0',          'claude-opus-5-5');
  for Model in TArray<string>.Create('claude-sonnet-4-20250514', 'claude-sonnet-4-0', 'claude-opus-4-20250514', 'claude-opus-4-0') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
    TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');
  end;

  // ===========================================================================
  // CLAUDE OPUS 4.1  |  RETIRADO el 5 ago 2026: alias de claude-opus-5-5
  // (ver el bloque de la generacion sep 2026, mas abajo). Estos params se
  // aplican al nombre viejo y son los del modelo que ahora lo atiende.
  // ===========================================================================
  Model := 'claude-opus-4-1-20250805';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // CLAUDE SONNET 4.5  |  Alias: claude-sonnet-4-5  [Legacy]
  // Equilibrio velocidad / inteligencia — generacion 4.5
  // Contexto:     200K tokens (1M tokens beta disponible)
  // Max output:   64K tokens
  // Thinking:     Extended thinking + Adaptive thinking
  // Precio:       $3 / $15 MTok
  // Cutoff datos: Jul 2025 (conocimiento fiable: Ene 2025)
  // ===========================================================================
  Model := 'claude-sonnet-4-5-20250929';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '16000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // CLAUDE OPUS 4.5  |  Alias: claude-opus-4-5  [Legacy]
  // Mejor en codificacion y tareas de agente complejas — generacion 4.5
  // Contexto:     200K tokens
  // Max output:   64K tokens
  // Thinking:     Extended thinking + Adaptive thinking
  // Precio:       $5 / $25 MTok
  // Cutoff datos: Ago 2025 (conocimiento fiable: May 2025)
  // ===========================================================================
  Model := 'claude-opus-4-5-20251101';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '16000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // CLAUDE SONNET 4.6  |  Alias: claude-sonnet-4-6  [MODELO ACTUAL]
  // Mejor equilibrio velocidad / inteligencia de la familia 4.6
  // Contexto:     200K tokens (1M tokens beta disponible)
  // Max output:   64K tokens
  // Thinking:     Extended thinking + Adaptive thinking
  // Precio:       $3 / $15 MTok
  // Cutoff datos: Ene 2026 (conocimiento fiable: Ago 2025)  <- cutoff mas reciente
  // ===========================================================================
  Model := 'claude-sonnet-4-6';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // CLAUDE OPUS 4.6  |  Alias: claude-opus-4-6  [generacion anterior]
  // El modelo mas inteligente de Anthropic para agentes complejos y codigo
  // Contexto:     200K tokens (1M tokens beta disponible)
  // Max output:   128K tokens  <- unico modelo con salida de 128K
  // Thinking:     Extended thinking + Adaptive thinking
  // Precio:       $5 / $25 MTok
  // Cutoff datos: Ago 2025 (conocimiento fiable: May 2025)
  // ===========================================================================
  Model := 'claude-opus-4-6';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // FAMILIA 4.7/4.8/5 (jul-ago 2026) — thinking ADAPTATIVO OBLIGATORIO
  // budget_tokens y temperature/top_p/top_k devuelven 400 en estos modelos;
  // el driver los maneja automaticamente (thinking adaptive + effort).
  // Todos: 1M contexto, 128K max output, vision + PDF + reasoning + web search.
  // ===========================================================================

  // CLAUDE OPUS 4.7 — generacion anterior de Opus (alta autonomia)
  Model := 'claude-opus-4-7';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // CLAUDE OPUS 4.8 — el Opus 4.x mas capaz (long-horizon, knowledge work)
  Model := 'claude-opus-4-8';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ------- Computer Use (Claude) ------
  // https://docs.claude.com/en/docs/agents-and-tools/tool-use/computer-use-tool
  // Tool actual: computer_toolset_20260801 (ago 2026). Sustituye a computer_20251124,
  // que el API ya rechaza para TODOS los modelos; los anteriores a opus-4-8 se
  // quedaron sin computer use (su lista de tools soportados ya no lo incluye).
  // Verificado contra el API sep 10/2026 — solo lo aceptan:
  //   claude-opus-4-8, claude-opus-5, claude-sonnet-5, claude-fable-5
  // y la generacion sep-oct 2026 (opus-5-5, sonnet-5-5, fable-5-1, haiku-5-5),
  // que en el API de Anthropic SOLO acepta el toolset.
  // NO se activa por defecto: cap_ComputerUse deja que el modelo mueva el raton y
  // el teclado de la maquina, asi que es opt-in explicito del usuario (mismo
  // criterio que gemini-3.5-flash). Para habilitarlo, sobreescribir en la app:
  //   TAiChatFactory.Instance.RegisterUserParam('Claude', 'claude-opus-5',
  //     'ModelCaps',   '[cap_Image, cap_Pdf, cap_Reasoning, cap_WebSearch, cap_ComputerUse]');
  //   TAiChatFactory.Instance.RegisterUserParam('Claude', 'claude-opus-5',
  //     'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning, cap_WebSearch, cap_ComputerUse]');
  // (ver Demos/066-ComputerUseTest)

  // CLAUDE OPUS 5  [MODELO ACTUAL — RECOMENDADO]
  // Sucesor de Opus 4.8 al mismo precio ($5/$25). Thinking activo por defecto.
  // Los clasificadores pueden declinar con stop_reason:"refusal" (el driver lo
  // reporta via OnError).
  Model := 'claude-opus-5';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // CLAUDE SONNET 5  [MODELO ACTUAL — MEJOR PRECIO/CALIDAD]
  // Calidad casi-Opus en codigo/agentes. $3/$15 (intro $2/$10 hasta ago 31/2026).
  // Tokenizer nuevo: ~30% mas tokens que sonnet-4-6 para el mismo texto.
  Model := 'claude-sonnet-5';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // CLAUDE FABLE 5 — tope de capacidad ($10/$50)
  // OJO: requiere retencion de datos de 30 dias en la organizacion (orgs con
  // ZDR reciben 400 en TODA peticion); thinking siempre activo.
  Model := 'claude-fable-5';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // GENERACION SEP 2026: OPUS 5.5 / SONNET 5.5 / FABLE 5.1
  // 1M contexto, 128K output, mismo tokenizer que la familia 5. Cambios que
  // rompen frente a la familia 5 (el driver los maneja):
  //  - el thinking NO se puede apagar ({type:"disabled"} = 400); la
  //    profundidad va por output_config.effort. El driver nunca manda disabled.
  //  - forzar una tool (tool_choice any/tool) = 400: el driver lo baja a auto.
  //  - bloques de thinking atados al modelo y a la conversacion.
  // Revisado sep 29/2026 contra la referencia oficial de modelos.
  // ===========================================================================

  // CLAUDE OPUS 5.5 — sucesor de Opus 5, MAS BARATO ($4/$20). Effort por
  // defecto MEDIUM (Opus 5 era high): fijar ThinkingLevel si se necesita mas.
  Model := 'claude-opus-5-5';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // CLAUDE SONNET 5.5 — sucesor de Sonnet 5, mismo precio ($2/$10). Acepta
  // mensajes system a mitad de conversacion (Sonnet 5 no).
  Model := 'claude-sonnet-5-5';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // CLAUDE FABLE 5.1 — sucesor de Fable 5, mismo precio ($10/$50). Igual que
  // Fable 5: retencion de 30 dias obligatoria (ZDR = 400) y thinking siempre
  // activo.
  Model := 'claude-fable-5-1';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // CLAUDE FABLE 5.2 (nov 2026) — sucesor de Fable 5.1 y MAS BARATO ($8/$40,
  // cache read $0.20). 1M contexto / 128K salida. Misma superficie que 5.1:
  // thinking siempre activo (effort low..max), sin sampling, forzar una tool
  // = 400 (el driver la baja a auto), computer use solo con el toolset y
  // retencion de 30 dias obligatoria (ZDR = 400). Nuevo: fast mode GA
  // ($16/$80, FastMode del driver) y el chequeo de edicion del historial con
  // bloques de thinking aplica a TODAS las cuentas.
  Model := 'claude-fable-5-2';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // CLAUDE OPUS 4.1 — RETIRADO el 5 ago 2026. Sus nombres quedan como alias
  // del reemplazo oficial (claude-opus-5-5) para no romper configuraciones.
  TAiChatFactory.Instance.RegisterCustomModel('Claude', 'claude-opus-4-1-20250805', 'claude-opus-5-5');
  TAiChatFactory.Instance.RegisterCustomModel('Claude', 'claude-opus-4-1',          'claude-opus-5-5');
  Model := 'claude-opus-4-1';
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // ===========================================================================
  // PERFILES PERSONALIZADOS CLAUDE (aa_*)
  // Basados en los modelos actuales de la familia 4.6
  //
  // ModelCaps  = lo que el perfil declara como nativo del modelo
  // SessionCaps = lo que se quiere en la sesion (gap activa bridges automaticos)
  // ===========================================================================
  var BaseName: string;

  // 1. Sonnet 4.6 — Thinking profundo (equilibrio coste/razonamiento)
  //    Gap = [] -> InternalRunCompletions con ThinkingLevel=tlHigh activo
  BaseName := 'aa_claude-sonnet-4-6-thinking';
  TAiChatFactory.Instance.RegisterCustomModel('Claude', BaseName, 'claude-sonnet-4-6');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ThinkingLevel', 'tlHigh');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // 2. Opus 4.6 — Thinking profundo (maxima capacidad de razonamiento)
  //    Gap = [] -> InternalRunCompletions con ThinkingLevel=tlHigh activo
  BaseName := 'aa_claude-opus-4-6-thinking';
  TAiChatFactory.Instance.RegisterCustomModel('Claude', BaseName, 'claude-opus-4-6');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ThinkingLevel', 'tlHigh');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Max_Tokens', '64000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // 3. Opus 4.6 — Agentes (tool calling + TextEditor + Shell habilitados)
  //    Gap = [] -> InternalRunCompletions con Tool_Active=True
  //    cap_TextEditor y cap_Shell en ModelCaps habilitan esos tools via ChatMediaSupports
  BaseName := 'aa_claude-opus-4-6-agent';
  TAiChatFactory.Instance.RegisterCustomModel('Claude', BaseName, 'claude-opus-4-6');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning, cap_WebSearch, cap_TextEditor, cap_Shell]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning, cap_WebSearch, cap_TextEditor, cap_Shell]');

  // 4. Haiku 4.5 — Rapido para clasificacion y tools sencillas (bajo coste)
  //    Gap = [] -> InternalRunCompletions con Tool_Active=True
  BaseName := 'aa_claude-haiku-4-5-tools';
  TAiChatFactory.Instance.RegisterCustomModel('Claude', BaseName, 'claude-haiku-4-5-20251001');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Max_Tokens', '8000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // 5. Sonnet 5 — Thinking profundo (mejor precio/calidad de la familia 5)
  //    El driver envia thinking adaptive + output_config.effort=high
  BaseName := 'aa_claude-sonnet-5-thinking';
  TAiChatFactory.Instance.RegisterCustomModel('Claude', BaseName, 'claude-sonnet-5');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ThinkingLevel', 'tlHigh');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // 6. Opus 5 — Thinking profundo (maxima capacidad de la linea Opus)
  BaseName := 'aa_claude-opus-5-thinking';
  TAiChatFactory.Instance.RegisterCustomModel('Claude', BaseName, 'claude-opus-5');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ThinkingLevel', 'tlHigh');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Max_Tokens', '64000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning]');

  // 7. Opus 5 — Agentes (tool calling + TextEditor + Shell habilitados)
  BaseName := 'aa_claude-opus-5-agent';
  TAiChatFactory.Instance.RegisterCustomModel('Claude', BaseName, 'claude-opus-5');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'Max_Tokens', '32000');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'ModelCaps',  '[cap_Image, cap_Pdf, cap_Reasoning, cap_WebSearch, cap_TextEditor, cap_Shell]');
  TAiChatFactory.Instance.RegisterUserParam('Claude', BaseName, 'SessionCaps', '[cap_Image, cap_Pdf, cap_Reasoning, cap_WebSearch, cap_TextEditor, cap_Shell]');


  // ------------------------- MISTRAL ----------------------------------
  // https://docs.mistral.ai/getting-started/models
  // Ultima actualizacion: Jun 2026
  // ------------------------- MISTRAL ----------------------------------

  // --- Valores globales por defecto para todos los modelos Mistral ---
  // La mayoria soporta vision nativa -> ModelCaps=[cap_Image] por defecto
  TAiChatFactory.Instance.RegisterUserParam('Mistral', 'Max_Tokens',  '16000');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', 'SessionCaps', '[cap_Image]');

  // ------- Modelos frontier/generalistas (vision + reasoning_effort) ------
  // https://docs.mistral.ai/getting-started/models/overview
  // mistral-large-latest -> Mistral Large 4 (public preview oct 6/2026; alias
  // mistral-large-4 / -4-0): vision + tools + razonamiento (bloques 'thinking'
  // en content). reasoning_effort SOLO low/medium/high ('none' da 400,
  // verificado dic 12/2026). Large 3 sigue como mistral-large-2512 (hereda
  // defaults: vision + tools, sin razonamiento).
  Model := 'mistral-large-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ThinkingLevel', 'tlMedium');

  // mistral-medium-latest -> Mistral Medium 3.5 (v26.04), 256K ctx, vision + reasoning_effort + tools
  // Desde dic 2026 reasoning_effort SOLO none|high (low/medium dan 400, como
  // Small 4): con tlMedium el driver manda high; ver driver
  Model := 'mistral-medium-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ThinkingLevel', 'tlMedium');

  // mistral-small-latest -> Mistral Small 4 (v26.03), 256K ctx, vision + reasoning_effort + tools
  // Razonamiento configurable via reasoning_effort (low/medium/high); ver driver
  // Small 4 solo acepta reasoning_effort none|high (oct 2026): sin ThinkingLevel fijado no se envia
  // (modo rapido); con tlMedium/tlHigh el driver manda high y con tlLow, none.
  Model := 'mistral-small-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');

  // ------- Ministral (edge models) (vision + tools) ------
  // ministral-14b-latest -> 262K ctx, vision + tools
  // ministral-8b-latest  -> 262K ctx, vision + tools
  // ministral-3b-latest  -> 262K ctx, vision + tools
  // Todos heredan defaults: ModelCaps=[cap_Image], Tool_Active=True

  // ------- Razonamiento: Magistral ------
  // Desde dic 2026 (GET /v1/models) magistral-medium-latest es alias de
  // mistral-medium-3.5 y magistral-small-latest de mistral-small-2603: ya
  // tienen vision y prompt_mode=reasoning da 400. El driver les manda
  // reasoning_effort como a su modelo (ver TAiMistralChat).
  // https://docs.mistral.ai/getting-started/models/reasoning
  Model := 'magistral-medium-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ThinkingLevel', 'tlMedium');

  TAiChatFactory.Instance.RegisterCustomModel('Mistral', 'aa_magistral-medium-high', 'magistral-medium-latest');
  Model := 'aa_magistral-medium-high';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ThinkingLevel', 'tlHigh');

  Model := 'magistral-small-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ThinkingLevel', 'tlMedium');

  // ------- Codigo: Devstral + Codestral ------
  // OJO dic 2026: devstral-latest y devstral-small-latest ya no figuran en la
  // lista y el API responde con mistral-medium-3-5 (verificado dic 12/2026).
  // devstral-latest -> Devstral 2 (v25.12), 256K ctx, agente de codigo, tools
  Model := 'devstral-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[]');

  // devstral-small-latest -> Devstral Small 2, 24B, 256K ctx
  Model := 'devstral-small-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[]');

  // codestral-latest -> 256K ctx, code completion, sin tools
  Model := 'codestral-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'Tool_Active', 'False');

  // ------- Vision dedicada: Pixtral ------
  // pixtral-12b-latest -> 128K ctx, vision + tools
  // Hereda defaults: ModelCaps=[cap_Image], Tool_Active=True

  // pixtral-12b-latest responde hoy con ministral-14b-latest (dic 12/2026).
  // pixtral-large-latest: RETIRADO ("Invalid model", dic 12/2026) -> alias de
  // mistral-large-latest.
  TAiChatFactory.Instance.RegisterCustomModel('Mistral', 'pixtral-large-latest', 'mistral-large-latest');

  // ------- Audio STT: Voxtral ------
  // cap_Audio: procesa audio nativo; usar con ChatMode=cmTranscription
  // https://docs.mistral.ai/capabilities/audio
  Model := 'voxtral-mini-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'Tool_Active', 'False');

  // voxtral-small-latest -> disponible jun 2026, mismas caps que voxtral-mini
  Model := 'voxtral-small-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'Tool_Active', 'False');

  // ------- Voxtral TTS (mar 23/2026) -- texto a voz con clonado zero-shot ------
  // Gap [cap_GenAudio] activa InternalRunNativeSpeechGeneration del driver
  // (POST /v1/audio/speech). Formatos: mp3/wav/pcm/flac/opus (TtsFormat)
  // voxtral-mini-tts-2603 (y voxtral-mini-latest / -realtime-2602) se
  // DEPRECAN el 28 feb 2027. Sucesor: familia Voxtral 3 (public preview oct
  // 20/2026): voxtral-mini-tts-3 probado en vivo dic 12/2026 con la misma voz
  // (en_paul_neutral). Transcripcion: voxtral-mini/small-transcribe-3.
  Model := 'voxtral-mini-tts-3';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'Tool_Active', 'False');

  Model := 'voxtral-mini-tts-2603';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'Tool_Active', 'False');

  // ------- OCR: mistral-ocr ------
  // OCR 4 (mistral-ocr-4-0) desde jun 23/2026: mistral-ocr-latest apunta a el.
  // Nuevo: OcrIncludeBlocks (bloques estructurales con bounding boxes) y el
  // parametro pages acepta rangos ("0-5", "0,2-4")
  // ModelCaps=[] intencionalmente: crea Gap=[cap_Pdf] para que RunNew active la Fase 1
  // (InternalRunPDFDescription → endpoint /v1/ocr). TAiMistralChat.InternalRunCompletions
  // detecta el modelo OCR-only y omite la Fase 3 (chat completions no soportado).
  // https://docs.mistral.ai/capabilities/document
  Model := 'mistral-ocr-latest';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'Tool_Active', 'False');

  TAiChatFactory.Instance.RegisterCustomModel('Mistral', 'aa_mistral-ocr-pdf', 'mistral-ocr-latest');
  Model := 'aa_mistral-ocr-pdf';
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'SessionCaps', '[cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('Mistral', Model, 'Tool_Active', 'False');

  // ------------------------- GROK ----------------------------------
  // https://docs.x.ai/developers/models
  // Ultima actualizacion: Ago 2026 (probado runtime)
  // Familia actual: grok-4.5 / grok-4.3 / grok-4.20 / grok-build + grok-imagine.
  // Los modelos de texto actuales RAZONAN SIEMPRE (reasoning_content en la
  // respuesta) y NO aceptan frequency/presence/stop ni reasoning_effort.
  // logprobs/top_logprobs NO soportados en grok-4.20 y posteriores.
  // RETIRADOS ago 2026: familia grok-3 completa, grok-4-0709, grok-4-fast-*,
  // grok-4-1*, grok-code-fast-1, grok-2-vision-1212, grok-2-image-1212.
  // ------------------------- GROK ----------------------------------

  // --- Valores globales por defecto para todos los modelos Grok ---
  TAiChatFactory.Instance.RegisterUserParam('Grok', 'Max_Tokens',  '16000');
  TAiChatFactory.Instance.RegisterUserParam('Grok', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Grok', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', 'SessionCaps', '[]');

  // ------- Grok 4.3 [default del driver] ------
  // 1M ctx, vision + reasoning siempre activo (probados). $1.25/M in, $2.50/M out (<200K)
  Model := 'grok-4.3';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Max_Tokens',  '32000');

  // ------- Grok 4.5 [premium, recomendado para codigo y chat] ------
  // 500K ctx, vision + reasoning siempre activo (probados). $2/M in, $6/M out (<200K)
  Model := 'grok-4.5';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Max_Tokens',  '32000');

  // ------- Grok 4.6 / 4.7 (ago y sep 2026) ------
  // 500K ctx, $2/M in, $0.50 cached, $6/M out (<200K; 2x por encima).
  // grok-4.7 es el que xAI recomienda para codigo y chat (dic 2026). Razonan
  // siempre; aceptan reasoning_effort (el driver lo manda a todo grok-4*) y
  // temperature. Probados en vivo dic 12/2026 (texto); vision segun la familia.
  for Model in TArray<string>.Create('grok-4.7', 'grok-4.6') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Max_Tokens',  '32000');
  end;

  // ------- Grok Build (coding, 256K ctx, reasoning siempre activo) ------
  // $1/M in, $2/M out (<200K). Sin vision confirmada.
  Model := 'grok-build-0.1';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Max_Tokens',  '32000');

  // Aliases de modelos retirados hacia equivalentes actuales
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'grok-3',           'grok-4.3');
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'grok-4',           'grok-4.3');
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'grok-4-0709',      'grok-4.3');
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'grok-code-fast-1', 'grok-build-0.1');

  // ------- Grok 4.20 (mar 2026, 1M ctx, vision + tools) ------
  Model := 'grok-4.20-0309-non-reasoning';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Max_Tokens',  '32000');

  Model := 'grok-4.20-0309-reasoning';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Max_Tokens',  '32000');

  Model := 'grok-4.20-multi-agent-0309';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Max_Tokens',  '32000');

  // ------- Generacion de imagenes ------
  // ModelCaps=[]: usa endpoint dedicado; Gap=[cap_GenImage] activa InternalRunImageGeneration
  // grok-imagine-image $0.02/img; grok-imagine-image-quality $0.05/img
  Model := 'grok-imagine-image';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Tool_Active', 'False');

  // grok-imagine-image-2.0 (ago 2026): $0.04/img
  Model := 'grok-imagine-image-2.0';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Tool_Active', 'False');

  Model := 'grok-imagine-image-quality';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Tool_Active', 'False');

  // Aliases de modelos de imagen retirados
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'grok-2-image-1212',      'grok-imagine-image');
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'grok-2-image',           'grok-imagine-image');
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'grok-imagine-image-pro', 'grok-imagine-image-quality');

  // ------- Generacion de video ------
  // Gap=[cap_GenVideo] activa InternalRunImageVideoGeneration
  // grok-imagine-video $0.05/seg; grok-imagine-video-1.5 $0.08/seg
  Model := 'grok-imagine-video';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Tool_Active', 'False');

  // grok-imagine-video-1.5-lite (sep 2026): $0.02/seg, el mas barato
  Model := 'grok-imagine-video-1.5-lite';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Tool_Active', 'False');

  Model := 'grok-imagine-video-1.5';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'Tool_Active', 'False');

  // ------- Perfiles personalizados (aa_*) ------
  // Grok con web search nativo (Agent Tools API - grok-4+)
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'aa_grok-3-search', 'grok-4.3');
  Model := 'aa_grok-3-search';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ModelCaps',   '[cap_WebSearch]');
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'SessionCaps', '[cap_WebSearch]');

  // Perfil rapido con reasoning (retarget: grok-4-fast-reasoning fue retirado)
  TAiChatFactory.Instance.RegisterCustomModel('Grok', 'aa_grok-4-fast-high', 'grok-4.20-0309-reasoning');
  Model := 'aa_grok-4-fast-high';
  TAiChatFactory.Instance.RegisterUserParam('Grok', Model, 'ThinkingLevel', 'tlHigh');

  // ------------------------- COHERE ----------------------------------
  // https://docs.cohere.com/docs/models
  // Ultima actualizacion: Ago 2026 (probado runtime)
  // ------------------------- COHERE ----------------------------------

  // --- Valores globales por defecto para todos los modelos Cohere ---
  TAiChatFactory.Instance.RegisterUserParam('Cohere', 'Max_Tokens',  '8000');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', 'Asynchronous', 'False');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', 'SessionCaps', '[]');

  // ------- Command A+ (may 2026) [FLAGSHIP] ------
  // command-a-plus-05-2026: MoE 218B (25B activos), Apache 2.0, 436K ctx.
  // Vision + reasoning SIEMPRE activo (content trae bloque 'thinking' antes del
  // 'text'; enviar thinking disabled falla con INVALID_TOOL_GENERATION).
  // $2.5/M input, $10/M output.
  Model := 'command-a-plus-05-2026';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'ModelCaps',   '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'SessionCaps', '[cap_Image, cap_Reasoning]');

  // ------- North Mini Code (436K ctx, coding + tools) ------
  // north-mini-code-1-0: razona por defecto; sin cap_Reasoning el driver envia
  // thinking disabled (modo rapido); agregar cap_Reasoning para razonar.
  // north-mini-code-1-0: hereda defaults globales

  // ------- Command A (288K ctx, texto + tools) ------
  // command-a-03-2025: hereda defaults globales (default del driver)

  // ------- Command A Reasoning (256K ctx, texto + tools + reasoning) ------
  Model := 'command-a-reasoning-08-2025';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'ThinkingLevel', 'tlMedium');

  // ------- Command A Vision (128K ctx, vision, sin tools) ------
  Model := 'command-a-vision-07-2025';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');

  // ------- Command A Translate (16K ctx, traduccion especializada, sin tools) ------
  Model := 'command-a-translate-08-2025';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');

  // ------- Command R7B (128K ctx, texto + tools, ligero) ------
  // command-r7b-12-2024: hereda defaults globales

  // ------- Aya Expanse (texto multilingual, sin tools) ------
  // Los 8b (aya-expanse-8b / aya-vision-8b) ya NO estan en /v1/models (ago 2026)
  Model := 'c4ai-aya-expanse-32b';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');

  // ------- Aya Vision (vision multilingual, sin tools, 16K ctx) ------
  Model := 'c4ai-aya-vision-32b';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');

  // ------- Tiny Aya (8K ctx, multilingual ligeros, sin tools) ------
  Model := 'tiny-aya-global';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Max_Tokens',  '4000');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');
  // tiny-aya-earth / tiny-aya-fire / tiny-aya-water: variantes regionales, misma config
  Model := 'tiny-aya-earth';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Max_Tokens',  '4000');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');
  Model := 'tiny-aya-fire';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Max_Tokens',  '4000');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');
  Model := 'tiny-aya-water';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Max_Tokens',  '4000');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');

  // ------- Rerank v4.0 (ago 2026) ------
  // rerank-v4.0-fast / rerank-v4.0-pro: 32K ctx (vs 4K de v3.x). Se usan via
  // TCohereChat.RerankModel + metodo Rerank(); rerank-english-v3.0 sigue activo.

  // ------- Audio STT: cohere-transcribe (Mar 2026) ------
  // cap_Audio: procesa audio nativo; usar con ChatMode=cmTranscription
  // https://docs.cohere.com/docs/cohere-transcribe
  Model := 'cohere-transcribe-03-2026';
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Cohere', Model, 'Tool_Active', 'False');

  // ------------------------- DEEPSEEK ----------------------------------
  // https://api-docs.deepseek.com/quick_start/pricing
  // ------------------------- DEEPSEEK ----------------------------------
  // https://api-docs.deepseek.com/ — actualizado sep 2026, probado runtime
  // V4 (abr 2026): unicos modelos en /v1/models. 1M ctx / 384K output ambos.
  // sep 2026: RENOMBRE. Los canonicos son 'deepseek-flash' y 'deepseek-v4-pro'.
  // 'deepseek-v4-flash' y 'deepseek-v4-flash-vision-exp' siguen aceptados como
  // alias, pero esos modelos fueron retirados (enrutan al nuevo flash).
  // v4-pro CONTINUA despues del 14 sep 2026 (aviso oficial), facturacion igual.
  // El API activa thinking por defecto (effort=high); el driver lo controla:
  // cap_Reasoning => thinking enabled + reasoning_effort (tlLow=low, tlMedium=high,
  // tlHigh=max); sin cap_Reasoning el driver envia thinking disabled (modo rapido).
  // OJO pricing: la tarifa pico/valle YA ESTA VIGENTE. Fuera de pico se paga la
  // mitad; horas pico 01:00-04:00 y 06:00-10:00 UTC de lunes a viernes.

  // --- Valores globales por defecto para todos los modelos DeepSeek ---
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', 'Max_Tokens',  '8192');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', 'SessionCaps', '[]');

  // ------- DeepSeek Flash [MODELO ACTUAL - default del driver] ------
  // Precio pico: $0.30/M in (miss) / $0.003/M (hit) / $1.20/M out.
  // Fuera de pico es la MITAD. Horas pico 01:00-04:00 y 06:00-10:00 UTC (L-V).
  // Sin cap_Reasoning por defecto = modo rapido; para razonar agregar
  // ModelCaps [cap_Reasoning] + ThinkingLevel
  Model := 'deepseek-flash';
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'Max_Tokens', '65536');

  // Alias legacy: el modelo original fue retirado, el nombre sigue enrutando
  // al nuevo deepseek-flash. Se mantiene registrado para configuraciones viejas.
  Model := 'deepseek-v4-flash';
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'Max_Tokens', '65536');

  // ------- DeepSeek V4 Pro (razonamiento por defecto) ------
  // 1.6T params (49B activos). Precio pico: $1.32/M in (miss) / $0.022/M (hit)
  // / $3.96/M out; fuera de pico la mitad ($1.98/M out)
  // Nota: en v4-pro el API mapea effort low->high (min soportado, ago 2026)
  Model := 'deepseek-v4-pro';
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'Max_Tokens', '65536');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'ThinkingLevel', 'tlMedium');

  // ------- Aliases RETIRADOS oficialmente el 24 jul 2026 ------
  // deepseek-chat y deepseek-reasoner aun enrutan a v4-flash (no-thinking/thinking)
  // en periodo de gracia, pero NO depender de ellos. deepseek-reasoner conserva
  // su entrada para que configuraciones existentes mantengan el reasoning.
  Model := 'deepseek-reasoner';
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('DeepSeek', Model, 'ThinkingLevel', 'tlMedium');

  // ------------------------- GLM (Zhipu AI / Z.ai) -----------------
  // https://docs.z.ai/api-reference/llm/chat-completion
  // Ultima actualizacion: Oct 27 2026 (probado runtime contra api.z.ai con
  // ZAI_API_KEY: glm-5.3-flash/flashx, glm-4.7 y vision)
  // ------------------------- GLM (Zhipu AI / Z.ai) -----------------
  // El API trae thinking ACTIVADO por defecto en glm-4.7/5.x; el driver lo
  // controla explicitamente segun cap_Reasoning (patron DeepSeek V4).
  // glm-5.3 usa FORCED thinking (no acepta disabled - el driver lo maneja).
  // reasoning_effort (low/high/max, default max) solo glm-5.2/5.3.
  // tool_choice: el API solo soporta 'auto'. Salida maxima 128K (16K en 4.5v).
  // Endpoint internacional api.z.ai; para China continental cambiar URL a
  // https://open.bigmodel.cn/api/paas/v4/. Sampling acotado: temperature [0,1],
  // top_p [0.01,1], max_tokens hasta 131072 (clamp en el driver).

  // --- Valores globales por defecto para todos los modelos GLM ---
  TAiChatFactory.Instance.RegisterUserParam('GLM', 'Max_Tokens',  '8192');
  TAiChatFactory.Instance.RegisterUserParam('GLM', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('GLM', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', 'SessionCaps', '[]');

  // ------- GLM-4.7 [default del driver] ------
  // 200K ctx / 128K out. Balance costo/capacidad: $0.60/M in / $2.20/M out.
  // Sin cap_Reasoning por defecto = modo rapido (el driver manda disabled);
  // para razonar agregar ModelCaps [cap_Reasoning]
  Model := 'glm-4.7';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens', '16384');

  // ------- GLM-4.7-Flash (GRATIS) ------
  // Sin costo para cuentas registradas (incluye cache de input); prototipos
  Model := 'glm-4.7-flash';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens', '16384');

  // ------- GLM-4.7-FlashX (ligero rapido, $0.07/M in / $0.40/M out) ------
  Model := 'glm-4.7-flashx';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens', '16384');

  // ------- GLM-5.3 (ago 14/2026) -- flagship coding open-weights ------
  // 1M ctx / 128K out. MoE ~744B (40B activos). $1.40/M in / $4.40/M out.
  // FORCED thinking: no se puede desactivar (el driver siempre manda enabled);
  // reasoning_effort low/high/max (default max) via ThinkingLevel
  Model := 'glm-5.3';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ThinkingLevel', 'tlMedium');

  // ------- GLM-5.4 (nov 23/2026) -- flagship, primer Loop Transformer ------
  // 1M ctx / 128K out. Thinking FORZADO (disabled = error 1210, verificado
  // dic 12/2026; el driver lo cubre igual que glm-5.3) y reasoning_effort
  // low/high/max. Precio no publicado en la doc.
  // VISION: la doc dice que acepta imagenes (image_url con URL o data URI),
  // pero en la prueba de dic 12/2026 una imagen roja en base64 salio "Negro"
  // / "Blanco" (glm-5.3-flash, con el mismo request, dice "Rojo"). Se registra
  // sin cap_Image hasta que funcione: con SessionCaps [cap_Image] el puente de
  // vision describe la imagen con otro modelo.
  Model := 'glm-5.4';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ThinkingLevel', 'tlMedium');

  // ------- GLM-5.3-Flash / FlashX (ago 26/2026) -- 1M ctx, multimodal ------
  // MoE 320B (18B activos), pesos MIT. Flash ~$0.15/M in / $0.50/M out.
  // Igual que glm-5.3: thinking FORZADO (disabled = error 1210; el gate
  // StartsText('glm-5.3') del driver lo cubre) y reasoning_effort
  // low/high/max. Vision nativa. Verificado contra el API oct 27/2026.
  for Model in TArray<string>.Create('glm-5.3-flash', 'glm-5.3-flashx') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens',    '32768');
    TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ThinkingLevel', 'tlLow');
  end;

  // ------- GLM-5.2 (jun 2026) -- 1M ctx / 128K out, reasoning_effort ------
  // $1.40/M in / $4.40/M out
  Model := 'glm-5.2';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ThinkingLevel', 'tlMedium');

  // ------- GLM-5.1 (agentes de larga duracion) ------
  // $1.40/M in / $4.40/M out; sesiones autonomas hasta 8h
  Model := 'glm-5.1';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ThinkingLevel', 'tlMedium');

  // ------- GLM-5 (200K ctx / 128K out, deep reasoning) ------
  // $1.00/M in / $3.20/M out
  Model := 'glm-5';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens',    '32768');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ThinkingLevel', 'tlMedium');

  // ------- GLM-5-Turbo (agentes de alto throughput) ------
  // 200K ctx / 128K out. $1.20/M in / $4.00/M out. Sin cap_Reasoning por
  // defecto = el driver manda thinking disabled (respuesta rapida)
  Model := 'glm-5-turbo';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens', '16384');

  // ------- GLM-5V-Turbo (vision + tools + agentes) ------
  // 200K ctx / 128K out. $1.20/M in / $4.00/M out. Image/video/file input
  Model := 'glm-5v-turbo';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps', '[cap_Image]');

  // ------- GLM-4.6V (vision, 128K ctx) ------
  // $0.30/M in / $0.90/M out. Primera familia V con function calling NATIVO
  // (imagenes como parametros de tools)
  Model := 'glm-4.6v';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps', '[cap_Image]');

  // ------- GLM-4.6V-Flash (vision GRATIS, 128K ctx) ------
  Model := 'glm-4.6v-flash';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps', '[cap_Image]');

  // ------- GLM-4.6V-FlashX (vision ligera, $0.04/M in / $0.40/M out) ------
  Model := 'glm-4.6v-flashx';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps', '[cap_Image]');

  // ------- GLM-4.5V (vision open-source ~100B) ------
  // $0.60/M in / $1.80/M out. Salida maxima 16K. SIN function calling
  // (el FC nativo en vision llego con 4.6V)
  Model := 'glm-4.5v';
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Tool_Active', 'False');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'Max_Tokens',  '8192');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('GLM', Model, 'SessionCaps', '[cap_Image]');

  // ------------------------- MINIMAX ----------------------------------
  // https://platform.minimax.io/docs/api-reference/text-openai-api
  // Registrado oct 27/2026 contra la doc oficial, SIN prueba runtime (no hay
  // MINIMAX_API_KEY). API OpenAI-compatible, endpoint internacional
  // api.minimax.io/v1. Thinking activo por defecto; el razonamiento llega en
  // reasoning_content (el driver manda reasoning_split=true) y se reenvia en
  // el historial. temperature/top_p se ignoran y el driver no los manda.

  // --- Valores globales por defecto para todos los modelos MiniMax ---
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', 'Max_Tokens',  '16000');
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', 'ModelCaps',   '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', 'SessionCaps', '[cap_Reasoning]');

  // ------- MiniMax-M3 [default del driver] -- 1M ctx, multimodal ------
  // Imagen (image_url) y video (video_url) de entrada. Sin cap_Reasoning el
  // driver manda thinking disabled y M3 responde sin razonar.
  Model := 'MiniMax-M3';
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', Model, 'ModelCaps',   '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', Model, 'SessionCaps', '[cap_Image, cap_Reasoning]');

  // ------- MiniMax-M3.1-Flash -- 1M ctx, multimodal, thinking ajustable ------
  // Thinking SIEMPRE activo (disabled = 400) y unico con reasoning_effort
  // (low..max, default max = el mas caro): el registro fija tlMedium.
  Model := 'MiniMax-M3.1-Flash';
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', Model, 'ModelCaps',     '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', Model, 'SessionCaps',   '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('MiniMax', Model, 'ThinkingLevel', 'tlMedium');

  // ------- Familia M2.x (texto) -- generacion anterior ------
  // Siempre razonan: 'disabled' se acepta pero se ignora. Heredan los globales.
  for Model in TArray<string>.Create('MiniMax-M2.7', 'MiniMax-M2.7-highspeed', 'MiniMax-M2.5',
                'MiniMax-M2.5-highspeed', 'MiniMax-M2.1', 'MiniMax-M2.1-highspeed',
                'MiniMax-M2') do
    TAiChatFactory.Instance.RegisterUserParam('MiniMax', Model, 'Max_Tokens', '16000');

  // ------------------------- QWEN (Alibaba Model Studio) ----------
  // https://www.alibabacloud.com/help/en/model-studio/models
  // Registrado sep 28 2026. Todo lo marcado 'probado' se verifico runtime contra
  // dashscope-intl (Singapur). Key: @DASHSCOPE_API_KEY (atada a su region).
  // La cuenta expone ~170 modelos (tambien DeepSeek, GLM y Kimi servidos por
  // Alibaba); aqui se registran los probados. Cualquier otro id funciona con los
  // params globales asignandolo en Model.
  // Razonamiento: el driver manda enable_thinking=true solo con cap_Reasoning en
  // ModelCaps; los hibridos se registran SIN el cap (rapidos) y se activa
  // agregandolo. ThinkingLevel -> thinking_budget (tlLow 1024, tlMedium 4096,
  // tlHigh 16384, tlDefault sin limite).
  // ------------------------- QWEN (Alibaba Model Studio) ----------

  // --- Valores globales por defecto para todos los modelos Qwen ---
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'Max_Tokens',  '8192');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'SessionCaps', '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'ThinkingLevel', 'tlDefault');

  // ------- Insignia multimodales (texto + imagen) -- probados ------
  // qwen3.8-flash: default del driver; rapido, vision, razonamiento hibrido, tools+stream
  Model := 'qwen3.8-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_Image]');

  // qwen3.8-max: el mas capaz; vision, razonamiento hibrido
  Model := 'qwen3.8-max';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_Image]');

  // qwen3.7-plus: vision, razonamiento hibrido
  Model := 'qwen3.7-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_Image]');

  // qwen3-vl-flash: vision dedicado
  Model := 'qwen3-vl-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_Image]');

  // qwen3.8-omni-flash: omnimodal; probado con imagen y con audio de entrada
  // (sync y stream; el driver convierte el audio a data URI). Video sin probar
  Model := 'qwen3.8-omni-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[cap_Image, cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_Image, cap_Audio]');

  // ------- Texto -- probados (razonamiento hibrido, SIN vision) ------
  // qwen3-max, qwen-plus, qwen-flash, qwen-turbo: usan los globales ([] = rapido)
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'qwen3-max',  'Max_Tokens', '8192');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'qwen-plus',  'Max_Tokens', '8192');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'qwen-flash', 'Max_Tokens', '8192');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'qwen-turbo', 'Max_Tokens', '8192');

  // ------- Codigo -- probados (no razonan: enable_thinking se ignora) ------
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'qwen3-coder-plus',  'Max_Tokens', '8192');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', 'qwen3-coder-flash', 'Max_Tokens', '8192');

  // ------- Solo razonamiento -- probados ------
  // qwq-plus: SOLO responde en streaming (sin stream devuelve vacio y sin error)
  Model := 'qwq-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Asynchronous', 'True');

  // qwen3-235b-a22b-thinking-2507: pesos abiertos, razona con y sin stream
  Model := 'qwen3-235b-a22b-thinking-2507';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_Reasoning]');

  // ------- Fase 2: generacion de imagen [cap_GenImage] -- probados ------
  // Gap [cap_GenImage] -> InternalRunNativeImageGeneration (API nativa, sincrona).
  // Tamano: ImageParams.Params.Values['size'] (default 1024*1024; qwen-image-plus
  // solo admite 1328*1328, 1664*928, 928*1664, 1472*1104, 1104*1472)
  Model := 'qwen-image-3.0';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-image-3.0-pro';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-image-2.0';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-image-2.0-pro';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-image-max';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'z-image-turbo';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.7-image';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.7-image-pro';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');

  // ------- Edicion de imagen [cap_GenImage] -- probados ------
  // Las imagenes adjuntas al prompt (1 a 3) son la entrada. Sin 'size' se
  // conserva la proporcion del original. qwen-image-2.0/3.0 y wan2.7-image
  // tambien editan; z-image-turbo no. Tiempos: plus ~9 s, edit ~17 s, max ~40 s
  Model := 'qwen-image-edit-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-image-edit';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-image-edit-max';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenImage]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');

  // ------- Video (wan) [cap_GenVideo] ------
  // Tarea asincrona (5 s de video: wan2.6 ~45 s, wan2.7 ~95 s). Imagenes adjuntas:
  // 0 = texto a video, 1 = imagen a video (un -t2v pasa a su -i2v), 2 = primer y
  // ultimo cuadro (kf2v). Por defecto 720P; VideoParams.Params pasa al API
  // (duration 2-15 en wan2.6/2.7; wan2.1/2.2 no admiten duration). wan2.5+ trae audio.
  Model := 'wan2.6-t2v';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.7-t2v';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.5-t2v-preview';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.2-t2v-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.1-t2v-turbo';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.1-t2v-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.6-i2v-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.6-i2v';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.7-i2v';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.5-i2v-preview';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.2-i2v-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.2-i2v-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.1-i2v-turbo';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.2-kf2v-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'wan2.1-kf2v-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenVideo]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');

  // ------- Traduccion de texto (qwen-mt) -- probados ------
  // El driver manda solo el ultimo mensaje user + translation_options (el API
  // rechaza system, historial y tools). Idiomas en TranslateTo / TranslateFrom
  // (Params), glosario en TranslateTerms, dominio en TranslateDomain.
  // qwen-mt-plus traduce mejor terminos de dominio ("caja menor" -> petty cash);
  // flash/turbo/lite los aciertan con TranslateTerms o TranslateDomain
  Model := 'qwen-mt-plus';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-mt-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-mt-turbo';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen-mt-lite';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');

  // ------- Fase 2: voz (TTS) [cap_GenAudio] -- probados ------
  // Voz en TtsParams.Voice (default Cherry; tambien Ethan...), idioma en
  // TtsParams.Language ('es' o 'Spanish'; vacio = Auto). Devuelve un WAV.
  Model := 'qwen3-tts-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen3-tts-instruct-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');

  // ------- Voces propias (TAiQwenVoices) -- probados ------
  // Una voz clonada (qwen-tts-vc-*) o diseñada (qwen-tts-vd-*) solo funciona con
  // su modelo; el driver lo elige por el prefijo de TtsParams.Voice
  Model := 'qwen3-tts-vc-2026-01-22';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');
  Model := 'qwen3-tts-vd-2026-01-26';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_GenAudio]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');

  // ------- Fase 2: transcripcion (ASR) -- probado ------
  // Usar con ChatMode = cmTranscription: el Prompt viaja como contexto del
  // reconocedor (nombres propios). Un modelo de texto con SessionCaps [cap_Audio]
  // tambien transcribe con este modelo antes de responder (puente de Fase 1).
  Model := 'qwen3-asr-flash';
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'ModelCaps',   '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'SessionCaps', '[cap_Audio]');
  TAiChatFactory.Instance.RegisterUserParam('Qwen', Model, 'Tool_Active', 'False');

  // ------------------------- KIMI ----------------------------------
  // https://platform.moonshot.ai/docs/api/chat
  // Ultima actualizacion: May 2026
  // ------------------------- KIMI ----------------------------------

  // --- Valores globales por defecto para todos los modelos Kimi ---
  TAiChatFactory.Instance.RegisterUserParam('Kimi', 'Max_Tokens',  '16000');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', 'Tool_Active', 'True');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', 'Temperature', '1');
  // top_p ELIMINADO de los defaults: la familia nueva (k3/k2.6/k2.7) devuelve
  // 400 si se envia top_p (solo acepta temperature) — verificado runtime ago 2026
  TAiChatFactory.Instance.RegisterUserParam('Kimi', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', 'SessionCaps', '[]');

  // ------- Kimi K3 (jul 16/2026) -- flagship, 1M ctx  [MODELO ACTUAL] ------
  // Sucesor de la familia K2 (~2.8T MoE). Precio plano en todo el contexto:
  // $3/M input (cache-miss), $0.30/M cache-hit, $15/M output.
  Model := 'kimi-k3';
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'Max_Tokens',   '16000');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');

  // ------- Kimi K2.7 Code (jul 2026) -- coding multimodal ------
  Model := 'kimi-k2.7-code';
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'ModelCaps',    '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'SessionCaps',  '[cap_Image]');

  Model := 'kimi-k2.7-code-highspeed';
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'ModelCaps',    '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'SessionCaps',  '[cap_Image]');

  // ------- Kimi K2.6 (256K ctx, vision + texto + tools) ------
  Model := 'kimi-k2.6';
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'ModelCaps',    '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'SessionCaps',  '[cap_Image]');

  // ------- Kimi K3.1 Pro (oct 23-24/2026) -- 1M ctx  [MAS RECIENTE] ------
  // $2/M input, $0.20/M cache-hit, $10/M output (un tercio menos que K3).
  // highspeed: misma calidad, mas rapido, $4/$20. Vision + reasoning (el
  // thinking se puede apagar). Como toda la familia kimi-k, solo acepta
  // temperature=1 y top_p=0.95: el driver no los envia. Verificado contra el
  // API oct 27/2026.
  for Model in TArray<string>.Create('kimi-k3.1-pro', 'kimi-k3.1-pro-highspeed') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'Max_Tokens',   '16000');
    TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  end;

  // ------- RETIRADOS del API (verificado oct 27/2026: "Not found the model") ------
  // kimi-k2.5, kimi-latest y la familia moonshot-v1-* (texto y vision). Quedan
  // como alias para no romper configuraciones guardadas: kimi-latest apunta al
  // mas reciente (kimi-k3.1-pro) y el resto a kimi-k3, que tiene vision.
  // kimi-k2 y kimi-k2-thinking (retirados jul 2026) no se registran.
  TAiChatFactory.Instance.RegisterCustomModel('Kimi', 'kimi-latest', 'kimi-k3.1-pro');
  Model := 'kimi-latest';
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'Max_Tokens',   '16000');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');

  for Model in TArray<string>.Create('kimi-k2.5', 'moonshot-v1-8k', 'moonshot-v1-32k', 'moonshot-v1-128k',
                'moonshot-v1-8k-vision-preview', 'moonshot-v1-32k-vision-preview',
                'moonshot-v1-128k-vision-preview') do
  begin
    TAiChatFactory.Instance.RegisterCustomModel('Kimi', Model, 'kimi-k3');
    TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'Max_Tokens',   '16000');
    TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'ModelCaps',    '[cap_Image, cap_Reasoning]');
    TAiChatFactory.Instance.RegisterUserParam('Kimi', Model, 'SessionCaps',  '[cap_Image, cap_Reasoning]');
  end;

  // ------------------------- LMSTUDIO ----------------------------------
  // https://lmstudio.ai
  // Ultima actualizacion: May 2026
  // Inferencia local OpenAI-compatible (http://127.0.0.1:1234/v1/)
  // ------------------------- LMSTUDIO ----------------------------------

  // --- Valores globales (conservadores: texto, sin tools) ---
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', 'Max_Tokens',  '4096');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', 'Tool_Active', 'False');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', 'SessionCaps', '[]');

  // ------- Llama 3.3 70B (texto + tools) ------
  Model := 'llama-3.3-70b-instruct';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active', 'True');

  // ------- Qwen 2.5 7B (texto + tools) ------
  Model := 'qwen2.5-7b-instruct';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active', 'True');

  // ------- DeepSeek R1 7B (reasoning) ------
  Model := 'deepseek-r1-7b';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ThinkingLevel', 'tlMedium');

  // ------- Llama 3.2 11B Vision (vision) ------
  Model := 'llama-3.2-11b-vision-instruct';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps', '[cap_Image]');

  // ------- Mistral 7B (texto + tools) ------
  Model := 'mistral-7b-instruct-v0.3';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active', 'True');

  // ------- Gemma 3 (vision + tools, tamanios: 4b/12b/27b) ------
  // En LM Studio el ID es el nombre del modelo o alias configurado en la app
  Model := 'gemma-3-4b-it';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active', 'True');

  Model := 'gemma-3-12b-it';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active', 'True');

  Model := 'gemma-3-27b-it';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active', 'True');

  // ------- Gemma 4 (vision + audio + reasoning + tools) ------
  // En LM Studio el ID es el nombre/alias configurado en la app
  Model := 'gemma-4-4b-it';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',    '[cap_Image, cap_Audio, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps',  '[cap_Image, cap_Audio, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active',  'True');

  Model := 'gemma-4-12b-it';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',    '[cap_Image, cap_Audio, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps',  '[cap_Image, cap_Audio, cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active',  'True');

  // ------- Qwen3 (reasoning + tools) ------
  Model := 'qwen3-8b';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active',  'True');

  Model := 'qwen3-14b';
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ModelCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'SessionCaps',  '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('LMStudio', Model, 'Tool_Active',  'True');

  // ------------------------- GENERICLLM ----------------------------------
  // Driver para cualquier API compatible con OpenAI
  // Ultima actualizacion: May 2026
  // Configurar: DriverName='GenericLLM', URL='http://host/v1/', Model='model-name'
  // ------------------------- GENERICLLM ----------------------------------

  // --- Valores globales conservadores (el usuario configura todo manualmente) ---
  TAiChatFactory.Instance.RegisterUserParam('GenericLLM', 'Max_Tokens',  '4096');
  TAiChatFactory.Instance.RegisterUserParam('GenericLLM', 'Tool_Active', 'False');
  TAiChatFactory.Instance.RegisterUserParam('GenericLLM', 'ModelCaps',   '[]');
  TAiChatFactory.Instance.RegisterUserParam('GenericLLM', 'SessionCaps', '[]');

  // ------------------------- MAKERAI -------------------------------------
  // Driver para MakerAI API (https://api.cimamaker.com/v1/).
  // Fase 1: compatible con OpenAI Chat Completions API.
  // Fase 2: endpoints propios via overrides de InternalRunCompletions/ParseChat.
  // API Key: variable de entorno MAKERAI_API_KEY
  // Ultima actualizacion: May 2026
  // ------------------------- MAKERAI -------------------------------------

  // --- Valores globales por defecto ---
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', 'Max_Tokens',   '16000');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', 'Temperature',  '1');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', 'Tool_Active',  'True');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', 'Asynchronous', 'True');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', 'ModelCaps',    '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', 'SessionCaps',  '[cap_Image]');

  // --- Modelos de Chat ---
  // mk-pro: modelo avanzado (OpenAI-backed), vision + web_search + code_execution + file_reader
  Model := 'mk-pro';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[cap_Image, cap_Pdf, cap_WebSearch, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[cap_Image, cap_Pdf, cap_WebSearch, cap_CodeInterpreter]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'True');

  // mk-claude-sonnet: Claude Sonnet vía MKAI — visión + todos los mk_tools Claude
  // (web_search, code_execution, computer_use, text_editor, bash, memory, file_reader)
  Model := 'mk-claude-sonnet';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',
    '[cap_Image, cap_Pdf, cap_WebSearch, cap_CodeInterpreter, cap_ComputerUse, cap_TextEditor, cap_Shell, cap_Memory]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps',
    '[cap_Image, cap_Pdf, cap_WebSearch, cap_CodeInterpreter, cap_ComputerUse, cap_TextEditor, cap_Shell, cap_Memory]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'True');

  // mk-gpt-oss-20b: modelo principal de chat, reasoning + vision + file_reader
  Model := 'mk-gpt-oss-20b';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',    '[cap_Reasoning, cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps',  '[cap_Reasoning, cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active',  'True');

  // mk-think: reasoning especializado + vision (confirmado May 2026)
  Model := 'mk-think';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',    '[cap_Reasoning, cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps',  '[cap_Reasoning, cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ThinkingLevel', 'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active',  'True');

  // mk-basic-8b: modelo ligero, sin visión, sin tools, con file_reader
  Model := 'mk-basic-8b';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'False');

  // mk-scout: routing multi-provider server-side (Llama-4-scout vía Groq / Gemini / Mistral fallback).
  // Las rutas 1 y 2 tienen visión; todas tienen file_reader.
  Model := 'mk-scout';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[cap_Image, cap_Pdf]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'True');

  // mk-local-fast, mk-local-coder: modelos locales sin vision (Mistral-small-latest)
  for Model in TArray<string>.Create('mk-local-fast', 'mk-local-coder') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'True');
  end;

  Model := 'mk-local-smart';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[cap_Image]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'True');

  // mk-nanobanana family
  for Model in TArray<string>.Create('mk-nanobanana', 'mk-nanobanana-2', 'mk-nanobanana-pro') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[cap_Image]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[cap_Image]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'False');
  end;

  // --- DeepSeek via broker (solo texto) ---
  // Estas entradas faltaban: sin ellas los modelos heredaban el default global
  // ModelCaps=[cap_Image] y declaraban una vision que DeepSeek no tiene en su
  // API publica. 'mk-deepseek-flash' sigue el renombre de sep 2026;
  // 'mk-deepseek-v4-flash' es el nombre que el broker usaba en produccion y se
  // mantiene como alias. Sin cap_Reasoning = modo rapido, igual que en el
  // driver DeepSeek directo.
  for Model in TArray<string>.Create('mk-deepseek-flash', 'mk-deepseek-v4-flash') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'True');
  end;

  // mk-deepseek-v4-pro: razonamiento por defecto (patron del driver directo)
  Model := 'mk-deepseek-v4-pro';
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',      '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps',    '[cap_Reasoning]');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ThinkingLevel',  'tlMedium');
  TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active',    'True');

  // --- Generacion de imagenes ---
  // La familia 2.5 (flare/sunburst, sep 2026) acepta quality xhigh/max y fondo
  // transparente con alpha real; el broker traduce el nombre mk- al de OpenAi.
  for Model in TArray<string>.Create('mk-gpt-image-1', 'mk-gpt-image-1.5', 'mk-gpt-image-1-mini', 'mk-gpt-image-2',
                'mk-gpt-image-2.5-flare', 'mk-gpt-image-2.5-sunburst') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[cap_GenImage]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'False');
  end;

  // --- STT (Transcripcion) ---
  for Model in TArray<string>.Create('mk-whisper-large', 'mk-whisper-medium', 'mk-whisper-turbo') do
  begin
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'ModelCaps',   '[cap_Audio]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'SessionCaps', '[cap_Audio]');
    TAiChatFactory.Instance.RegisterUserParam('MakerAi', Model, 'Tool_Active', 'False');
  end;

End;

Procedure InitEmbeddingModels;
Begin
  // OpenAI - modelos adicionales con dimensiones espec?ficas
  TAiEmbeddingFactory.Instance.RegisterUserParam('OpenAi', 'text-embedding-3-large', 'Dimensions', '3072');
  TAiEmbeddingFactory.Instance.RegisterUserParam('OpenAi', 'text-embedding-ada-002', 'Dimensions', '1536');

  // Ollama - modelos comunes de embeddings
  TAiEmbeddingFactory.Instance.RegisterUserParam('Ollama', 'nomic-embed-text', 'Dimensions', '768');
  TAiEmbeddingFactory.Instance.RegisterUserParam('Ollama', 'mxbai-embed-large', 'Dimensions', '1024');

  // Gemini - text-embedding-004 deprecado (shutdown Jan 2026); usar text-embedding-005
  TAiEmbeddingFactory.Instance.RegisterUserParam('Gemini', 'text-embedding-004', 'Dimensions', '768');
  TAiEmbeddingFactory.Instance.RegisterUserParam('Gemini', 'text-embedding-005', 'Dimensions', '768');
  // gemini-embedding-2 (GA abr 22/2026): multimodal (texto + imagen via File
  // Search); 3072 dims por defecto (MRL permite truncar). SIN prueba runtime
  TAiEmbeddingFactory.Instance.RegisterUserParam('Gemini', 'gemini-embedding-2', 'Dimensions', '3072');

  // Cohere - modelos de embeddings
  TAiEmbeddingFactory.Instance.RegisterUserParam('Cohere', 'embed-multilingual-v3.0', 'Dimensions', '1024');
  TAiEmbeddingFactory.Instance.RegisterUserParam('Cohere', 'embed-v4.0',              'Dimensions', '1536');
End;

Initialization

InitChatModels;
InitEmbeddingModels;

end.
