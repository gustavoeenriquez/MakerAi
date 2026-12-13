# CLAUDE.md

Demo C++ 03: la consola `ConocimientoLadera` del capítulo 13 del libro (`Demos/Libro/cap13-conocimiento`) en C++Builder. RAG con el manual de la tienda.

## Qué muestra

- A: `TAiOpenAiEmbeddings::CreateEmbedding` y `TAiEmbeddingsCore::CosineSimilarity` de la pregunta contra cada sección. El pasaje del foro (con una inyección de prompt) queda más cerca que el manual.
- B: `TAiRAGVector(NULL, true)` en memoria con metadatos (`TAiEmbeddingMetaData::Properties["seccion"/"fuente"]`), `SaveToFile` (`manual.mkVRag` junto al `.exe`), `Search`, y VQL con `WHERE fuente = 'manual'`.
  - Con `TYPESAFE_API_KEY`: `RerankWith` + `TAiJevRAGReranker` (la inyección sale con -1 y se descarta).
  - Sin esa clave: el contexto son los pasajes con `fuente = manual` y score >= 0,5 (en Delphi el reranker es obligatorio).
- C: Lucía (OpenAI) sin contexto y con el contexto recuperado.
- `manual\` es una copia de la del capítulo 13; `BuscarCarpeta` la encuentra subiendo desde el `.exe`.

## Uso

```bash
Conocimiento.exe      # OPENAI_API_KEY; TYPESAFE_API_KEY opcional
```

## Probado (dic 13 2026)

Win32, Win64 y Win64x: 7 pasajes, `text-embedding-3-small` (1536 dimensiones), foro 0,721 y Envíos 0,695; sin contexto Lucía no sabe y con contexto responde 9.000 COP y 2 días hábiles. Con Jev (Win64x): Envíos 0,99 y el foro -1 (1 inyección, 4 llamadas, US$ 0,00007).
