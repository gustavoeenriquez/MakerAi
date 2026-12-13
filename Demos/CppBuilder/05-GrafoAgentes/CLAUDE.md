# CLAUDE.md

Demo C++ 05: el `098-AgentGraphLadera` de Delphi en C++Builder. Un pedido recorre un grafo de agentes armado con la API fluida.

## Qué muestra

- Nodos con `AddNode(nombre, metodo)`: los `OnExecute` son `__closure` (`__fastcall` de `TPedido`; `Output` llega como `String&`). La API fluida se encadena con `->`.
- Fanout `Recibir` → `Inventario`/`Cotizar`/`Envio`, join `SetJoinMode(L"Consolidar", TJoinMode::jmAll)`, `AddExpressionEdge` (`faltantes > 0`) + `AddFallbackEdge`, `AddConditionalEdge` con un `TDictionary__2<String, String>` (rutas `local`/`nacional` por `next_route`), y `Redactor` con `jmAny`.
- `TLLMNode` creado con el grafo como dueño (`new TLLMNode(Grafo.get())`), con `DriverName`/`ApiKey`/`SystemPrompt`. Sin la clave del proveedor, o con `--sin-llm`, redacta el código.
- `Run(texto, _di_TAiBlackboardSeed())` deja el blackboard limpio en cada pedido, y `Esperar` llama a `CheckSynchronize` mientras `Busy`.

Lo que NO trae del Delphi: `--otel`.

## Uso

```bash
GrafoAgentes.exe                  # Redactor con OpenAI (OPENAI_API_KEY)
GrafoAgentes.exe --driver Claude
GrafoAgentes.exe --sin-llm
```

## Probado (dic 13 2026)

- Win64x con `--driver Claude`: Pitalito por mensajero (123.000 COP), Bogotá por transportadora (117.000 COP), Medellín en espera por el Sierra Nevada agotado. Las ramas corren en paralelo (el orden de las líneas cambia).
- Win32 y Win64 con `--sin-llm`: los mismos tres caminos.
