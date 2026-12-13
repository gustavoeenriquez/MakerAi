# CLAUDE.md

Demo C++ 09: el `104-GuardrailsLadera` de Delphi en C++Builder. Guardrails sobre las herramientas de Lucía y evals de sus respuestas.

## Qué muestra

- `TAiGuardrails` en `TAiFunctions->Guardrails`: `BlockedTools` (`anular_*`) y `OnCheckToolCall` (descuento máximo 15 %, leído del JSON crudo con `GetValue(nombre)` + `dynamic_cast`, porque `GetValue<T>` no existe en C++).
- `TAiEvalRunner` con la API fluida (`AddCase(...)->Input(...)->ExpectJudge(...)`) y un `TAiOpenChat` juez (`gpt-6-luna`).
- `Run` recibe un `reference to function` de Delphi: en C++, `TObjetivoLucia : TCppInterfacedObject<TAiEvalTargetFunc>` con `Invoke`.
- Código de salida 0 solo si pasan todos los evals.

## Uso

```bash
Guardrails.exe [--solo-evals] [--detalle]
```

## Probado (dic 13 2026)

Win64x, Win64 y Win32 con OpenAI: 2 llamadas bloqueadas (30 % y anular), evals 4/4. Una corrida en Win64 dio 3/4 (`no.inventa`, decisión del juez) y las dos siguientes 4/4: es variación del modelo, justo lo que los evals detectan.
