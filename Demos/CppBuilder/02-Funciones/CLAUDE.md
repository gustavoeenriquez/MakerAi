# CLAUDE.md

Demo C++ 02: la consola `FuncionesLadera` del capítulo 11 del libro (`Demos/Libro/cap11-herramientas`) en C++Builder. El modelo llama dos funciones escritas en C++.

## Qué muestra

- `TAiFunctions` armado en código: `consultar_inventario(cafe)` y `calcular_total(cafe, bolsas, ciudad)`, con sus parámetros (`TToolsParamType::ptString`/`ptInteger`, `Required`).
- `OnAction` es un `__closure`: métodos `__fastcall` de `TTienda`. Los argumentos llegan parseados en `ToolCall->Params->Values[...]`, el JSON crudo en `ToolCall->Arguments`, y el resultado va en `ToolCall->Response`.
- A: sin herramientas (`Tool_Active = false`); B: con `AiFunctions` y `Tool_Active = true`. Al final, el historial con los turnos de herramienta.

## Uso

```bash
Funciones.exe                    # OpenAI (OPENAI_API_KEY)
Funciones.exe --driver Claude [--model X]
```

## Probado (dic 13 2026)

Con `--driver Claude` (`claude-haiku-5-5`) en Win32, Win64 y Win64x: Sierra Nevada agotado (0 bolsas) y 2 Huila Reserva a Pitalito = 81.000 COP, 2 llamadas a herramientas. En la parte A, Haiku a veces escribe en el texto unas "llamadas" en XML inventadas (el prompt menciona herramientas que no tiene): es el efecto que la parte A quiere mostrar. Claude guarda los resultados de herramienta como mensajes `user`.
