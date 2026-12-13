# CLAUDE.md

Demo C++ 08: el `103-AprobacionLadera` de Delphi en C++Builder. Un pedido grande se suspende esperando aprobación, guarda el checkpoint y el programa termina; otra corrida lo reanuda desde disco.

## Qué muestra

- `TAiWaitApprovalTool` (dueño: el nodo `Aprobar`) con `SuspendReason` y `ContextKey`; `OnSuspend` y `OnExitNode` son `__closure` de `TVenta`.
- `TAiFileCheckpointer` es un `TInterfacedObject`: se entrega como `_di_IAiCheckpointer` con `GetInterface` y la cuenta de referencias lo libera.
- `GetActiveThreads` + `ResumeThread(hilo, nodo, respuesta)`; un `TLLMNode` redacta.

## Uso

```bash
Aprobacion.exe                       # cotiza y queda esperando
Aprobacion.exe --responder "texto"   # el encargado responde; el grafo sigue
Aprobacion.exe --driver Claude
```

## Probado (dic 13 2026)

Win64x, Win64 y Win32 con OpenAI: 1.955.000 COP supera el tope, el checkpoint queda en `checkpoints\`, la segunda corrida lo recupera, el Redactor escribe (aprobado o rechazado) y no quedan pedidos pendientes.
