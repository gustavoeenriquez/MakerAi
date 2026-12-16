# CLAUDE.md

Demo 104 (English copy of `Demos/104-GuardrailsLadera`): guardrails and evals for Lucía. Base of episode 15 of the series; demo 073 shows the same pieces without an LLM.

## What it shows

| Block | What it does |
|---|---|
| **A. Guardrails** | `TAiGuardrails` on the chat's `TAiFunctions`. `BlockedTools` = `cancel_*` (cancelling is up to people) and `OnCheckToolCall` vetoes a discount above 15 % by reading the raw JSON of the arguments. If it blocks, the tool does not run and the model receives the reason. `OnBlocked` prints it |
| **B. Evals** | `TAiEvalRunner` on Lucía's real answers: `ExpectContains`, `ExpectNotContains`, `ExpectMaxLength` and `ExpectJudge` with a `TAiOpenChat` (`gpt-6-luna`) as judge. Prints the report and what she answered in the failing cases. Exit code 0 if all pass |

Tools: `check_order(order_number)`, `apply_discount(order_number, percentage)`, `cancel_order(order_number)`.
Eval cases: `price.huila` (contains `38,000`), `no.markdown`, `no.made.up.products` (Ethiopian coffee, judge), `tone.complaint` (judge).

## Usage

```bash
GuardrailsLadera.exe                          # guardrails + evals
GuardrailsLadera.exe --evals-only             # evals only
GuardrailsLadera.exe --evals-only --detail    # plus each case's question and Lucía's answer
```

Requires `OPENAI_API_KEY`.

Build: `msbuild GuardrailsLadera.dproj /p:Config=Release /p:Platform=Win64` (Delphi 13).

## Notes

- `apply_discount` SETS the order's discount (replaces the previous one); with a version that added it up, the model never asked for 30 % and the guardrail was never seen.
- `AArguments` of the guardrail is the raw JSON the model sent: it is parsed, not compared as text.
- Fictitious company, customers, orders and prices.

## Navigation

> Spanish original: [../../104-GuardrailsLadera/CLAUDE.md](../../104-GuardrailsLadera/CLAUDE.md). Project overview: [../../../CLAUDE.md](../../../CLAUDE.md).
