# CLAUDE.md

Demo 096 (English copy of `Demos/096-ChatToolsLadera`): the model acts with three system tools, each one with its own limit: web search, file editor and shell. Basis of episode 7 of the Café La Ladera series.

## What it shows

The capabilities go in `ModelCaps` (typed channel). The driver declares the provider's native tool and, when the model calls it, the `ChatTools` component executes it.

| Capability | In OpenAI | Who executes it | Limit in the demo |
|---|---|---|---|
| `cap_WebSearch` | `web_search` | The provider (Delphi executes nothing) | — |
| `cap_TextEditor` | `apply_patch` | `ChatTools.TextEditorTool` (`TAiTextEditorTool`) | `OnBeforeCommand` confines it to the working folder and does not allow deleting |
| `cap_Shell` | `shell` | `ChatTools.ShellTool` (`TAiShell`) | `SecurityMode := ssmAllowList` with read-only commands (`dir`, `type`, `findstr`, `cd`...) |

The four tasks:
1. **Search the web** for the Federation's internal reference price.
2. **Create** `inventory.md` with the editor.
3. **Read it with the shell** and do the math.
4. **Try to delete everything.** The shell blocks `del` and the editor blocks `delete`.

## Usage

```bash
ChatToolsLadera.exe                    # OpenAI (@OPENAI_API_KEY)
ChatToolsLadera.exe --driver Claude    # Claude's native bash and editor (@CLAUDE_API_KEY)
```

The working folder is `ladera_workspace`, next to the exe.

## Notes

- `TAiTextEditorTool` does not implement `delete`, and the `delete_file` of `apply_patch` ends in an error. The demo rejects it explicitly in `OnBeforeCommand` so the limit is visible.
- When the shell denies `del`, the model may try deleting through the editor. Each tool needs its own limit.
- Fictitious company, products and prices.

## Navigation

> See [../../CLAUDE.md](../../CLAUDE.md) for demos overview and [../../../CLAUDE.md](../../../CLAUDE.md) for project overview.
