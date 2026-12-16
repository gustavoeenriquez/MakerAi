# CLAUDE.md

Demo 101 (English copy of `Demos/101-SkillsLadera`): Café La Ladera skills in SKILL.md format, on demand with `TAiSkills`. Basis of episode 11 of the series; demo 091 also shows `TLLMNode` + `TAiSkill` and `TAiPrompts.ApplySkill`.

## The skills (`skills\`)

| Skill | What it has |
|---|---|
| `wholesale-quote` | Prices per kilo, discounts (10 % from 10 kg, 15 % from 25 kg) and `template.md`, which the model reads with `read_skill_file` |
| `complaint-response` | How Lucía replies to an upset customer. The agent of the English demo 102 uses it too |
| `tasting-sheet` | The five-line format of a coffee's sheet |

The model only sees the catalog (one line per skill; the demo prints its size next to the size of the full skills) and loads the one it needs with `use_skill`. The fourth request (a translation) loads none. The demo wraps `read_skill_file` to show each read and delegates it to `TAiSkills.ExecuteReadFile`.

## Usage

```bash
SkillsLadera.exe    # requires OPENAI_API_KEY
```

Expected quote: 15 kg of Sierra Nevada Organic = 1,242,000 COP with the 10 % discount.

## Notes

- `complaint-response` says what to do in each case: if a solution is already under way (as in demo 102, which already has the order and the scheduled exchange), it states it instead of offering the return policy and asking for the order number.
- Fictitious company, products and prices.

## Navigation

> See [../../CLAUDE.md](../../CLAUDE.md) for demos overview and [../../../CLAUDE.md](../../../CLAUDE.md) for project overview.
