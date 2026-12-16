# CLAUDE.md

Demo 105 (English copy of `Demos/105-EnrutadorLadera`): route each customer message to the right agent with Jev (TypeSafe AI), before spending a language model. Base of episode 16 of the series; demo 084 shows the same with accounting and legal domains.

## The graph

```
Reception (TAiJevRouterTool) --(lmConditional)--> Orders | Complaints | Wholesale | Menu | Person
                             --(NextNo)--------> Person  (confidence < MinConfidence)
```

| Piece | What it does |
|---|---|
| `TAiJevRouterTool` | One Jev call per message: picks the route (`AddRoute`, one per agent, described as you would to a receptionist) and answers the `urgent` flag (`AddFlag`). Leaves `Reception.jev.choice/confidence/top/urgent` on the blackboard. `InputField = 'query'` (the questions quote it in backticks) |
| `MinConfidence` | 0.6: below it, the conditional link falls to `NextNo` (Person) |
| `Person` route | For topics that belong to no agent. Without it, Jev picks the "least bad" route with high confidence |
| `Usage` | Requests, tokens and cost of Jev |

The agents are simple nodes so only the decision is shown; in the shop each one would be a `TLLMNode` like the one in demo 102.

## Usage

```bash
EnrutadorLadera.exe    # requires TYPESAFE_API_KEY (does not use OpenAI)
```

Build: `msbuild EnrutadorLadera.dproj /p:Config=Release /p:Platform=Win64` (Delphi 13).

## Notes

- The Spanish demo was calibrated with Spanish texts (confidence 0.97 to 1.00); the English routes and messages have not been run against Jev yet. If a message falls to `Person` with low confidence, adjust the route descriptions or `MinConfidence`.
- Fictitious company and customers.

## Navigation

> Spanish original: [../../105-EnrutadorLadera/CLAUDE.md](../../105-EnrutadorLadera/CLAUDE.md). Project overview: [../../../CLAUDE.md](../../../CLAUDE.md).
