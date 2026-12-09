# EPLMC

EPLMC is a Haskell model checker for Epistemic Protocol Logic (EPL).
Pinaki Chakraborty described the first version of EPLMC in his master’s
dissertation at the Indian Statistical Institute,
[*Multi-Agent Systems: Model-Checking in Logics of Protocols*](https://digitalcommons.isical.ac.in/masters-dissertations/5/).

EPLMC checks what an agent knows, what the agent learns from a public observation, and how
the answer changes when a new protocol determines which events to expect.
For an introduction to the logic and its original paper, see the
[guide to Epistemic Protocol Logic](docs/Epistemic-Protocol-Logic.md).

## Quick start

With GHC and Cabal installed, you can start EPLMC from the repository root.
Cabal builds the executable and its dependencies on the first run.

```text
cabal update
cabal run eplmc-cli:exe:eplmc
```

At the prompt, `:load examples/model.json` opens the door example and checks
the three formulas in the file.

```text
eplmc> :load examples/model.json
door_open	True
know[1] door_open	False
observe[Bell] know[1] door_open	True
```

The door is open, but agent 1 initially considers both an open door and a
closed door possible. A bell can sound only when the door is open. Once the
agent hears it, they know the door is open. A knock can occur in either world,
which gives a different answer at the same prompt.

```text
eplmc> observe[Knock] know[1] door_open
observe[Knock] know[1] door_open	False
```

Each query starts from the loaded model. The command `:load` accepts an
absolute path or a path relative to the directory where you started EPLMC.
Paths containing spaces are entered without quotes. If a file fails to load,
you can continue using the previous model. The command `:help` lists the
commands, and `:q` or `:quit` closes the session.

## Writing a model

EPLMC accepts two JSON formats. Version 1 is convenient when you can list the
worlds individually. Version 2 lets you describe them through Boolean
conditions. Both formats accept the same formulas and protocols.

### Explicit worlds

The door model is a complete version 1 input. You can copy it and change the
worlds, the agent's information, or the formulas. [Door model](examples/model.json)

```json
{
  "version": 1,
  "actual_world": 0,
  "worlds": [
    {"id": 0, "propositions": ["door_open"], "expectation": "Knock+Bell"},
    {"id": 1, "propositions": [], "expectation": "Knock"}
  ],
  "agents": [
    {"id": 1, "classes": [[0, 1]]}
  ],
  "formulas": [
    "door_open",
    "know[1] door_open",
    "observe[Bell] know[1] door_open"
  ]
}
```

The `actual_world` field selects the world where EPLMC checks the formulas.
Each world has a distinct integer ID, a list of the propositions true there,
and an expectation allowing at least one event sequence. An agent's `classes`
group the worlds it cannot distinguish. Each world belongs to exactly one
nonempty class for each agent. If you change `[[0, 1]]` to `[[0], [1]]` and
reload the file, `know[1] door_open` becomes true before the bell sounds.

### Boolean state variables

In version 2, `variables` names the Boolean state variables and `constraint`
selects the assignments that represent possible worlds. The `actual_state`
field gives a JSON Boolean for every variable and satisfies the constraint.
The `propositions` field defines the facts that formulas can refer to. For
example, `"secret": "secret_bit"` makes the proposition `secret` true at
assignments where `secret_bit` is true.

Each agent's `observes` list names the variables the agent can distinguish.
An empty list leaves all valid assignments possible for that agent.
Expectation rules pair a `when` condition with an `expectation`. Exactly one
rule applies at each valid assignment. Conditions use the declared variables,
`true`, `false`, `~`, `&`, `|`, and parentheses.

The command `:load examples/research-v2.json` loads a device with a secret bit
and checks what its agent learns under a protocol named `reveal`. The same device is available in both formats.
[Symbolic model](examples/research-v2.json) · [Explicit model](examples/research-v1.json)

## Writing a query

Both formats accept a single `formula` string or a nonempty `formulas` array.
EPLMC prints one line per formula, in input order, with a tab before `True` or
`False`. After loading the file you can enter further formulas at the prompt.

Proposition names such as `door_open` start with a lowercase letter. Event
names such as `Bell` start with an uppercase letter. Names are case-sensitive
and use ASCII letters, digits, and underscores after the first letter. The
Boolean operators are `~` (negation), `&` (and), and `|` (or). Parentheses
set the scope, as in `know[1] (p | q)`.

An expectation can describe a choice (`Knock+Bell`), a sequence (`Knock.Bell`),
or repetition (`Knock*`). The symbol `$` denotes the empty sequence, and `@`
denotes the empty language. In `observe[Knock+Bell] know[1] door_open`, the
agent would have to know the door is open after every feasible choice. The knock
alone makes this query false in the original door model.

A query can also combine installation and observation. In the device example,
`update[reveal,0] observe[Bell] know[1] secret` asks whether the agent knows
the secret after protocol event 0 is installed and a bell is heard.
[Worked protocol example](docs/Epistemic-Protocol-Logic.md#protocol-installation)

## Haskell library

For use in Haskell, `cabal repl eplmc-core` opens the explicit evaluator in
GHCi. The symbolic evaluator is available with `cabal repl eplmc-symbolic`.

## Licence

EPLMC is distributed under the [MIT licence](LICENSE).
