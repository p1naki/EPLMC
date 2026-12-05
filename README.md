# EPLMC

EPLMC is a Haskell model checker for the EPL logic described in
[Hidden protocols: Modifying our expectations in an evolving world](https://doi.org/10.1016/j.artint.2013.12.001),
published in *Artificial Intelligence* (2014). It checks what agents know,
how public observations change that knowledge, and what happens when a protocol
is installed.

You describe the possible worlds, the facts true in them, what agents can
distinguish, and which event sequences each world expects. EPLMC checks a
formula at a selected world.

There are two ways to supply a model:

| Input | How worlds are described | CLI evaluator |
| --- | --- | --- |
| JSON version 1 | A list of worlds and agent partitions | Explicit |
| JSON version 2 | Boolean variables and conditions | Symbolic, using BDDs |

The Haskell library also lets you convert an explicit model to a symbolic one.
Both evaluators support Boolean formulas, knowledge, regular observations, and
protocol updates, including nested combinations.

- [Quick start](#quick-start)
- [Explicit models](#explicit-models-json-version-1)
- [Symbolic models](#symbolic-models-json-version-2)
- [Formulas and observations](#formulas-and-observations)
- [Protocol updates](#protocol-updates)
- [Haskell library](#haskell-library)
- [How symbolic checking works](#how-symbolic-checking-works)
- [Tests and current verification](#tests-and-current-verification)
- [Source layout](#source-layout)

## Quick start

You need GHC and Cabal. From the repository root, run:

```text
cabal update
cabal build all
cabal run eplmc-cli:exe:eplmc
```

Cabal builds the declared dependencies, including the Alex and Happy parser
generators. Generated Haskell belongs in `dist-newstyle/`; the maintained lexer
and parser sources are the `.x` and `.y` files in `core/src/`.

At the prompt, load the included [example](examples/model.json):

```text
:help for help menu
eplmc> :load examples/model.json
door_open	True
know[1] door_open	False
observe[Bell] know[1] door_open	True
eplmc> ~door_open
~door_open	False
eplmc> :q
```

These are the expected results. In this model, the door is open at world 0 and
closed at world 1. Agent 1 initially considers both worlds possible, so it does
not know that the door is open. Only world 0 expects `Bell`. After observing
`Bell`, world 1 is ruled out and the agent knows the door is open.

| Prompt input | Action |
| --- | --- |
| `:load filename.json` | Validate a model, check its formulas, and retain it |
| An EPL formula | Check it against the retained model and selected world |
| `:help` | Show the command menu |
| `:q` or `:quit` | Exit |

End of input also exits. For startup help, run
`cabal run eplmc-cli:exe:eplmc -- --help`; the prompt opens after the menu.

Paths are relative to the directory where you started the program. Enter paths
containing spaces directly after `:load `, without adding quotes. A failed load
leaves the previous model available.

Every formula starts from the original loaded model. Observations and updates
inside one formula do not change the model used for the next formula. Results
contain the original formula, a tab, and `True` or `False`. Whitespace within a
displayed formula is replaced with spaces. Errors go to stderr; the prompt
continues after an input error.

The CLI currently provides this interactive interface. Noninteractive `check`
and `validate` commands are not implemented.

## Explicit models: JSON version 1

This is the complete model used above:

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

- `actual_world` selects an existing world by its integer identifier.
- `worlds` must be nonempty, with distinct identifiers. Each world lists the
  propositions true there; all others are false.
- `expectation` is an observation expression describing possible event sequences.
  Its language must be nonempty. The empty word, written `$`, is allowed.
- Each agent has a distinct integer `id`. Its `classes` partition all worlds:
  every world must appear exactly once, and no class may be empty. Worlds in
  the same class are indistinguishable to that agent.

For example, `[[0, 1]]` means that the agent cannot distinguish the two worlds.
Changing it to `[[0], [1]]` lets the agent distinguish them.

Both input versions require either a nonempty `formulas` array of strings or
one `formula` string. Supplying both fields is an error. Formula order and
duplicates are preserved, and every formula is validated before the file is
accepted. An error in the second formula is identified as `formulas[1]`.

## Symbolic models: JSON version 2

Version 2 describes worlds using Boolean assignments. It builds BDDs directly,
without first making a list of all worlds. Save the following as, for example,
`symbolic-model.json`, then use `:load symbolic-model.json`.

```json
{
  "version": 2,
  "variables": ["door"],
  "constraint": "true",
  "actual_state": {"door": true},
  "propositions": {"door_open": "door"},
  "agents": [
    {"id": 1, "observes": []}
  ],
  "expectations": [
    {"when": "door", "expectation": "Knock+Bell"},
    {"when": "~door", "expectation": "Knock"}
  ],
  "formulas": [
    "door_open",
    "know[1] door_open",
    "observe[Bell] know[1] door_open"
  ]
}
```

This describes the same two possibilities as the explicit example. Its expected
results are also `True`, `False`, and `True`.

| Field | Meaning |
| --- | --- |
| `variables` | Distinct names for the Boolean state variables |
| `constraint` | A condition selecting which assignments are valid worlds |
| `actual_state` | The selected world, assigning a JSON Boolean to every variable |
| `propositions` | EPL proposition names mapped to conditions over state variables |
| `agents` | Distinct agent IDs, each with an `observes` list of variable names |
| `expectations` | Rules pairing a `when` condition with an `expectation` expression |

All fields in the example are required, except that `formula` may replace
`formulas`. The optional `protocols` field works in either input version.

Conditions use declared variable names, `true`, `false`, `~`, `&`, `|`, and
parentheses. They cannot contain knowledge, observations, updates, or numbered
atoms. The constraint must allow at least one world. An empty variable list
describes one possible assignment, represented by `"actual_state": {}`.

The selected state must assign every declared variable, contain no extra
variables, and satisfy the constraint. Use JSON Booleans such as `true`,
not strings such as `"true"`.

State variables and EPL propositions have different roles. Here, `door` is a
variable and `door_open` is the fact queried by formulas. Variables do not
automatically become propositions. Unlisted propositions are false. Extra
variables can distinguish worlds that have the same facts but different
expectations or agent information.

Two valid worlds are indistinguishable to an agent when they agree on every
variable in that agent's `observes` list. An empty list makes all valid worlds
indistinguishable. In the example, changing `observes` to `["door"]` makes
`know[1] door_open` true at the selected state.

Exactly one expectation rule must apply at each valid world. Conditions may
neither overlap nor leave a gap within the constraint. Every expectation
expression must have a nonempty language. These checks use BDDs; they do not
enumerate worlds.

## Formulas and observations

### Formula syntax

| Formula | Meaning |
| --- | --- |
| `true`, `false` | Boolean constants |
| `door_open` | A named proposition |
| `1` | A legacy numbered proposition |
| `~p` | Negation |
| `p & q` | Conjunction |
| `p \| q` | Disjunction |
| `know[1] p` | Agent 1 knows `p` |
| `observe[Bell] p` | `p` holds after every feasible observation matching `Bell` |
| `update[announcement,0] p` | Install event 0 of the named protocol, then check `p` |

Negation and modalities bind more tightly than `&`, which binds more tightly
than `|`. Binary Boolean operators associate to the left. Parentheses group
formulas: `know[1] (p | q)` differs from `know[1] p | q`.

Proposition and state-variable names start with a lowercase ASCII letter.
Event names start with an uppercase ASCII letter. Names may then contain ASCII
letters, digits, or underscores, and are case-sensitive. Examples include
`door_open`, `p2`, `Bell`, and `DoorOpened2`. EPL keywords are reserved.

Legacy integer propositions remain supported. Version 1 accepts integers or
strings naming integers in its proposition lists. Version 2 accepts strings
naming integers as keys in `propositions`. World, agent, and protocol-event
identifiers are integers within the platform's `Int` range.

### Observation expressions

| Expression | Accepted event sequences |
| --- | --- |
| `Bell` | One event named `Bell` |
| `Knock+Bell` | Either `Knock` or `Bell` |
| `Knock.Bell` | `Knock` followed by `Bell` |
| `Knock*` | Zero or more `Knock` events |
| `(Knock+Bell)*` | Any finite sequence of those two events, including the empty sequence |
| `$` | Only the empty sequence |
| `@` | No sequence |

Precedence is repetition `*`, then sequence `.`, then choice `+`.
An event label is atomic: `Bell` is one event, and `Bell.DoorOpened` is two.
Whitespace is ignored between tokens; a sequence still needs its dots.

Observations reveal which worlds remain possible; they do not create facts.
Observing `Bell` does not itself make a proposition named `bell` true.

A word is feasible at a world when its expectation has a continuation after that
word. For example, a world expecting `Bell.Knock` survives observing `Bell`,
with `Knock` still expected. The observation expression in the formula must
accept the complete observed word.

`observe[expression] formula` checks every feasible matching word, not just one
chosen word. If there is no feasible match at the selected world, the formula
is true. Repetition is handled without imposing a word-length limit.

Inside EPL formulas, parentheses can group observations freely. The standalone
expectation and protocol parsers retain more restricted grouping: use `Bell`
rather than a redundant `(Bell)`. Compound forms such as `(Knock+Bell)` and
`(Knock+Bell)*` are supported.

The input convention is **`@` for the empty language and `$` for epsilon**.
The legacy Haskell `Show ObExpr` output reverses these symbols; do not use that
display as a serialization format.

## Protocol updates

An optional `protocols` object names finite protocol models. For example, set
`protocols` in either model file to:

```json
{
  "announcement": {
    "events": [
      {"id": 0, "protocol": "?door_open.Bell"}
    ],
    "agents": [
      {"id": 1, "classes": [[0]]}
    ]
  }
}
```

Then add this formula to the file, or enter it after loading:

```text
update[announcement,0] know[1] door_open
```

The Boolean test `?door_open` enables this event only where the door is open.
At the selected world in either example, the result is `True`. The installed
expectation is `Bell`.

Protocols use the same event, choice, sequence, repetition, and `@/$` notation,
with Boolean tests such as `?door_open` or `?(door_open&ready)`. Tests consume
no event and do not change facts. Installation replaces the previous
expectations. If the designated event cannot apply, the update formula is true.

Each protocol needs a nonempty list of distinct event IDs. Its agents must
match the model's agents, and each agent's classes must partition the protocol
events. Protocol expressions may describe an empty language. All supplied
protocols are validated, including unused events.

Protocol names start with an ASCII letter or underscore, followed by ASCII
letters, digits, or underscores. EPL keywords cannot be protocol references.
Unknown protocol or event references are input errors.

## Haskell library

Use `eplmc-core` for the explicit evaluator and `eplmc-symbolic` for BDD
evaluation. Start an interactive session with `cabal repl eplmc-core` or
`cabal repl eplmc-symbolic`. The following examples are Haskell source;
in GHCi, use `:{` and `:}` around multiline definitions.

### Build a symbolic model directly

```haskell
import BoolForm (Proposition(..))
import EPLSyntax (EPLForm(..))
import ObExpr (ObExpr(..))
import Util (Agent(..))
import qualified EPLSymbolic as Symbolic

door, doorOpen :: EPLForm Int
door = Prp (NamedProp "door")
doorOpen = Prp (NamedProp "door_open")

description :: Symbolic.StateModelSpec
description = Symbolic.StateModelSpec
    { Symbolic.stateVariables = ["door"]
    , Symbolic.stateConstraint = Top
    , Symbolic.statePropositions = [(NamedProp "door_open", door)]
    , Symbolic.stateAgents = [(Agt 1, [])]
    , Symbolic.stateExpectations =
        [ (door, ObAlt (ObLit "Knock") (ObLit "Bell"))
        , (Ng door, ObLit "Knock")
        ]
    }

result :: Either Symbolic.SymbolicError Bool
result = do
    model <- Symbolic.compileStateModel description
    Symbolic.isTrueAtState model [("door", True)]
        (PO (ObLit "Bell") (Kn (Agt 1) doorOpen))
-- Right True
```

Conditions in `StateModelSpec` use the Boolean constructors of `EPLForm Int`:
`Top`, `Prp (NamedProp name)`, `Ng`, `Conj`, and `Disj`.
`Disj []` represents false. In these conditions, names refer to state variables.

Compile once and reuse the model. `satisfyStates model formula` returns a
`StateSet` without listing assignments. Query it with
`memberState [("door", True)] resultSet`. The result retains its original
model's variable names and constraint. Missing, repeated, or extra variables,
and assignments outside the constraint, are errors.

### Convert an explicit model

With the imports above, also import `EpExpM(..)` from `EPLMC`:

```haskell
import EPLMC (EpExpM(..))

explicitModel :: EpExpM Int
explicitModel = Mo [0,1] [Agt 1]
    [(0,[NamedProp "door_open"]),(1,[])]
    [(0,ObAlt (ObLit "Knock") (ObLit "Bell")),(1,ObLit "Knock")]
    [(Agt 1,[[0,1]])]

explicitResult :: Either Symbolic.SymbolicError Bool
explicitResult = do
    model <- Symbolic.compileModel explicitModel
    Symbolic.isTrueAt model 0
        (PO (ObLit "Bell") (Kn (Agt 1) doorOpen))
-- Right True
```

`compileModel` validates the explicit model and assigns binary codes to its
world IDs, independently of their facts. Worlds with equal proposition values
remain distinct. This conversion reads the supplied world list.

| Function | Result |
| --- | --- |
| `satisfy model formula` | A BDD-backed `WorldSet` |
| `memberWorld world resultSet` | Whether an original world ID belongs to that set |
| `worldSetMembers resultSet` | Satisfying IDs in their original model order |
| `satisfyingWorlds model formula` | Evaluation followed by that enumeration |
| `worldSetNodeCount resultSet` | Size of the result diagram, not total model memory |

Symbolic construction and queries return `Either SymbolicError ...`.
Malformed models and unknown world, agent, or protocol-event references are
errors. Formula references are checked even in branches that cannot be reached.

The explicit `EPLMC.isTrueAt` API remains available and returns `Bool`. It
assumes a well-formed model and uses partial lookups; callers constructing
models by hand must establish those invariants.

### Parse formula text

```haskell
parseEPL :: String -> Either ParseError ParsedFormula
resolveEPL :: ProtocolEnv -> ParsedFormula -> Either ResolveError (EPLForm Int)
```

Import `parseEPL` from `EPLFormParser`, and the remaining types and
`resolveEPL` from `EPLInput`. Parse first, then resolve against a
`Map String (PrtM Int)` of named protocols. Use an empty map when no protocols
are referenced. Parsing reports source locations; resolution checks protocol
and selected-event references.

The standalone `parseObExpr` and `parsePrtExpr` APIs are legacy parsers that
can throw exceptions. The CLI contains those exceptions and reports the
offending JSON field.

## How symbolic checking works

A binary decision diagram (BDD) represents a set of Boolean assignments, sharing
common parts of the conditions. The symbolic evaluator uses these diagrams for
world sets and agent relations.

- **Boolean formulas:** combine or complement sets of worlds. Complements are
  restricted to the valid worlds in the current model.
- **Knowledge:** find related worlds where the body is false. The formula holds
  where no such counterexample exists.
- **Observations:** worlds with equal expectations share a nondeterministic finite
  automaton (NFA). BDDs describe which NFA states are active. Every expectation
  automaton consumes the same event at each step.
- **Observation search:** start with states where an accepted observation makes
  the body false, then repeatedly add states that can reach a failure in one
  event. Stop when the BDD no longer changes. This handles repetition and cycles
  without listing words or all combinations of active NFA states.
- **Protocol updates:** add event variables and combine world and event
  relations, without building a list of every world–event pair.

Knowledge inside an observation compares worlds under the same observation
history. Protocol event variables remain separate from variables recording that
history. The explicit evaluator instead explores distinct combinations of
remaining NFA states, and provides a reference for small-model comparisons.

BDD evaluation uses the `decision-diagrams` package. Symbolic representation
does not guarantee a smaller or faster computation: BDDs can grow exponentially,
as can the list of distinct expectation expressions produced by protocol tests.
Direct symbolic input avoids enumerating the initial worlds; requesting
`worldSetMembers` for a converted explicit model still enumerates its results.

## Tests and current verification

From the repository root:

```text
cabal test eplmc-tests:test:regression
cabal test eplmc-cli:test:input-regression
cabal test eplmc-symbolic:test:symbolic-regression
```

These commands build dependencies as needed, including generated parsers.

| Suite | Coverage |
| --- | --- |
| Core | Parsing, precedence, errors, automata operations, observations, and updates |
| CLI | Version 1 JSON validation, formula lists, references, and follow-up queries |
| Symbolic | Comparisons with the explicit evaluator, known expected results, nested observations and updates, and NFA operations |

The symbolic suite constructs models and formulas directly in Haskell. It can
therefore run through GHC without generating parser sources. It includes all
valuations of one proposition and all agent partitions for up to three worlds,
along with cases that check shared observation history and large symbolic
protocol products.

**Verification status after adding direct symbolic input:** the existing 4,544
symbolic regression cases passed. Ten additional direct-library checks passed,
including small explicit comparisons and a 70-variable model. Those ten checks
were run separately and are not yet part of the repository's regression suite.
The new version 2 JSON/CLI path has not yet been built or run; broader version 2
input regressions remain outstanding.

## Source layout

| Location | Purpose |
| --- | --- |
| [core/](core/) | Explicit model checking, shared syntax, parsers, and automata |
| [symbolic/](symbolic/) | BDD construction, evaluation, observation search, and symbolic tests |
| [cli/](cli/) | Interactive prompt, JSON loading, and CLI tests |
| [tests/](tests/) | Core and observation regression tests |
| [examples/model.json](examples/model.json) | Complete version 1 example |
| [cabal.project](cabal.project) | The four local Cabal packages |

Useful starting points are [EPLMC.hs](core/src/EPLMC.hs) for explicit evaluation,
[EPLSyntax.hs](core/src/EPLSyntax.hs) for formulas and protocols,
[EPLSymbolic.hs](symbolic/src/EPLSymbolic.hs) for the symbolic API,
[State.hs](symbolic/src/EPLSymbolic/State.hs) for direct model construction, and
[ModelInput.hs](cli/app/ModelInput.hs) for JSON input.

Lexer and parser changes belong in `core/src/*.x` and `core/src/*.y`.
Preserve the existing input `@/$` mappings for compatibility. Keep logical
semantics unchanged when improving names or documentation.

For lower-level automata work, `Ob2DFA.findWitness` distinguishes malformed DFAs,
no witness, and an accepted empty word using
`Either DfaError (Maybe ObservationWord)`. An `ObservationWord` is a list of
atomic event names. Prefer the checked DFA functions to legacy partial wrappers.
The legacy `publicObservationWitnesses` helper is not a complete EPL observation
enumerator. `ObservationBackend` and `EPLMC.isTrueAtWith` allow alternative
observation-language implementations within the explicit evaluator.

## License

[MIT](LICENSE). Each package includes its own license file.

