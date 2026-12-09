# EPLMC

EPLMC is a Haskell model checker for Epistemic Protocol Logic (EPL). In an EPL
model, each possible world has an expectation that specifies which sequences of
events can occur there. When agents observe a public event, they can rule out
worlds whose expectations are incompatible with what they have seen. EPLMC
checks what the agents know after such observations and how their knowledge
changes when a protocol replaces their expectations. The logic is described in
[Hidden protocols: Modifying our expectations in an evolving world](https://doi.org/10.1016/j.artint.2013.12.001).

## Quick start

With GHC and Cabal installed, you can build EPLMC and open its interactive
prompt from the repository root.

```text
cabal update
cabal build all
cabal run eplmc-cli:exe:eplmc
```

The door example has two worlds. In the first, the door is open and the agent
expects either a knock or a bell. In the second, the door is closed and the
agent expects only a knock. The open-door world is the actual one. The file
includes three formulas, which EPLMC checks when it loads the model.

```text
eplmc> :load examples/model.json
door_open	True
know[1] door_open	False
observe[Bell] know[1] door_open	True
```

The first two results express the difference between the door being open and
agent 1 knowing that it is open. Initially the agent considers both worlds
possible. A bell rules out the closed-door world, so the agent then knows that
the door is open. A knock is consistent with both worlds. We can check its
effect at the same prompt because each formula starts from the original model.

```text
eplmc> observe[Knock] know[1] door_open
observe[Knock] know[1] door_open	False
eplmc> :q
```

The `:load` command accepts an absolute path or a path relative to the
directory where EPLMC was launched. Paths containing spaces use the same
syntax without quotation marks. If a file fails to load, the prompt keeps
the previous model for further queries.

The command `:help` displays the menu. Either `:q` or `:quit` closes the
session, as does end of input. The command `cabal run eplmc-cli:exe:eplmc -- --help`
displays the menu before opening the prompt.

## Explicit models (JSON version 1)

Version 1 describes the worlds individually. In the door example, the entries
for worlds 0 and 1 specify what is true in each world and which observations
are possible there. The agent's `classes` specify which of those worlds the
agent can distinguish. [Door example](examples/model.json)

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

The explicit evaluator checks each formula at the world selected by
`actual_world`. A valid model has at least one world and gives each world a
distinct integer ID. At a given world, the listed propositions are true and
all other propositions are false. Its expectation admits at least one event
sequence, which can be the empty sequence (`$`).

Each agent has a distinct integer ID and a partition of the worlds. Every
world belongs to exactly one class in that partition, and each class is nonempty.
Here, `[[0, 1]]` places worlds 0 and 1 in the same class. If we change the
partition to `[[0], [1]]`, the agent can distinguish the two worlds and already
knows that the door is open before either event occurs.

Both versions of the JSON format accept exactly one of two fields for queries.
The `formula` field holds one string, and `formulas` holds a nonempty array of
strings. EPLMC validates the entire file before accepting it, then prints one
line per formula in the order supplied, including duplicates. Each line
contains the formula and its Boolean result (`True` or `False`), separated by a tab.
EPLMC prints whitespace within the formula as spaces and sends errors to
standard error. For instance, `formulas[1]` identifies an error in the second
formula.

## Symbolic models (JSON version 2)

Version 2 describes worlds through Boolean variables and conditions. This is
useful when a condition describes many worlds that would otherwise have to be
listed separately. EPLMC builds binary decision diagrams (BDDs) directly from
those conditions. In the door model, the single variable `door` distinguishes
the same two worlds as before. If the following model is saved as
`symbolic-model.json`, `:load symbolic-model.json` gives the same three results.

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

The `variables` field gives each state variable a distinct name. The
`constraint` selects the assignments that represent valid worlds and admits at
least one assignment. Here it is `true`, so either value of `door` is possible.
The `actual_state` field selects one valid assignment by giving a JSON Boolean
for every declared variable, with no extra keys. If the variable list is empty,
`{}` is the only assignment.

Formulas refer to the propositions defined over these variables. The entry
`"door_open": "door"` makes the proposition `door_open` true in precisely the
worlds where `door` is true. An unlisted proposition is false. A state variable
can also distinguish worlds that agree on all propositions but have different
expectations.

Each agent has a distinct integer ID and an `observes` list. Two valid worlds
are indistinguishable to that agent iff they agree on every variable in the
list. In the example the list is empty, so both worlds look alike to agent 1.
If the list contains `door`, the agent can distinguish them and
`know[1] door_open` holds in the selected state.

In the door model, the same state variable also determines the expectation.
The `when` condition `door` selects the open-door world, while `~door` selects the
closed-door world. EPLMC uses BDDs to check that exactly one rule applies
at every valid world. Each rule supplies an expectation with a nonempty
language.

Conditions in `constraint`, `propositions`, and `when` use declared variable
names, `true`, `false`, `~`, `&`, `|`, and parentheses. A version 2 file
contains all the fields in the example, with `formula` as the alternative to
`formulas` for a single query. Both versions also accept an optional
`protocols` field.

## Formulas and observations

Both evaluators accept the same formulas. The Boolean operators are `~` for
negation, `&` for conjunction, and `|` for disjunction, with constants `true`
and `false`. A proposition such as `door_open` expresses a fact at a world.
The formula `know[1] door_open` holds when that fact is true at every world
agent 1 considers possible. The other two modalities, `observe` and `update`,
allow a formula to refer to knowledge after a public observation or a protocol
installation. All three modalities can be nested.

Negation and the modalities bind more tightly than `&`, which binds more
tightly than `|`. The binary operators associate to the left. For example,
`know[1] (p | q)` says that the agent knows the disjunction. In
`know[1] p | q`, only `p` is within the scope of `know[1]`.

Proposition and state-variable names start with a lowercase ASCII letter, and
event names start with an uppercase ASCII letter. The remaining characters
can be ASCII letters, digits, or underscores. Names are case-sensitive. The
words `true`, `false`, `know`, `observe`, and `update` are reserved. Older
models can use numbered propositions such as `1`. Version 1 accepts integers
or digit strings in a world's proposition list, and version 2 accepts digit
strings as keys in `propositions`. World, agent, and protocol-event IDs lie
within the range of a Haskell `Int`.

### Observation expressions

An observation is a finite sequence of events. Each event name denotes one
event, so `DoorOpened` is a single event and `Knock.Bell` is a knock followed
by a bell. The expression `Knock+Bell` allows either event, and `Knock*`
allows any number of knocks, including zero. Repetition (`*`) binds more
tightly than sequence (`.`), which binds more tightly than choice (`+`).
Parentheses change the grouping. For example, `(Knock+Bell)*` accepts every
finite sequence of knocks and bells. Whitespace between tokens is optional.

The expression `$` accepts only the empty sequence (epsilon), while `@`
denotes the empty language. These are the input conventions for both JSON
formats. The legacy Haskell `Show ObExpr` instance prints the two symbols in
reverse. The formula parser accepts parentheses around any observation. In
standalone expectation and protocol strings, a single event is written `Bell`.
Compound forms such as `(Knock+Bell)*` also allow parentheses there.

An observed sequence is feasible at a world if the sequence is a prefix of
a word that its expectation accepts. The prefix can be the whole word. For example,
a world expecting `Bell.Knock` remains possible after `Bell`, with `Knock`
still to come. The facts at that world remain the same. What the agent can
infer depends on which other worlds survive the observation.

In `observe[expression] p`, the expression matches the complete observed
sequence. The formula holds if `p` is true after every feasible matching
sequence at the selected world. In the door model,
`observe[Knock+Bell] know[1] door_open` is false because the knock leaves
both worlds possible. If there is no feasible match, the formula is vacuously
true.

## Protocol updates

A protocol specifies how to replace the expectations at worlds where a
protocol event is available. In the door model, we can make the availability
of such an event depend on whether the door is open. The following object is
the value of the optional `protocols` field in either version of the model.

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

The test `?door_open` makes event 0 available only in the open-door world.
At that world, installation replaces the expectation `Knock+Bell` with `Bell`.
The protocol has just one event, so the agent can rule out the closed-door
world as soon as the protocol is installed. After reloading the file,
`update[announcement,0] know[1] door_open` returns `True` even before the
agent hears a bell.

Protocol expressions use the event names and regular operations of observation
expressions, including `$` and `@`. They also allow Boolean tests such as
`?(door_open&ready)`. A test consumes no event and leaves the facts unchanged.
A protocol expression can denote the empty language. If the designated event
is unavailable at the selected world, the update formula is vacuously true.

A protocol contains at least one event and gives each event a distinct integer
ID. Its agents are exactly the agents of the model, and each agent's classes
partition the protocol events. A protocol name starts with an ASCII letter or
underscore. Later characters can also be digits. EPL keywords are reserved.
EPLMC checks all supplied protocols, including unused events, and reports
references to unknown protocols or event IDs.

With two protocol events, an agent can remain uncertain after installation and
learn which event occurred from a later observation. The research examples
illustrate this with a protocol that expects a bell when a secret holds and a
knock otherwise. [Explicit model](examples/research-v1.json) · [Symbolic model](examples/research-v2.json)

## Haskell library

The command `cabal repl eplmc-core` opens the explicit evaluator in GHCi, and
`cabal repl eplmc-symbolic` opens the symbolic evaluator. The examples below
use the symbolic library. In GHCi, `:{` and `:}` delimit a multiline definition.

### Direct symbolic input

The library type `StateModelSpec` expresses the same conditions as JSON
version 2. In this example, `door` is a condition on the state variable and
`doorOpen` is the proposition used in the formula. We can compile the model
once and check `afterBell` at the assignment where the door is open.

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

afterBell :: EPLForm Int
afterBell = PO (ObLit "Bell") (Kn (Agt 1) doorOpen)

result :: Either Symbolic.SymbolicError Bool
result = do
    model <- Symbolic.compileStateModel description
    Symbolic.isTrueAtState model [("door", True)] afterBell
-- Right True
```

The condition language uses `Top`, `Prp (NamedProp name)`, `Ng`, `Conj`, and
`Disj`, with `Disj []` for false. When several assignments are of interest,
`satisfyStates model formula` computes the satisfying set once. The resulting
`StateSet` retains the variable names and the constraint, so
`memberState [("door", True)] resultSet` can test an assignment against that
set. Both `memberState` and `isTrueAtState` report incomplete assignments,
extra or repeated variables, and assignments outside the constraint.

### Explicit model conversion

An explicit model can also serve as input to the symbolic evaluator. The
function `compileModel` assigns a binary code to each world ID, so worlds with
identical facts retain their separate identities. The following example checks
the same `afterBell` formula at world 0.

```haskell
import EPLMC (EpExpM(..))

explicitModel :: EpExpM Int
explicitModel = Mo [0, 1] [Agt 1]
    [(0, [NamedProp "door_open"]), (1, [])]
    [(0, ObAlt (ObLit "Knock") (ObLit "Bell")), (1, ObLit "Knock")]
    [(Agt 1, [[0, 1]])]

explicitResult :: Either Symbolic.SymbolicError Bool
explicitResult = do
    model <- Symbolic.compileModel explicitModel
    Symbolic.isTrueAt model 0 afterBell
-- Right True
```

For a converted model, `satisfy model formula` returns a `WorldSet` represented
by a BDD. The query `memberWorld world resultSet` tests a single original ID.
When a list is needed, `worldSetMembers resultSet` enumerates the satisfying
IDs in their original order. The function `satisfyingWorlds model formula`
combines evaluation and enumeration, while `worldSetNodeCount resultSet`
measures the size of the result diagram.

Symbolic construction and evaluation return `Either SymbolicError a`.
The evaluator validates references throughout the formula, including branches
that are unreachable at the selected world. The explicit function
`EPLMC.isTrueAt` returns a `Bool` and assumes a valid model with complete
world tables and agent partitions.

### Formula parsing

A formula that names a protocol refers to a definition supplied by the model.
The library first parses the formula text with `EPLFormParser.parseEPL`, then
resolves those references with `EPLInput.resolveEPL`.

```haskell
parseEPL :: String -> Either ParseError ParsedFormula
resolveEPL :: ProtocolEnv -> ParsedFormula -> Either ResolveError (EPLForm Int)
```

A syntax error includes its source location. During resolution, the protocol
environment supplies a `Map String (PrtM Int)` in which the resolver looks up
each protocol name and checks the selected event ID. An empty map suffices for
formulas without protocol references. The standalone `parseObExpr` and
`parsePrtExpr` functions can throw exceptions. The CLI catches these when
reading a model and identifies the JSON field containing the error.

## Symbolic evaluation

The symbolic evaluator uses the `decision-diagrams` package to represent sets
of worlds and relations between them. A BDD shares repeated parts of a Boolean
condition. Conjunction intersects the sets of worlds satisfying its two
arguments, and negation takes the complement within the valid worlds. For a
knowledge query, a counterexample at a world is an indistinguishable world
where `p` is false. The evaluator finds the worlds with such a counterexample
for agent 1 and takes their complement to obtain the worlds satisfying
`know[1] p`.

A public observation has two effects that matter for the next query. It
restricts the possible worlds and determines what remains of their
expectations. Worlds with the same expectation share a nondeterministic finite
automaton (NFA). At each step all expectation automata consume the same event,
so a knowledge query compares worlds under a common observation history.
The explicit evaluator explores combinations of active NFA states.
The symbolic evaluator represents these combinations with BDDs and searches
backwards from accepted observations where the queried formula fails. At each
step it adds the states from which one event leads to a state already in the
set. The search ends when the set stops growing, even when repetition admits
arbitrarily long observations.

For a protocol update, the evaluator introduces fresh variables for the
protocol events and uses them to combine world and event relations without
listing every world–event pair. Separate variables represent the observation
history. Both the BDDs and the number of distinct expectations produced by
protocol tests can grow exponentially.

## Regression tests

The three regression suites cover the core library, the JSON interface, and
the symbolic evaluator. The following commands run them from the repository
root. Cabal builds their dependencies, including the parsers, as needed.

```text
cabal test eplmc-tests:test:regression
cabal test eplmc-cli:test:input-regression
cabal test eplmc-symbolic:test:symbolic-regression
```

The symbolic suite constructs its models and formulas in Haskell, so it can
also run directly through GHC. On models with up to three worlds, it compares
the two evaluators for every valuation of one proposition and every agent
partition. Since the evaluators share the NFA implementation, the suite also
checks cases with independently derived answers.

On 6 December 2026, all four packages built with GHC 9.10.3. The suites passed
105 core, 92 CLI input, and 5,691 symbolic checks. The symbolic suite
included 1,120 comparisons between direct symbolic input and explicit models,
alongside cases with invalid inputs and a 70-variable model. The CLI checks
for both research examples covered follow-up formulas and retention of the
previous model after a failed load.

The optional `eplmc-symbolic:bench:paper-bench` benchmark measures the time
taken to construct models and check formulas as the world space, observation
language, or protocol product grows. Cabal excludes benchmarks from normal
builds.

## Source layout

The repository contains four Cabal packages and a collection of example model
files. [Cabal project](cabal.project)

| Directory | Contents |
| --- | --- |
| [core/](core/) | Explicit evaluator, shared EPL types, parsers, and automata |
| [symbolic/](symbolic/) | Symbolic evaluator, model construction, tests, and benchmark |
| [cli/](cli/) | Interactive prompt, JSON reader, and input tests |
| [tests/](tests/) | Regression tests for EPL and observations |
| [examples/](examples/) | JSON models for the interactive prompt |

The two public evaluator modules are [EPLMC](core/src/EPLMC.hs) and
[EPLSymbolic](symbolic/src/EPLSymbolic.hs). They share the formula and
protocol types in [EPLSyntax](core/src/EPLSyntax.hs). The CLI reads JSON
through [ModelInput](cli/app/ModelInput.hs), and direct symbolic construction
uses the [State module](symbolic/src/EPLSymbolic/State.hs).

The maintained lexer and parser definitions are the `.x` and `.y` files in
`core/src/`. During a build, Cabal invokes Alex and Happy and writes the
generated Haskell under `dist-newstyle/`.

For work on the automata themselves, `Ob2DFA.findWitness` returns
`Either DfaError (Maybe ObservationWord)`. An `ObservationWord` is a list of
event names. A malformed deterministic finite automaton yields a `Left` error,
whereas `Right Nothing` means that the automaton accepts no word. The result
`Right (Just [])` is a witness for the empty word. The legacy
`publicObservationWitnesses` function returns a selection of witnesses.
The explicit evaluator accepts an alternative `ObservationBackend` through
`EPLMC.isTrueAtWith`.

## Licence

EPLMC is distributed under the [MIT licence](LICENSE). Each Cabal package
includes a copy.
