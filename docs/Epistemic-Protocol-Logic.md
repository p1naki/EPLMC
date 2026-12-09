# Epistemic Protocol Logic

A public signal tells an agent something only to the extent that the agent
knows when the signal can occur. Epistemic Protocol Logic (EPL) describes this
dependence by giving each possible world an **expectation**, a set of event
sequences that can occur there. An observation lets the agent rule out worlds.
A protocol changes the expectations under which later observations are
interpreted.

## Worlds and knowledge

In the door example, the actual world is world 0. The door is open there and
either a knock or a bell can sound. In world 1 the door is closed and only a
knock can sound. Agent 1 initially considers both worlds possible.
[Door model](https://github.com/p1naki/EPLMC/blob/main/examples/model.json)

A proposition expresses a fact at a world. The formula `door_open` is true at
world 0. The formula `know[1] door_open` holds iff the door is
open at every world agent 1 considers possible. World 1 makes the knowledge
formula false at world 0. Different agents can have different information,
so the model specifies a separate partition of the worlds for each agent.

## Public observations

After a public observation, every agent has seen the same sequence of events.
A world remains possible if its expectation admits the observed sequence as a
prefix. At each surviving world the expectation becomes the set of possible
continuations. For instance, a world expecting `Bell.Knock` survives a bell
and then expects a knock. Its facts remain unchanged.

In the door model, only world 0 survives a bell. This makes
`observe[Bell] know[1] door_open` true at world 0. Both worlds survive a
knock, so `observe[Knock] know[1] door_open` is false there. In each query
the agent compares the worlds compatible with the particular sound it heard.

Observation expressions also describe sets of sequences. Choice (`+`) allows
either alternative, sequence (`.`) joins successive events, and repetition
(`*`) allows zero or more occurrences. Thus `Tick*.Bell` matches a bell
preceded by any number of ticks, including none. A label such as `DoorOpened`
denotes one event. The expression `$` matches only the empty sequence, and `@`
matches no sequence.

The formula `observe[r] p` checks `p` after **every** sequence that matches `r`
in full and is feasible at the actual world. In the door example,
`observe[Knock+Bell] know[1] door_open` is false because the knock is a
counterexample. If there is no feasible matching sequence, the formula is
vacuously true. For example, `observe[Chime] false` is true in this model
because neither world expects a chime.

## Protocol installation

The device example shows why the order of installation and observation
matters. The device has a mode and a secret bit. Its original expectation is
`Tick*.Bell` in one mode and `Tick*.Knock` in the other. Both values of the
secret bit are possible in each mode. A bell reveals the mode while
leaving the secret unknown.
[Device model](https://github.com/p1naki/EPLMC/blob/main/examples/research-v2.json)

The protocol `reveal` has two events. Event 0 has the expression `?secret.Bell`,
and event 1 has `?~secret.Knock`. A test such as `?secret` checks the facts
at the current world without consuming a signal. Event 0 is available where
the secret is true and replaces the old expectation with `Bell`. Event 1 is
available where the secret is false and replaces the old expectation with
`Knock`.

At the actual world the secret is true and event 0 is installed. The agent
cannot distinguish the two protocol events, so it still considers an
alternative possible in which the secret is false and event 1 was installed.
A subsequent bell rules out that alternative. Three queries in the supplied
model show exactly when the answer changes.

```text
observe[Bell] know[1] secret	False
update[reveal,0] know[1] secret	False
update[reveal,0] observe[Bell] know[1] secret	True
```

More generally, `update[name,id] p` checks `p` after the designated event of
the named protocol is installed. Each possible outcome pairs a world with a
protocol event available there. An agent considers two outcomes
indistinguishable iff it cannot distinguish their worlds and cannot distinguish
their protocol events. Each outcome inherits the facts of its world and takes
its expectation from its protocol event. If the designated event is unavailable
at the actual world, the update formula is vacuously true.

## Further reading

Hans van Ditmarsch, Sujata Ghosh, Rineke Verbrugge, and Yanjing Wang introduce
the logic in *Artificial Intelligence* 208 (2014), pp. 18–40.
[Hidden protocols: Modifying our expectations in an evolving world](https://doi.org/10.1016/j.artint.2013.12.001)

The EPLMC README gives the commands and JSON formats for checking these
examples. [EPLMC quick start](https://github.com/p1naki/EPLMC#quick-start)
