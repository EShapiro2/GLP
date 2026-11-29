# graphs

Social graphs for any sGLP run over a canonical CVA platform extending Friendship, in GLP alone.  Yuval Lande, 2026-11-26.

A run's census draws a graph of a chosen family from its seed, and its persons then build the graph by the platform's own acts, so the platform reaches it by its contract's rules and the log shows each step.  Another seed gives another graph of the family.  The families are five: the grid, which is fixed, and four drawn: Kleinberg's grid, Watts–Strogatz, Barabási–Albert and the expander, in which each person chooses its friends at random from everyone.

Everything is an sGLP program in the term form (`programs/sglp/README.md`, "The term form"), shared by an include of the transformation: a source's item `uses(graphs)`, an item of its list at the top level, is replaced by the items of `library.glp`, and a term `uses(...)` inside an item, or inside a quoted atom, is left as it is: the transformation does it, `transform_uses/4` of `transform/transform.glp`, which `transform.sh --interface` calls with the libraries the source names.  It uses what sGLP's paper defines (Section 3, Definitions "Person Process", "Screen, Seen" and "Simulation Program", and the census; Section 4, "The transformation" and "The run"), and adds to sGLP only that include.

## A run

```bash
bash programs/sglp/graphs/run.sh Friendship programs/sglp/graphs/build_sglp.glp '3 days' 1 ws.log
```

`run.sh <platform> <source> <until> <seed> <log> [<agents>]` transforms the source against the platform's interface (`transform.sh --interface`), runs it with the census's agents (`cva/run.sh ... census ...`) and prints what `friendships.awk` reads from the log:

```
agents 16
friendships 32, shown by one side alone 0
built at 57935.69 s (16.1 h)
friends per agent 2 to 5
proposals 83, proposed again 3, own refused 3
```

`<platform>` is a record under `cascade/` or a directory holding `platform.glp` and `interface.glp`.  `build_sglp.glp` is a source whose persons only build the graph: the library's two profiles, `graph_builder` and `graph_approver`, and a census of each family, of 16 agents; its run declaration names one, and another runs by naming it there.

### The number of agents

A census's one input is the seed (sGLP's paper, Section 3, Definition "Person, Census"), so the number of agents is written in the census, as the size of the family it calls.  `run.sh`'s optional sixth argument, `<agents>`, sets it for one run:

```bash
bash programs/sglp/graphs/run.sh Friendship programs/sglp/graphs/build_sglp.glp '3 days' 1 ws.log 100
```

`<agents>` is N or `RxC`, R rows and C columns.  In each clause of the census the run declaration names, a call of a family whose size is written as a number gets the size given: `graph_ws`, `graph_ba` and `graph_expander` get N, or R × C; `graph_grid` and `graph_kleinberg` get R and C, or for N the square root of N on each side, and an N that is no square is refused.  The run is of a copy, written beside the log as `<log>.source.glp` and kept, so the run can be made again from it; the source is not changed.  `run.sh` prints the census and its size, `census build_ws: 100 agents`, and refuses, before any run, a census that calls no family with its size written as a number.  The family's other parameters (K, B, M, D, Q, X) stay as the source writes them.

## The families

Each is a procedure of the library that a census calls, with its parameters, the role of its persons and the census's seed:

| Procedure | Graph |
|---|---|
| `graph_grid(R, C, Role, Ps)` | the R x C grid: each agent the friend of those beside, above and below it; no draw |
| `graph_kleinberg(R, C, Q, X, Role, S, Ps)` | Kleinberg's small world: the grid, and Q long-range contacts for each agent u, each v drawn with probability proportional to d(u, v)^-X, d the grid's distance; a contact already a friend, or drawn again, adds nothing |
| `graph_ws(N, K, B, Role, S, Ps)` | Watts–Strogatz: a ring, each agent the friend of the K/2 nearest on each side, K even and less than N; each friendship of an agent and the agent j after it moved with probability B to the agent and one drawn uniformly, as networkx's `watts_strogatz_graph` |
| `graph_ba(N, M, Role, S, Ps)` | Barabási–Albert: a star of agent 1 and agents 2..M+1; then each later agent befriends M distinct earlier ones, each drawn with probability proportional to its friends, as networkx's `barabasi_albert_graph` |
| `graph_expander(N, D, Role, S, Ps)` | the expander, a random D-out graph: each agent chooses D distinct friends, each drawn uniformly from all agents but itself and those it has chosen, D at least 3 and less than N; two who chose each other are one friendship, so each agent has at least D friends and about 2D on average |

Parameters outside these bounds give no persons, and the run refuses a census that draws none.  A census of 32 agents on Watts–Strogatz, its role `agent`:

```
decl(my_census(dual('Integer'), 'List'('Person'))),
clause(my_census(var('S'), var('Ps?')), [], [graph_ws(32, 4, 0.1, agent, var('S?'), var('Ps'))]),
run(my_census, [mix(build, agent, [...]), ...], 4, day, 1)
```

Each person is `person(Key, Role, [graph(I, Up, Down)])`: its key `p<I>`, zero-padded to the width of N, as `cva/run.sh` keys a run of N agents; its number I; the friends it proposes to, Up; and those who propose to it, Down.  In the expander, Up are those it chose and Down those who chose it, and of two who chose each other the lower proposes; in the other families, Up are its friends of a higher number and Down those of a lower.

## How the graph is built

1. `establish`, done when the view shows `identity`.
2. `acquaint` each of Up, done at `knows(b)`, needing `identity`.
3. `befriend` each of Up, done at `friend(b)`, needing `knows(b)`.
4. Await `friend(b)` for each of Down, never proposed.

Each friendship is in one person's Up and the other's Down, so no pair proposes twice; the other approves and awaits the friendship, so the person is done only once all its friendships are there.  A person decides from the last view its screen showed (`seen/1`): the first step not done, not in flight and whose needs the view shows, and only while the view shows none of its own proposals in flight, since the platform queues an agent's next attempt invisibly while one is in flight.  An `acquaint` is refused while the other has not established, and is proposed again at the next wake; so a step is proposed again only after a refusal.  The approver says yes to its own attempts and to an acquaintance or a friendship that one of its Down proposes to it, and no to anything else.

## With one's own profiles

An owner's source names the library, `uses(graphs)`, defines a census calling a family, and calls from its profiles:

- `graph_next(P?, L?, Next)`: what the person P does next, from what its screen has shown, `seen(L)`: `pick(Proposal)`, `wait` or `done`;
- `graph_asked(Asking?, P?, YesNo)`: whether an approval question asks of P's own attempt or of a step of the graph;
- `graph_run(Steps?, L?, Next)`: `graph_next` for a list of steps the owner gives, `step(Proposal, Done, Needs)` and `await(Done)`, with the same rules;
- `graph_index(P?, I)`: P's number.

The library defines `Person`, so a source using it defines none.  Its profiles' procedures, `graph_request` and `graph_approval`, are a profile only where the source declares them so, `person(graph_builder), binds('Request', graph_request)` and `person(graph_approver), binds('Approval', graph_approval)`.

## Measured

`build_sglp.glp` over Friendship at GLP `82524f1f6`, 16 agents, three days, seed 1, on an Apple M5; each run about 8 s of wall-clock after a transformation of about 8 s:

| Census | Friendships | Built at | Proposals (again) |
|---|---|---|---|
| 4 x 4 grid | 24 | 19.1 h | 64 (0) |
| Kleinberg's 4 x 4 grid, Q 1, X 2 | 31 | 15.8 h | 78 (0) |
| Watts–Strogatz, K 4, B 0.2 | 32 | 16.1 h | 83 (3) |
| Barabási–Albert, M 2 | 28 | 37.1 h | 74 (2) |
| Expander, D 3 | 44 | 18.5 h | 106 (2) |

A person proposes one step at a time, about an hour apart, and its approver answers within an hour, so building takes about 1 + 4h hours for a person with h friends in Up; agent 1 of Barabási–Albert, the hub, has the most, and in the expander no person has more than D.

## Tests

`bash programs/sglp/graphs/test_graphs.sh`, about a minute: the include and its refusal, and a run of each family, each graph built with the friendships its family gives, reproducible from its seed; the expander connected, no person proposing to more than the D it chose, and refused for D below 3; and runs at a number of agents given, N and `RxC`, with the refusals of `<agents>`.  It is test (xxiii) of `programs/sglp/test_sglp.sh`, Section SGLP of the suite.
