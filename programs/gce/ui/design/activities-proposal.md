Proposal (GSA, the Grassroots App's home): activities, and what waits for the person

**What this is.** A proposal, not a fault. It comes from a UI design study for the Grassroots App, a clickable mockup: https://talmonlab.bgu.ac.il/temp/ui-axes/ . Its home summarises the person's world (people, contracts, activities) and lists first what waits for her; its tabs are People, Contracts and Activities; and it can be drawn in several designs (a chat-app list, a phone home screen with a folder per contract, a feed, one card per screen).

**What the paper says today** (GSA, PDF on GLP's branch `papers` at e1f5db8, Section 5, "A grassroots program instance" and "Activation and joining"):

1. On a phone, an installed program runs as one execution, granted three channels, one of them its user-interface channel.
2. Each invitation adds a conversation, a root channel, to that one execution ("where it runs already the new conversation's root channel goes to that execution").
3. The Grassroots App never inspects what the program draws on its user-interface channel.

**The proposal.**

1. *An activity is a conversation*: one installed program with one friend (or one group). Chess with Dana and chess with Ron are two activities. The home lists activities, and groups them by person or by contract.
2. *Something waits for the person* when, in an activity, a question of hers is open: the program waits for her answer. This is general, read from the contract's questions, with nothing written for a particular contract. Lists put what waits first.

**The gap.** With one user-interface channel per execution, and that channel opaque to the Grassroots App, neither the home nor the interface bridge can tell which question belongs to which conversation. So neither proposal can be met as GSA stands. Three ways, for the paper to choose:

1. A user-interface channel per conversation: the entry template grants one with each root channel (a change to Section 5's template).
2. A declared link from a question to the peer it is about (for instance a Key in the question's type, read by the bridge), with the channel still opaque to the Grassroots App.
3. No change: the bridge counts open questions per program, so the home can show a count per contract, but not per person or per activity.

**It would ripple into** GSA Section 5, `programs/social/graph/core/home.vglp` and `agent.glp`, the bridge in `glp_multiagent/lib/ui_runtime/`, and the UI-layer paper.

Proposed by the GCE project (Nimrod Talmon).
