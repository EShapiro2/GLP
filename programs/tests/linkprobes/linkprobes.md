# The link probes: what crosses a link, and what does not

Eight programs under `programs/tests/linkprobes/`, run with `:boot`, that fence
in the runtime behaviour which stopped the warm call of the SGSG paper (Section
5.2, item 9 / 17 (c)).  Each is a cold call between isolates, after which one
side writes on a stream the other reads, and the reader assigns a variable that
arrived in an element.  The first six differ in two things only: how many
crossings the reader's end made before it was read, and whether the elements
were written in one reduction or in two.

| Probe | Crossings | Write | Result |
|---|---|---|---|
| `linkprobe9` | one | split: greet, then the probe later | works |
| `runprobe` (with `probeapp`) | one | by a mini-app activated by `run/3` | works |
| `linkprobe7` | two | both elements in one reduction | works |
| `linkprobe10` | two | split: greet, then the probe later | works since 2026-09-08 |
| `linkprobe11` | two | split, the later element ground | works since 2026-09-08 |
| `linkprobe12` | two | split, the stream left open | works since 2026-09-08 |

A crossing is an end sent inside an element of a stream: one crossing is an end
in a network message, two is an end sent on a channel that itself arrived that
way --- which is what the social graph does, the root channel's end travelling
inside a message of the friend channel, whose own end crossed at befriending.

The last three were the evidence for the defect: an end that had arrived two
crossings down delivered the elements written in the reduction that handed it
over, and nothing written into its tail afterwards.  `linkprobe11` showed this
had nothing to do with the writer the element carries, and `linkprobe12` that
it had nothing to do with closing the stream: it was the later write itself.
The warm call sat exactly there --- the mini-app greets on the root channel
when the conversation opens (`open_out`), and puts the probe on the tail one
reduction later (`probe_on`), so its friend saw the greeting and never the
probe.  Reported to IGLP on 2026-09-08 and repaired the same day in
`glp_runtime/lib/runtime/heap_fcp.dart` (then `fireBoundCallbacks`), where the
`global_send` goal watching such a tail was realised as a heap callback and
never fired when the tail became known by the resolution of a variable chain.
Since 2026-12-30 the callback is on the writer that the chain ends at (`onBind`), as a
suspended goal is.
All six now deliver the later element.

| Probe | The channel | Result |
|---|---|---|
| `linkprobe13` | made by a third agent, both ends cross | both greetings pass, through the third agent; no link is held |
| `linkprobe14` | made by one party, one end forwarded | nothing passes on the held link; bob's greeting may reach alice from carol |

`linkprobe13` and `linkprobe14` are a second pair, of three agents each, in which a channel end reaches its holder through a third agent --- the shape of the social graph's introduction.  Neither probe calls `authorise_link/2`.

In `linkprobe13` the third agent, carol, made the channel, so she anchors every link its ends are sent on and exchanged each name with the agent she sent it to: no link is held (IGLP madglp-spec.tex, Held Links), each greeting flows through carol's local pair (IGLP, Lemma "Both Ends Exported"), and alice and bob each see the other's greeting.  Until 2026-10-21 nothing passed, and the probe was taken for a held link doing its work: the runtime sent the greeting `hello(Me?)` with `Me`'s value on a link of its own, which carol forwarded and its holder held; the value is `hello(alice)`, and it goes in one message (the `global_send` callback in `glp_runtime/lib/multiagent/mad_context.dart`; `glp_runtime/test/multiagent/ground_reader_at_reduction_test.dart`).

In `linkprobe14` carol forwards an end bob made, so the link is held at both its ends and nothing passes on it: that is the held link doing its work.  Delivery is unordered, so what alice sees depends on the order (GLP #11 Cowork, 2026-11-03 16:06 UTC, item 3): once bob's greeting has reached carol it is hers to send, as madGLP's Send Reader and Globalize say, and alice sees it from carol where it reached carol before she forwarded the end.  The check holds in every order: carol forwards the end to alice, and no message from bob reaches alice, so what alice sees of bob's came from carol.  Alice's greeting is held at alice, the holder of a forwarded writer, and she shows her person each held link that her runtime reports.  Section MB holds the boot to it by the REPL's `:deliveries`, which prints after the boot the messages delivered between each pair of agents; `glp_runtime/test/multiagent/linkprobe14_order_test.dart` holds an order in which bob's messages to carol are held and then released to it; and `glp_multiagent/test/headless_boot_test.dart` holds the boot over the real layer to it.  The two are kept because the shape is the introduction's.

The suite runs all eight, as block MB5 of Section MB in `test/run_all_tests.sh`.

To run one by hand, from `glp_runtime/` in your worktree:

    :boot ../programs/tests/linkprobes/linkprobe10_boot.glp ../programs/tests/linkprobes/linkprobe10

`runprobe` needs its mini-app's artefact beside it first:

    :artefact ../programs/tests/linkprobes/probeapp ../programs/tests/linkprobes/runprobe
