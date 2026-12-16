# Handoff 2026-12-16: Grassapp on the iPhone with the Pixels; companion claims on iOS, Bluetooth, hotspot LAN, invitations

The previous handoff, `docs/handoff/2026-12-15-phones-companion-ble.md`, still holds for everything it lists and this
file does not change.

## Where

- Repo `/Users/dbachar/git/technion/GLP`, branch `claude/continue-previous-session-rl29ml`, pushed at `9312e11be`.
  This session's records are the commits `79b420fc5`, `ac7b20a7d`, `9e301926f`, `eeda2c795` and `9312e11be`, all in
  `phones/plays/p5-companion.md`.
- The phone builds come from worktree `/Users/dbachar/git/technion/GLP-worktrees/companion-on-main`, branch
  `companion-on-main` at `659554b42`, clean.  The iOS build is `grassapp-ios-659554b42.app`.
- Worktree `/Users/dbachar/git/technion/GLP-worktrees/companion-webrtc-merge` is at `64a765160`.  This session did
  not touch it, and its state is UNVERIFIED here.
- Phones:
  - iPhone 16 Pro "Infinite Power", UDID `00008140-00065D6E0ABB001C`, Grassapp key `4f6d77a5…78636`.
  - P1 `56261FDCH00B50`, key `f3452219…367be`.  Its clock is the Mac's + 1 h.
  - P2 `55281FDCH002QK`, key `cadd0f2e…24127`.  Not on adb at the end.  Its Wi-Fi is on the iPhone's hotspot.
- The iPhone is driven by WebDriverAgent, built into the scratchpad (`wda-src`, `wda-dd`).  The helper is
  `scratchpad/p5/wda.py` (`./w`).  The WDA run ended (exit 65) at the end of this session.

## What changed and why

Only records were added, in `phones/plays/p5-companion.md`; there were no code changes.  Each was posted on
udi-shapiro/Grassroots-Audit#271.
1. **The three companion claims on iOS hold** (`79b420fc5`).  Claim 3: mint 5, a swap with P2, and pay 1 through the
   companion's proposal; a second proposal was left unsent and moved nothing.
2. **iOS refusal notice**: none seen for a refused proposal (comment 7753197095).
3. **iPhone ↔ Pixel over Bluetooth, the p3 steps** (`ac7b20a7d`), all PASS:
   - the iPhone locked, and in the background;
   - each phone's Bluetooth lost;
   - finding: a wrong-order reform loop held the pair up to 2 min 53 s;
   - finding: after about 8 h, a session rejoined by ANNOUNCE without a handshake left the peer unreachable for
     16 min, until a Bluetooth toggle.
4. **Hotspot LAN, Bluetooth off** (`9e301926f`): P2 found the iPhone by mDNS, and waited for the iPhone as the
   deterministic initiator.  The iPhone never dialled in 9 min.
5. **Invitations iPhone ↔ P1** (`eeda2c795`, corrected in `9312e11be`).
   - Recorded first as never shown (finding 7).  That was wrong: on both phones the "invites you to join her in a
     program." card was below the fold on Home, and the check never scrolled.
   - yes on the iPhone completed the join both ways ("Opened" on both Coins logs).  Correction posted as comment
     7765941447.
   - P1's invitation to the iPhone is still unanswered on P1.

## Reproduce

`sed -n '/## iOS: Coins invitations between the iPhone and P1/,$p' phones/plays/p5-companion.md`.

To see an invitation on Android, scroll Home in small steps: `adb -s <serial> shell input swipe 1060 2000 1060 1300 800`.
A big swipe lands inside the notices log, which scrolls on its own.  On the iPhone, use `./w drag 780 450`; `drag`
takes two arguments, the start y and the end y.

## Test state

No suite was run, as there were no code changes.  Phone results are as in "What changed".  Coins were conserved
throughout.

## Open question

Whether the iPhone → P2 invitation of 2026-12-15 ("Coins invitations from the iPhone never arrive", in `79b420fc5`)
was also only below the fold.  It is likely, but UNVERIFIED.  To check it, plug P2 in and scroll its Home.  If it is
the same, withdraw that finding as finding 7 was withdrawn.

Answered on 2026-12-16 at 17:00 UTC: it was the same.  P2's Home holds the iPhone's two invitations below the fold,
unanswered, and the finding is withdrawn in `phones/plays/p5-companion.md` ("Check: the iPhone's invitations to P2
arrived too").

## Do not

- Everything in the 2026-12-15 handoff's "Do not" still holds, except Coins acts on the test phones.  Dan has given
  a standing approval for mint, swap, pay, invite and proposals while testing; see memory
  `test-coins-standing-approval`.
- Never turn off the iPhone's Personal Hotspot "Infinite Power"; P2's Wi-Fi depends on it.
- Before you report that a card or notice is missing on a phone, scroll the whole of Home and Coins.  Do not read
  only the visible screen.
- Never uninstall Grassapp or clear its data on any phone without Dan's approval.  Never press Back in Grassapp on
  Android.
