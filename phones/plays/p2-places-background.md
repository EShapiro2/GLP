# p2-places-background: crossings of a place while the app is in the background

Dan, 2026-12-24: a crossing is reported in the background too, for which the app asks for Android's location "Allow all the time".  GNA's text, "Geofencing", says foreground only until Dan revises it; this play tests the decision.  Android only.

## Setup

The tester's harness (`glp_multiagent/lib/main_tester.dart`) on two phones, location on, precise location allowed while using the app.  A place `home` of 100 m is declared on each.  The device is moved about 1 km, either carried or, over USB, by a simulated position (`cmd location providers add-test-provider`, for `gps`, `network` and `fused`, fed once a second); a simulated run says so.

## Script

1. Both: Declare place.  Alice: Continue, then "Allow all the time", and back.  Bob: Not now.
2. Both: Home; move out; after the crossing's time, reopen.
3. Alice: screen off; move in; wake and reopen.
4. Both, the app open: move out; move in.
5. Both: leave the app and reopen it 8 times, not moving.
6. Both: force-stop the app; reopen it; move out.
7. Both: switch location off, then on, not moving; move out; move in.  Alice again, all of it in the background.
8. Alice: withdraw "Allow all the time"; reopen; Home; move out; reopen.
9. Alice: Remove place; move out.

## Expectations

1. `place_declared(home, 100)`; the app's question once, after it.
2. Alice: `exited`, delivered while the app is in the background, with no `unobservable`.  Bob: `unobservable`, then `observable` on the return, and no crossing.
3. `entered`, delivered with the screen off.
4. `exited`, `entered`, once each.
5. Alice: nothing.  Bob: `unobservable` and `observable` by turns, and no crossing.
6. The question is not asked again; `exited`.
7. `unobservable`, `observable`, `exited`, `entered`, once each.
8. As Bob in 2; the question is not asked again.
9. `place_removed(home)`, `place_closed(home)`, and nothing after.

## Record, 2026-12-24, Pixel Alice (Android 16) and Pixel Bob (Android 17)

Run by Claude for Dan over USB, the movement **simulated**.  The build is a local merge of `main` into `claude/continue-previous-session-rl29ml` with this commit's change.  Read from the harness's screen, and the delivery times from `dumpsys activity broadcasts`.  Steps 1 to 6 and 8 were run before the location switch of step 7 was handled; steps 2 and 7 on the final build, and step 9.

| Step | Verdict | What was read |
|---|---|---|
| 1 | PASS | As expected on both |
| 2 | PASS | Alice: moved at 14:20:04, `exited` delivered at 14:20:05.195, reopened at 14:21:35.  Bob: as expected.  Final build: Bob the same, Alice `entered` |
| 3 | PASS | `entered` delivered at 14:22:10.092, woken at 14:22:35 |
| 4 | PASS | One event for each move, within 2 s |
| 5 | PASS | As expected on both |
| 6 | PASS | As expected on both |
| 7 | **FAIL**, then PASS | First run: nothing told at the switch, and no crossing after it: Play Services drops the geofences when location is switched off.  Handled in the plugin, and run again: as expected on both, and in the background on Alice |
| 8 | PASS | Android ended the app at the withdrawal; after it, as Bob in 2 |
| 9 | PASS | As expected |

Not tested: a real walk; hours in the background, or a phone asleep for long, where Android may tell a crossing minutes late; the app swept away from the recent apps, which ends it, so that a crossing then is lost as before.

## Record, 2026-12-24, a real walk, Pixel Bob (Android 17)

Dan carried the phone; run by Claude for Dan.  The tester's app, built from the same local merge with `72610d9fd`, with precise location and "Allow all the time".  The place `home` was declared outdoors with radius 10.  Times from `dumpsys activity broadcasts`, `dumpsys usagestats` and the log of Google Play Services, read before the app was opened again.

| Time | What happened |
|---|---|
| 18:29:33 | `home` declared, `place_declared(home, 10)` |
| 18:29:39 | Home pressed; the app was not opened again until 19:09 |
| 18:33:29 | `exited` delivered, the app in the background |
| 18:57:28 | `entered` delivered, the app in the background; Dan was back at about 18:57 by their own account |
| 19:09:21 | The app opened: `exited`, `entered`, once each, and no `unobservable` |

**PASS**: steps 2 and 3 for a phone with "Allow all the time", by a real walk.  Not measured: how long after the real crossing `exited` came, and the distance walked.

**The radius is not what was declared.**  Google Play Services registered the place with a radius of 80 m, read from its own report, where the app passed 10 and told `place_declared(home, 10)`.  The program is not told.  Indoors the phone's position was accurate to 100 m, so a place declared there may be centred that far off.

Not tested still: hours in the background; the app swept away from the recent apps.

## iOS, 2026-12-24, simulator only

Dan, 2026-12-24: always on location on iOS too.  `networking/ios/Runner/PlaceGeofencePlugin.swift` asks for "While Using" at the first declaration and for "Always" once a place stands.  Run by Claude for Dan on the iPhone 17e simulator (iOS 26.5), the movement **simulated** (`simctl location`), by a small application around that file and not by the tester's harness.  A place of 100 m, moved about 1 km.

| Case | Verdict | What was read |
|---|---|---|
| Always, in the background: out, in | PASS | `exited` and `entered`, each within 1 s, the application in the background, and never told unobservable |
| Always, open: in, out | PASS | One event for each move |
| Always: left and reopened, not moving | PASS | No crossing |
| While Using, in the background: out; reopened | PASS | Unobservable, then observable on the return, and no crossing |
| While Using, open after that: in, out | FAIL, then PASS | First run: `entered` was not told, since iOS brought no fix to a device that did not move after the return.  The updates are now started afresh at the return |
| Permission withdrawn | PASS | Unobservable |

Not tested: a real iPhone; the tester's harness or the Grassroots App on iOS with this change; the approximate location; the application ended by the system.

## Record, 2026-12-24, a real walk, iPhone 16 Pro (iOS 26.6)

Dan carried the phone; read by Claude.  The tester's app with `f655a725c`, precise location and Always.  The place `home` was declared outdoors with radius 10, where 100 was meant.  Times from the phone's own log, exported after the walk: the calls iOS made to the plugin, and the application's changes between foreground and background.

| Time | What happened |
|---|---|
| 21:43:08 | `home` declared, `place_declared(home, 10)`; unobservable and observable twice, at the two questions for the permission |
| 21:43:46 | The app in the background, until 22:20:51; Dan left at about 21:44 |
| 21:51:56 | iOS reported the exit, the app in the background |
| 21:56 | Dan turned back |
| 22:00:44 | iOS reported the entry, the app in the background |
| 22:20:51 | The app opened |

**PASS** for the crossings in the background: iOS reported one exit and one entry, woke the application for each, and the application was never told unobservable after the permission was given.  The exit came about 8 minutes after Dan left.  How long after the arrival the entry came was not measured.

**FAIL** for "once each".  The harness shows `entered`, `exited` three times over, ending with `exited`, though Dan was at the place.  iOS reported two crossings, and `PlaceGeofencePlugin.swift` has one other source of them: each location update, held against the circle with no regard to its accuracy.  So four of the six are from location updates.  With a radius of 10 m a phone at rest is in and out by the error of its position.  Updates come while the application is open and for some seconds after iOS wakes it.  Which of the six came at which time was not read, the harness showing none.

Not tested: a radius of 100 on the iPhone; the iPhone's app ended by the system.
