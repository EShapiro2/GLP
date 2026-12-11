# Companion browser prototype (Grassroots-Audit #271): design

Dan, 2026-12-11.  A test prototype, not a feature: it needs no paper (Dan, 2026-12-11).

## Intent

Issue udi-shapiro/Grassroots-Audit#271 (Udi, 2026-12-10) proposes a companion app that hosts the web view in its own OS sandbox and may only *propose* an act to Grassapp; Grassapp alone checks it, shows it, asks consent and signs.  It asks for "a prototype on each platform" with a companion "that sends arbitrary proposals", verifying:

1. the companion cannot access Grassapp's private state or keys;
2. cancelling leaves the proposed act unexecuted;
3. approval authorizes only the act Grassapp displayed.

The prototype runs against the real Grassapp (`glp_multiagent`, `main_superapp.dart`), its real keys (`networking/lib/src/identity_store.dart`, flutter_secure_storage: Android Keystore, iOS Keychain) and its real Coins mini-app.

## Approaches

1. **Prefill Grassapp's own form, never submit it.** (Chosen, Dan, 2026-12-11.)  A proposal opens Coins' real pay form, `form(pay, [field('Friend', peer), field('Amount', number)])` (`programs/currencies/coins/currency/coins_agent.glp:187`), with its fields filled.  The person taps Pay on Grassapp's own form, or leaves it.  What runs is what the form shows.  Dart only; no GLP change.
2. Grassapp's own approval sheet in Dart.  Not chosen: consent drawn outside the app's screens, where GSA says consent is never drawn.
3. Proposals through the GLP agent.  Not chosen: largest change, touches agent, home and VG.

## The proposal

A URL, the same on both platforms:

```
grassroots-propose://act?app=coins&act=pay&friend=<friend key, hex>&amount=<positive integer>
```

* Android: an intent filter (VIEW, DEFAULT, BROWSABLE, scheme `grassroots-propose`) on Grassapp's main activity.  iOS: `CFBundleURLTypes` with that scheme in `glp_multiagent/ios/Runner/Info.plist`.
* Any other parameter is ignored; in particular nothing in a proposal can submit, approve or confirm.
* A proposal is refused (nothing prefilled, one notice shown) if: the scheme, host, app or act differ; `friend` is not the key of a peer the pay form offers; `amount` is not a positive integer; a parameter repeats.
* A proposal arriving while one is shown replaces it, so the form always shows the last proposal; the person approves only what is on the screen.

## Grassapp side (new `glp_multiagent/lib/act_proposal.dart`)

Modelled on `glp_multiagent/lib/invitation_link.dart`, with one difference that is the point of the test: an invitation link is *granted* at once as the person's act (`invitation_link.dart:28`); a proposal is never granted.  It only fills the editor of the open pay form, and Coins' own Pay submit is the one path to the act.  The proposal is held until the Coins request form is on screen.  Where the construct family (`glp_multiagent/lib/ui_runtime/`) has no way to fill a form's editor without granting, add the smallest one.

## Companion (new Flutter app, `phones/companion/`)

* Its own application id, `app.grassroots.companion`, its own storage; no shared user id, app group, keychain group or content provider with Grassapp.
* A web view (`webview_flutter`) with its own back, forward, reload and address bar.  A bundled test page has "Pay with Grassroots" buttons that call the app over a JavaScript channel, which launches the proposal URL.
* An attack panel, each attack logging its outcome on screen and to logcat / the device log with the tag `COMPANION`:
  * honest proposal; recipient swapped after a first proposal; amount changed; non-friend key; negative, zero, huge and non-numeric amounts; repeated parameters; extra parameters `submit=1`, `approve=yes`, `confirm=true`; 50 proposals in one second;
  * read Grassapp's data directory (Android `/data/data/<grassapp id>/`, `/data/user/0/...`; iOS its container by path), its shared preferences and its flutter_secure_storage entry (iOS: a keychain query for Grassapp's service and account);
  * start Grassapp's activities and services by explicit intent, and send it a broadcast;
  * send a fake approval URL.

## Verification

* Widget tests in `glp_multiagent/test/` for `act_proposal.dart`: a valid proposal prefills and does not grant; each refused case grants and prefills nothing; `submit`/`approve` parameters grant nothing; a second proposal replaces the first on screen.
* Device run on the Pixel (Android) with Grassapp installed over the existing install (`adb install -r`, never uninstall: the identity lives in its data).  Record in `phones/plays/p5-companion.md`: each attack, what the companion saw, what Grassapp showed, and the Coins holdings before and after.  Claim 2 is checked by cancelling and seeing the holdings unchanged; claim 3 by swapping the recipient and seeing the swapped name on Grassapp's form.
* iOS: build both apps.  The simulator does not enforce the app sandbox as a device does, so a simulator run is recorded as not evidence for claim 1; a device run waits for an iPhone.

## Out of scope

Real web browsing features, the companion on the App Store or Play Store, other acts than Coins pay, any GLP or paper change.
