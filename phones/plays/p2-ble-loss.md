# p2-ble-loss: two friends lose and regain Bluetooth

Dan Bachar, 2026-12-01.  The devices are two Android phones, Alice's and Bob's, already friends from `p1-two-phones-ble.md` or `p1-two-phones-lan.md`.  What must happen is GNA's Sections "Connection and Reachability", "PAN" and "Proximity Underlays", and the Implementation Notes, "Dual-role BLE".
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 1: "It should open Dan Bachar, 2026-12-01"): the play opened "Phones Mac, 2026-12-01." -->

## Functions

`onPeerConnected` and `onPeerDisconnected` on `pan`; `pan.onPeerDiscovered` and `pan.onPeerLost`.

## Network

Wi-Fi off on both phones, so that only Bluetooth carries the play; Bluetooth on.  The reporter keeps each phone's log on the phone, and it is read from there.

## Script

1. Alice: open the app.  Bob: open the app.
2. Bob: turn Bluetooth off.
3. Wait 60 s.  Bob: turn Bluetooth on.
4. Wait 60 s.  Bob: go Home, then close the app (force-stop).
5. Wait 60 s.  Bob: open the app.

## Expectations

1. Within 60 s: both `layer`s declare the other a known peer, recognise it on `pan` by the recognition token under closed trust, and report `onPeerConnected` on `pan`; the pair converges to two GATT legs (Implementation Notes, "Dual-role BLE").
2. On Alice, within 30 s: `onPeerDisconnected` of Bob on `pan` (the GATT links drop), and `pan.onPeerLost` of Bob.  Neither `runtime` reports an error.
3. On both, within 60 s of Bluetooth on: recognised again on `pan`, `onPeerConnected` on `pan`, two GATT legs again.
4. On Alice, within 30 s: `onPeerDisconnected` of Bob on `pan` and `pan.onPeerLost` of Bob.
5. On both, within 60 s of Bob's opening: `onPeerConnected` on `pan`; the friendship intact on both screens.

## Known at writing

- Pixel A (55281FDCH002QK) loses Wi-Fi traffic once the app connects over Bluetooth (EShapiro2/GLP#207); this play keeps Wi-Fi off, and the logs are read from the phones.

## Record, 2026-12-24, Pixel Alice and Pixel Bob

Run by Claude for Dan with the tester's harness in place of the Grassroots App, so the two are known peers and not friends, and step 5's friendship was not read.  The phones, the build and the reading are those of the record of the same day in `p2-networking-acts.md`, with `bfba07c47`.  Wi-Fi off and Bluetooth on, on both.  Bob's clock is about 2 s behind Alice's.

| Step | Verdict | What was read |
|---|---|---|
| 1 | PASS | Opened 01:59:31; recognised on `pan`; session at 01:59:38.575; at 01:59:44 the session holds on two GATT links on each phone |
| 2 | PASS | Bluetooth off 02:00:32; both links disconnected on Alice by 02:00:34.584; `nearby(pan, gone(Bob))` |
| 3 | PASS | Bluetooth on 02:01:32; session at 02:01:38.845; two links again at 02:01:44 |
| 4 | PASS | Bob closed shortly after 02:02:35; one link disconnected on Alice at 02:02:42.220, the other only by the silence check at 02:03:04.364; `nearby(pan, gone(Bob))` |
| 5 | PASS | Bob opened 02:03:36; session at 02:03:42.717; two links |
