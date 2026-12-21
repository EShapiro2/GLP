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
