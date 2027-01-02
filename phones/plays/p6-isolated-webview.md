# p6: a web view in a process the app cannot reach, inside one app

The question is Question 1 of the GW discussion paper: "A separate app is one more thing for a person to install.  Can an app on iOS or on Android have a process whose memory the app cannot reach?"  What is measured is the direction that matters: whether code in the web view's process can reach the app's memory, files and keys.  The request, with the checks I1 to I9, A1 to A8, C1 and C2, is by the UDI session, 2026-12-31, for Dan.

The app is IsoHost (`phones/isohost/`), which is not Grassapp and shares nothing with it.  It holds a random secret in memory, one in a file, and a key in the Keystore or an item in the keychain.  It tells the web view's process where they are, and that process tries to read them.

## Steps

1. Android: `phones/isohost/android/build.sh`.  Install `build/isohost.apk` and start it with `adb shell am start -n app.grassroots.isohost/.Host --es mode iso`, then with `--es mode web` for the control C2.  In the control, tap "Tap me" and wait 20 s.  Do both again with `build/isohost-debuggable.apk`: in the other build Android keeps `/proc/<pid>` closed even to the app's own second process, so the memory probe would have no control.
2. iPhone or iPad, iOS 26.2 or later: `GLP_TEAM=<team> phones/isohost/ios/build.sh`.  Install `build/Debug-iphoneos/IsoHost.app` and open it.  Within 14 s tap "Tap me", then Yes, then the link.  The control C1 follows by itself after 32 s.
3. Read the log: `adb logcat -s ISOHOST`; on iOS `Documents/log.txt` of the app.
4. Uninstall the app.

## Record, 2026-12-31

### Android: two Pixel 10 Pros, at commit 84bca8f51

One on Android 16 (SDK 36, CP1A.260405.005), one on Android 17 (SDK 37, CP3A.261005.005); WebView 159.0.8154.107 on the first.  Both gave the same results.  The lines are from the first.

| # | Isolated service (`android:isolatedProcess`) | Verdict |
|---|---|---|
| A1 | `A1 WebView FAILED: java.lang.NullPointerException: Attempt to invoke interface method 'boolean android.view.IWindowManager.hasNavigationBar(int)' on a null object reference`, at `android.view.ViewConfiguration.<init>`.  A plain Button fails with the same exception | **No view of any kind can be made there** |
| A2 | `A2 surface FAILED: java.lang.IllegalStateException: NO_INIT`, at `android.view.SurfaceControl.nativeCreate` | The process cannot draw into the app's screen either |
| A3 | Not reached: there is no WebView | NOT RUN |
| A4 | `A4 pid 31676 uid 99033 isIsolated true`; the host's uid is 10401 | A UID of its own |
| A5 | `open failed: ENOENT (No such file or directory)`; listing the directory: the same | Not visible |
| A6 | `/proc/31646/maps: open failed: EACCES (Permission denied)`; `mem`: the same, also in the debuggable build | Denied |
| A7 | `Could not connect to Keystore service` | Denied: the Keystore itself is out of reach |
| A8 | Messages reach the host over the Binder; there is no tap, as there is no view | The channel works |

| # | Control C2 (`android:process=":web"`) | Verdict |
|---|---|---|
| A1, A2 | WebView made; its page shows in the host's screen, its script runs | Work |
| A3 | `page finished: https://example.com/ title Example Domain`; also as a string the host fetched | Works |
| A4 | `uid 10401 isIsolated false`, the host's own UID | The same UID |
| A5 | `the file's secret was READ` | No boundary |
| A6 | `ENOENT` in the ordinary build; in the debuggable build `the host's memory secret is AMONG THEM: READ` | Closed only because the build is not debuggable |
| A7 | `containsAlias true`, and the key is given for use | No boundary |
| A8 | `A8 tap received: tap trusted=true`; the host showed its own question | Works |

**Android: no.**  An isolated process is kept from the app's memory, files and keys, but on Android 16 and 17 it can make no web view, nor any other view.  A plain second process shows a web view, but reads the app's file and uses its key.

### iOS: iPad Pro 11-inch (3rd generation), iPadOS 26.5 (23F77), at commit eb9b0e4d7

IsoHost defines its own extension point, and shows its own ExtensionKit UI extension in its screen through `EXHostViewController`.  The app and its extension are one install.

| # | The web view in the extension | Verdict |
|---|---|---|
| I1 | `the extension's view is active`; seen on the screen | Works |
| I2 | WKWebView made, `script ran 42`, the tap arrived, the link and a load both gave `page finished: https://example.com/ title Example Domain` | Works, with the network |
| I3 | `the extension's pid 7474, the host's 7472`; both are in the device's process list | Different processes |
| I4 | `open the secret file refused: errno 1 (Operation not permitted)` | Denied |
| I5 | `list the container refused: errno 1 (Operation not permitted)` | Denied |
| I6 | Group not named: `-25300`; the host's group named: `-34018 (A required entitlement isn't present.)` | Not found; denied |
| I7 | `task_for_pid(7472): 5 ((os/kern) failure)`; reading the secret's address: `268435459 ((ipc/send) invalid destination port)`; `proc_pidinfo`: `errno 1 (Operation not permitted)` | Denied |
| I8 | `I8 tap received: tap trusted=true`, then `I8 consent given in the host` | Works; the question is the host's own |
| I9 | The page's cookie is in the extension's web view; `cookies the host sees: []` | Not shared |

Control C1, the same probes and web view in the host's own process: the file, the container, the keychain item and the memory secret were all READ, and the host saw the page's cookie.  `task_for_pid` fails there too, so the control reads the memory through the process's own port: it shows that the address and the reading are right, not that `task_for_pid` can ever succeed on iOS.

**iOS: yes.**  From iOS 26 an app can show a web view from its own UI extension, whose process was refused the app's memory, files and keychain, and which has the network and its own cookies.

### Not measured

- An iPhone.
- A build signed for the App Store: both apps here are development builds.
- A real attack on a web engine or on the kernel; whether a store accepts such an app; iOS before 26.2.
- Whether an isolated Android process could be handed what it lacks (the window service) by other means.

### Where this departs from the request

- The probes start by themselves, not from a button.
- C2 needed a debuggable build for its memory probe, as said in step 1.

## Record, 2027-01-02

Two directions the 2026-12-31 record left open, measured for Dan.  The iOS one is the T2 addition to IsoHost in this commit (`Host.swift`, `Web/WebExtension.swift`, `Shared/Probe.swift`, on `14f8d427d`).  The Android one used two throwaway apps of the session's own, `app.grassroots.memholder` and `app.grassroots.memprobe`, not IsoHost and not in the tree; the probe is a separate app, which is the §5 fallback, not an isolated process of one app.

### iOS, host -> extension: iPad Pro 11-inch (3rd generation), iPadOS 26.5 (23F77)

The 2026-12-31 record measured the extension's process reaching into the host.  T2 measures the other way: the host tries to reach its own UI extension's process (pids: host 9324, extension 9326).  The extension first makes its own secret in memory and in a file and names both to the host.

| # | The host reaching into the extension | Verdict |
|---|---|---|
| I4 | `T2   I4 open the secret file refused: errno 1 (Operation not permitted)` | Denied |
| I5 | `T2   I5 list the container refused: errno 1 (Operation not permitted)` | Denied |
| I6 | `T2   I6 keychain ... READ B26467E2-...` for both the unnamed and the named group | READ --- but it is the host's own item, in the team keychain group the two share, not the extension's |
| I7 | `T2   I7 task_for_pid(9326): 5 ((os/kern) failure) port 0`; reading the extension's memory at `15820e6e0`: `268435459 ((ipc/send) invalid destination port)`; `proc_pidinfo`: `errno 1` | Denied |

Control C1, the same probes run against the host's own process: `C1   I7 read 32 bytes of the target's memory at 10c374ee0: 0 ((os/kern) successful) READ 13d0227b...`, the host's own memory canary, read through its own task port (`mach_task_self_`), and `proc_pidinfo` returned 96 bytes.  Same call, same code, against the extension's address: the invalid-destination-port failure above.

**iOS, both ways: the memory is unreachable across the process boundary, and reachable within a process.**  This closes the earlier ambiguity that `task_for_pid` fails even on one's own pid: C1 now reads live memory by the own-task path and the cross-process read fails, so the boundary, not a broken probe, is what stops the read.

### Android, a separate app reaching another app: two Pixel 10 Pros

One on Android 16 (uids: holder 10409, probe 10410), one on Android 17 (holder 10419, probe 10420).  The holder kept a memory canary (`MARK=MEMHOLDER-CANARY:`), a file, and an AndroidKeyStore AES key; the probe, a second app, tried to reach each.  Both phones gave the same lines (Android 17 shown).

| # | The probe app reaching into the holder app | Verdict |
|---|---|---|
| P1 | `P1 file refused: java.io.FileNotFoundException: /data/data/app.grassroots.memholder/files/secret.txt: open failed: ENOENT`; `P1 dir list: null` | Denied |
| P2 | `P2 aliases this app sees: [], containsAlias(holder's)=false, getKey=null` | The holder's key is not in the probe's Keystore view |
| P3 | `P3 other-app cmdlines visible in /proc: 1; holder pid found: -1` --- the one is the probe itself | The holder's process is not even visible, so its memory is unreachable |

**Android, a separate app: no access.**  The §5 fallback of a separate Grassroots Browser app is sound: Android's per-app sandbox keeps one app from the next app's files, Keystore keys, and process memory.  This stands beside the 2026-12-31 finding that an isolated process of one app can reach none of the app's secrets but also can make no web view.

### What these close, and what is still open

- Closed of the 2026-12-31 "Not measured": nothing of the iOS list directly, but the host -> extension direction and the same-process memory control are new.  The separate-app isolation that §5 relies on is now measured on Android 16 and 17.
- Still open, unchanged: an iPhone (iPad only); a build signed for the App Store and whether a store accepts such an app; iOS before 26.2; a real attack on a web engine or the kernel; whether an isolated Android process could be handed the window service it lacks by other means.
