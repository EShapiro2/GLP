# p7: the App fetches every part of a page for its web view

Two questions of the GW discussion paper.  Question 2: "Can the App fetch every part of a page for the web view, on both platforms, and what will it cost?"  Question 3, the part that can be measured: can the App keep its own and friends' pages in one web view and the web in another, in two processes that cannot reach each other?  The request, with the checks F1 to F9 and S1 to S4, is by the UDI session, 2026-12-31, for Dan.  The app is IsoHost (`phones/isohost/`), of p6.

## Steps

1. Android: `phones/isohost/android/build.sh`, install `build/isohost.apk`, and `adb shell am start -n app.grassroots.isohost/.Fetch`.  It loads each page of `pages/pages.json` twice: *direct*, and *shut*, where `setBlockNetworkLoads(true)` shuts the web view's own network and the App answers in `shouldInterceptRequest`.  After `ALL DONE` in `adb logcat -s ISOFETCH`, pull `/sdcard/Android/data/app.grassroots.isohost/files`: a JSON and a picture of each.
2. iPad: `GLP_TEAM=<team> phones/isohost/ios/build.sh`, install, and `xcrun devicectl device process launch --terminate-existing --device <id> co.bachar.isohost fetch`.  Three modes: *direct*; *shut*, where a `WKContentRuleList` blocks http and https and the page is loaded as `grs://`; and *rewrite*, where the App also turns `https://` into `grs://` in HTML and CSS.  For the App's own page also *shut-ws*, which blocks WebSockets too.  The results are in the app's `Documents`.
3. iPad: the same with `split` in place of `fetch`, for S1, S3 and S4; once `ALL DONE` is on the screen, tap "Tap me" in each view.  With `twice`, S2.
4. Uninstall the app.

## Record, 2026-12-31, at commit cade4716a, on the home Wi-Fi

One run of each page on each device; on the iPad two, the second quoted.

### Android: two Pixel 10 Pros, Android 16 and 17

"Reached the App": of the addresses the direct load asked for, those that the App was asked for in the shut load.  Android 16 / 17.

| Page | Asked for, direct | Reached the App | Look | Load time, direct to shut | Through the App |
|---|---|---|---|---|---|
| Own page | 9 / 9 | 9 / 9 | the same | 0.09 to 0.10 s / 0.10 to 0.05 s | 13 KB |
| example.com | all | all | the same | 0.6 to 0.8 s / 0.4 to 0.8 s | 2 KB |
| Wikipedia | 11 / 11 | 11 / 11 | the same | 1.4 to 1.5 s / 1.7 to 1.7 s | 2.3 MB |
| BBC front page | 233 / 218 | 185 / 172 | the same articles and pictures (74 of 130 loaded in both); another advertisement | 3.7 to 5.4 s / not finished, to 2.8 s | 13.5 MB |
| GitHub repository | 142 / 143 | 142 / 142 | the same | 3.0 to 4.3 s / 3.5 to 5.0 s | 9.9 MB |

The BBC's page asks for other advertising and tracking addresses at every load, so its two lists never agree, and a difference there does not show a request that went past the App.

| # | Check | Result |
|---|---|---|
| F3 | Rewriting | NOT RUN: pages keep their https addresses on Android, and what is missing below (POST bodies, WebSockets) is not a matter of addresses |
| F4 | `fetch()` and `XMLHttpRequest` to an address built at run time | Both reach the App: 200 |
| F5 | POST | **The body does not reach the App.**  The form arrives at httpbin with `Content-Length: 0`, and a script's POST is echoed as `data: ""`.  Of the BBC's 21 POSTs 14 and 13 were refused by their servers, of GitHub's 3 all |
| F6 | Origin, secure context, cookies, storage | As on the web: `https://` origin, secure, cookie and localStorage kept, IndexedDB opened, a service worker registered (its script came through the App) |
| F7 | 301 | The page shows, at the old address: the App followed the redirect, as Android takes no 3xx answer from an app, so the page's relative links then point to the wrong site (example.com's `s.js` was asked of httpbin.org) |
| F7 | 404 | Passed back; the web view shows the same error page as it does directly |
| F8 | WebSocket (`wss://echo.websocket.org`) | **Opens directly, past the App, with the network shut**: `opened, echoed` |
| F9 | Processor time of the App's process | Wikipedia 3.4 to 4.1 s / 3.8 to 4.0 s; BBC 4.4 to 8.6 s / 4.3 to 7.0 s; GitHub 3.2 to 4.8 s / 3.2 to 5.1 s |
| F9 | Memory of the App's process, highest | BBC 252 to 302 MB / 259 to 312 MB; GitHub 300 to 338 MB / 294 to 316 MB |

### iOS: iPad Pro 11-inch (3rd generation), iPadOS 26.5 (23F77)

| Page | Asked for, direct | Served, shut | Served, rewrite | Look, shut | Look, rewrite |
|---|---|---|---|---|---|
| Own page (`grs:`) | all | all | all | whole | whole |
| example.com | all | all | all | the same | the same |
| Wikipedia | 15 | 13 of them | 13 of them | the article whole; the menus that its scripts fill in are missing | the same as shut |
| BBC front page | 159 | none, the document alone | 71 of them | text without styles or pictures | styles, but the pictures of the first screen stay blank |
| GitHub repository | 141 | 1 of them | 104 of them | text without styles | styles and pictures; the file list's commit messages never come |

| | Load time: direct, shut, rewrite | Through the App: shut, rewrite | Processor time of the App: direct, shut, rewrite |
|---|---|---|---|
| Wikipedia | 3.6, 3.8, 3.9 s | 1.5, 1.5 MB | 16, 63, 91 ms |
| BBC | 3.1, 0.4, 1.1 s | 0.6, 4.2 MB | 24, 30, 165 ms |
| GitHub | 4.6, 0.9, 3.2 s | 0.3, 9.4 MB | 20, 29, 439 ms |

The BBC and GitHub load sooner only because much of them never loads.  The extension took another 50 to 145 ms, the App's memory stayed under 32 MB and the extension's under 18 MB.

| # | Check | Result |
|---|---|---|
| F4 | `fetch()` and `XMLHttpRequest` to an `https` address built at run time | **Fail**, with and without rewriting: `TypeError: Load failed`.  To a `grs` address: 200 |
| F5 | POST | The body reaches the App, 72 bytes, and httpbin echoes the values; a script's POST too |
| F6 | Under `grs:` | Secure context true, `crypto.subtle` there, localStorage kept, IndexedDB opened; **`document.cookie` stays empty** after it is set, and **`navigator.serviceWorker` is not there** |
| F7 | 301 | As on Android: followed by the App, the page shown at the old address, relative links wrong |
| F7 | 404 | Passed back; an empty page, as it is directly |
| F8 | WebSocket | **Opens directly, past the App**, when only http and https are blocked; a second rule, `^wss?:`, stops it |

### Question 3, iOS

| # | Result |
|---|---|
| S1 | Two web views at once from two extensions of one app: host pid 7718, own pages 7720, web 7721 |
| S2 | One extension shown twice: **one process**, pid 7675 for both, one container.  Two processes need two extensions |
| S3 | Each refused the other's file and container (`errno 1, Operation not permitted`), keychain item (`-25300`; its group named, `-34018`) and memory (`task_for_pid` 5, `mach_vm_read` 268435459), both ways; each sees only its own cookies.  Each reads all its own by the same probes, but `task_for_pid`, which fails there too |
| S4 | `tap over the channel of own pages: tap trusted=true`, then `tap over the channel of web: tap trusted=true` |

## Answers

**Question 2, Android: nearly.**  The App can fetch every ordinary load, and pages look and work as they do directly; but it does not get the body of a POST, so forms and many scripts fail, and a WebSocket goes past it.  The cost was up to 1.7 s more to load, and up to about twice the App's processor time.

**Question 2, iOS: yes for the App's own pages, not for the web.**  Under its own scheme the App serves its own pages whole, but a web page that builds its addresses in scripts comes out broken even after rewriting, and cookies set by scripts and service workers are lost.

**Question 3, iOS: yes.**  One app can show its own pages and the web in two extensions whose processes were refused each other's files, keychain, memory and cookies.

## Not measured

- An iPhone; sites that need a sign-in; video; downloads; WebRTC, which may also go past the App.
- The web view's own rendering processes: F9 counts the App's process and, on iOS, the extension's.
- Rewriting scripts as well, or injecting a script that replaces `fetch`, `XMLHttpRequest` and form submission, which might recover part of what is lost on either platform.
- Blocking WebSockets on Android.
- A redirect answered by a page that sends the web view on to the new address.

## A fault of the test, mended

In the iPad's first run every script fetch from the `grs` page to another site failed.  The App gave the site the page's origin as `https://` and passed the site's permission back unchanged, so it did not match `grs://`.  The App now changes it back; the second run, quoted here, is with that.

## Added 2027-01-01, from p8

Part of GitHub's breakage on the iPad above was the test's own: the App's rewriting changed an inline script whose checksum GitHub's policy names, and the web view refused it.  With the checksum put right and p8's script in the page, GitHub comes out whole; see `p8-page-shim.md`.
