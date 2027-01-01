# p8: can a script in the page close what p7 left open?

Question 2 of the GW discussion paper again: "Can the App fetch every part of a page for the web view, on both platforms, and what will it cost?"  p7 left gaps: on Android the body of a POST and the WebSocket, on iOS the addresses that scripts build and `document.cookie`.  Here the App puts a script, the shim (`phones/isohost/pages/shim.js`), into every frame before the page's own scripts.  It hands `fetch`, `XMLHttpRequest`, `sendBeacon` and form submission to the App with their bodies, and refuses `WebSocket` and `RTCPeerConnection`.  The request, with the checks G1 to G9, is by the UDI session, 2027-01-01, for Dan.

## Steps

1. Android: `phones/isohost/android/build.sh`, install `build/isohost.apk`, `adb shell am start -n app.grassroots.isohost/.Fetch` (`-e only gaps` for one page).  Each page of `pages/pages.json` is loaded *direct*, *shut* and *shim*.  After `ALL DONE` in `adb logcat -s ISOFETCH`, pull `/sdcard/Android/data/app.grassroots.isohost/files`.
2. iPad: `GLP_TEAM=<team> phones/isohost/ios/build.sh`, install, launch `co.bachar.isohost` with `fetch` (and a page's name for one page).  The modes are p7's *direct*, *shut*, *rewrite*, then *shim*: rewrite, with WebSockets blocked by a rule and the shim on.  Wikipedia, the BBC and GitHub also have *shim-src*, which was not asked for: the shim also turns the addresses that scripts give to elements (`src`, `srcset`, `href`, `innerHTML`).
3. Load httpbin's pages on one device at a time: it answers 429 when asked too often from one address.
4. Uninstall the app.

## Record, 2027-01-01, at commit 7d8f0c8ad, on the home Wi-Fi

One full run on each device: two Pixel 10 Pros, Android 16 and 17, WebView 159.0.8154.107; iPad Pro 11-inch (3rd generation), iPadOS 26.5 (23F77).

### G7: the ways around the shim

In *shim* mode, from a page's own script.  "Past" is a connection the App never saw: an echo or an opening with the web view's network shut.

| Taken from | | Android 16 and 17 | iPad |
|---|---|---|---|
| The page itself | `fetch`, `XMLHttpRequest` | To the App, with the body | To the App, with the body |
| | WebSocket, WebRTC | Refused | Refused |
| | **WebTransport** | **Past** | **Past** |
| `about:blank` iframe, at once or after 1 s | `fetch`, `XMLHttpRequest` | The shim is not there: to the App, **without the body** | To the App, with the body |
| | WebSocket, WebRTC | **Past, both** | Refused |
| | WebTransport | **Past** | **Past** |
| `srcdoc` iframe, once loaded | `fetch`, `XMLHttpRequest`, WebSocket, WebRTC | As in the page | As in the page |
| | WebTransport | **Past** | **Past** |
| `srcdoc` iframe, before it loads | WebSocket, WebRTC, WebTransport | **Past, all three** | Nothing got out |
| `blob:` worker | `fetch`, `XMLHttpRequest` | To the App, **without the body** | `https` refused; `grs` to the App, with the body |
| | WebSocket | **Past** | Refused, by the rule |
| | WebRTC | Not there | Not there |
| | WebTransport | **Past** | **Past** |

WebTransport was not in the request.  It opened a session with `echo.webtransport.day` in every mode on both platforms: neither Android's `setBlockNetworkLoads(true)` nor iOS's rules against `http`, `https` and `ws` stop it.

It happens outside the test too: on Android 8 to 11 of the BBC's POSTs came to the App without the shim and without a body, and all but one were refused by their servers.  From which frame or worker they came is UNVERIFIED.

### The other checks

| # | Check | Android 16 and 17 | iPad |
|---|---|---|---|
| G1 | The shim runs first | In the page, an iframe and a `srcdoc` iframe yes; **in an `about:blank` iframe never** | In all of them, `about:blank` at once too |
| G2 | httpbin's form, by `submit()` and by a click | The values are echoed; without the shim they are not | Echoed, as before |
| G2 | A script's POST | `dummy=value` echoed; without the shim, nothing | Echoed |
| G2 | The BBC's POSTs answered 2xx | 7 of 20 before, 19 of 29 and 18 of 26 with the shim; of those the shim carried, 18 of 18 | None made; 7 of 7 in *shim-src* |
| G2 | GitHub's | None made and 0 of 3 before; with the shim 3 of 3 that it carried.  On Android 16 another 3, without the shim, were refused | 2 of 2 |
| G3 | `fetch` and `XMLHttpRequest` to an `https` address built at run time | Worked already | **200**; without the shim they fail |
| G4 | `document.cookie` set and read back | Worked already | **Yes**; without the shim empty.  It costs a synchronous question to the App: 18 for the BBC, 61 in *shim-src* |
| G4 | A cookie set by the server, `cookies/set` | Kept and seen by both, with the shim; lost without it | The same by the server; seen by the page only with the shim |
| G5 | WebSocket | Refused in the page and noted; past the App as in G7 | Refused |
| G6 | WebRTC, direct and shut | host present, srflx **present**: STUN goes past the App with the network shut | The same |
| G6 | WebRTC, with the shim | Refused and noted; srflx present from an `about:blank` iframe | Refused in every frame |
| G8 | Basic sign-in | `authenticated: true`; the App must answer the 401 itself, as the web view does not ask when the App has fetched | The same |
| G8 | Video | Plays, seeks to 3 s and plays on; one request, `Range: bytes=0-` | The same; 194 range requests |
| G8 | Download | The App got it, put it into Downloads, read it back the same | The App got it and put it on the share sheet |
| G8 | A redirect answered by a page | The address is the new one and the relative links are right | The same |

Without the shim, httpbin's sign-in page does not show at all in *shut* mode, on either platform.

### Pages and cost (G9)

Android, 16 / 17.  "Reached the App": of the addresses the direct load asked for.  Times to the load event.

| Page | Reached, shut | Reached, shim | Load: direct, shut, shim | App's processor time: direct, shut, shim | Memory, highest: direct, shut, shim |
|---|---|---|---|---|---|
| Wikipedia | 9 of 10 / 9 of 10 | 10 / 10 | 1.8, 2.2, 1.1 s / 1.6, 2.1, 1.1 s | 3.5, 4.1, 3.8 s / 3.6, 4.2, 4.0 s | 234, 225, 223 MB / 230, 223, 226 MB |
| BBC | 164 of 180 / 165 of 180 | 169 / 178 | 4.1, 3.3 s, not finished in 7 s / 3.8, 3.0, 3.9 s | 4.7, 6.8, 7.8 s / 4.7, 7.1, 7.5 s | 259, 309, 334 MB / 259, 347, 336 MB |
| GitHub | 138 of 142 / 140 of 141 | 141 / 141 | 2.8, 8.1, 4.2 s / 2.0, 5.0, 4.2 s | 3.1, 5.6, 5.0 s / 2.6, 5.0, 4.7 s | 332, 346, 363 MB / 286, 370, 357 MB |

All three look as they do directly, but for the BBC's advertisement.

iPad:

| Page | Reached: rewrite, shim, shim-src | Look, shim | Look, shim-src | Load: direct, shim, shim-src | App's processor time: direct, shim, shim-src |
|---|---|---|---|---|---|
| Wikipedia, 15 asked for | 13, 13, 15 | The article whole; some menus not filled in | All scripts there, the text as long as directly | 3.6, 4.0, 4.0 s | 18, 268, 285 ms |
| BBC, 159 | 71, 72, 114 | **The first screen's pictures blank**, no advertisement | **The same** | 1.2, 1.2, 1.8 s | 7, 284, 650 ms |
| GitHub, 141 | 104, 126, 140 | **Whole, with the commit messages**; people's pictures missing | The same, with most pictures | 4.5, 1.5, 1.3 s | 105, 406, 409 ms |

The App's memory stayed under 43 MB and the extension's under 18 MB.  The BBC fails under the shim because its scripts put `<script>` elements with `https` addresses into the page; the shim as asked for does not touch those.  Why its pictures stay blank in *shim-src* too is not known.

## Answers

**Question 2, Android, with the shim: yes for a page that does not try to get around it, no as a boundary.**  POST bodies now arrive and the pages look and work as they do directly, at up to about 2.2 s more to load and up to about twice the App's processor time; but any page can go past the App through an `about:blank` iframe, a worker or WebTransport.

**Question 2, iOS, with the shim: more of the web, not all of it, and WebTransport alone gets past.**  Scripts' requests and cookies work and GitHub comes out whole, but the BBC is still broken and service workers are still missing; the cost is under 0.7 s of the App's processor time a page.

## What the shim makes the App's own duty

- The browser no longer checks which site may read which.  The App here checks `Access-Control-Allow-Origin`, but asks no preflight.
- The page's own policy on where it may connect (`connect-src`) is not applied to what the shim carries.
- A synchronous `XMLHttpRequest` is left to the web view: on Android its body is lost.

## Not measured

- An iPhone; a real sign-in; streaming video; streamed answers, which the shim gives only when they are complete.
- Closing what is open: a policy header of the App's own (`connect-src`, `worker-src`) on every page it serves may stop the worker's WebSocket and WebTransport.  UNVERIFIED.
- Ways around the shim beyond those of the G7 table.
- The web view's own rendering processes, as in p7.

## Departures from the request

- **AndroidX WebKit was not used.**  It was not on the Mac.  `Shim.java` calls the interface inside the WebView that `WebViewCompat.addDocumentStartJavaScript` and `addWebMessageListener` are wrappers of.
- On the iPad `srcdoc` before it loads made an `RTCPeerConnection`, but it gathered no candidate; the frame is replaced within moments.
- Some of httpbin's answers in G7 were 429.  Which way a request went is read from the App's own list, not from the answer; that bodies arrive is shown by the same calls on other pages of the same run.

## Faults of the test, mended before this run

- The App's rewriting changed an inline script whose checksum GitHub's own policy names, so the web view refused it and GitHub's scripts did not start.  The App now puts the new checksum into the policy, in *shim* and *shim-src*.  The mode *rewrite*, as in p7, still has the fault.
- `collect.js` read `document.cookie` on the web view's own error pages, where that throws.

## Added 2027-01-01, from p9

- The BBC's POSTs that came without the shim are its `blob:` worker's: with workers forbidden there are none.
- A policy header of the App's own does stop WebTransport, and the worker's WebSocket, on both platforms; on Android WebRTC from a blank frame remains.  See `p9-page-policy.md`.
