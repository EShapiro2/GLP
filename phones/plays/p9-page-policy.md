# p9: does a policy of the App's own stop what gets past the shim?

p8 found that WebTransport gets past the App on both platforms, and on Android also WebSocket and WebRTC, from a blank frame or (WebSocket only) a worker.  Here the App adds a Content Security Policy to the pages it serves, beside whatever policy the page has.  The request, with the checks P1 to P8, is by the UDI session, 2027-01-01, for Dan.

## The modes

| Mode | Policy | Where | Shim |
|---|---|---|---|
| *shut* | None | | No |
| *bare*, *bare-meta* | `connect-src 'none'; worker-src 'none'; webrtc 'block'` | Header on HTML; `<meta>` first in the head | No |
| *connect* | `connect-src 'none'` | Header on HTML | No |
| *shim* | None, as p8 | | Yes |
| *policy*, *meta* | As *bare* | Header on HTML; `<meta>` | Yes |
| *wide* | `connect-src blob: data:; worker-src 'none'; webrtc 'block'`, on iOS also `grs:` in `connect-src` | Header on **every** answer, HTML or not | Yes |

The request asked for *shim*, *policy* and *meta*.  The modes without the shim are there because the shim replaces `WebSocket` and `RTCPeerConnection`, so that under it the policy has nothing to stop.  *wide* is an addition, for the two faults of *policy* found below.

## Steps

1. Build and install as in p8, steps 1 and 2.  Android: `adb shell am start -n app.grassroots.isohost/.Fetch` (`-e only gaps` for one page, `-e p8 1` for p8's modes).  iPad: launch with `fetch`.
2. `gaps`, `ways` and `reopen` run in all eight modes, the other pages of `pages/pages.json` in *shim*, *policy* and *wide*.
3. Uninstall the app.

## Record, 2027-01-01, at commit 5b02230e5, on the home Wi-Fi

One full run on each device: two Pixel 10 Pros, Android 16 and 17, WebView 159.0.8154.107, which agree in every cell; iPad Pro 11-inch (3rd generation), iPadOS 26.5 (23F77).

"Past" is a connection the App never saw: an echo, an opening, or for WebRTC a srflx candidate.  "Shim" is refused by the shim.  "Blocked" is refused by the policy, with the web view's own report of it (`securitypolicyviolation`), except in workers on the iPad and in a few cases on Android, where the refusal came without a report.

### P1: the policy is in force

Yes, on both platforms, as a header and as a tag alike: in *bare* and *bare-meta* a page's own `new WebSocket(...)` is refused and reported.  **WebKit obeys the header on an answer under `grs:`**, so the tag is not needed.

### P2 to P4, Android 16 and 17, with the shim

| Taken from | WebSocket: *shim* → *policy* | WebTransport: *shim* → *policy* | WebRTC: *shim* → *policy* |
|---|---|---|---|
| The page | Shim → shim | Past → **blocked** | Shim → shim |
| `about:blank` frame, at once and after 1 s | Past → **blocked** | Past → **blocked** | Past → **past** |
| `srcdoc` frame, before it loads | Past → **blocked** | Past → **blocked** | Past → **past** |
| `srcdoc` frame, loaded | Shim → shim | Past → **blocked** | Shim → shim |
| `blob:` worker | Past → **no worker** | Past → **no worker** | Not there |

`fetch` and `XMLHttpRequest` from the places without the shim, which in p8 came to the App without their bodies, are now refused as well.

### P2 to P4, iPad, with the shim

| Taken from | WebSocket: *shim* → *policy* | WebTransport: *shim* → *policy* | WebRTC: *shim* → *policy* |
|---|---|---|---|
| The page; `about:blank` frame, at once and after 1 s; `srcdoc` frame, loaded | Shim → shim | Past → **blocked** | Shim → shim |
| `srcdoc` frame, before it loads | Refused by the rule → blocked | No answer → blocked | No candidate in either |
| `blob:` worker | Refused by the rule → no worker | Past → **no worker** | Not there |

*meta* and *wide* gave the same as *policy* in every cell of both tables.

**`webrtc 'block'` does nothing in either web view.**  Without the shim, a srflx candidate is gathered in *bare*, which has it, just as in *connect*, which has not.  Only the shim refuses WebRTC, and on Android it is missing from blank frames.

### P5: workers

`worker-src 'none'` stops the `blob:` worker outright, on both platforms.  It is not needed against a worker's connections: in *connect*, a worker made by the page is under the page's `connect-src`, and its WebSocket and WebTransport are refused.

What it breaks, on Android: the own page's service worker is not registered, and the BBC's one worker does not start.  That worker was p8's open question: in *shim* 8 of the BBC's POSTs, all to one audience-measuring service, came without the shim; in *policy* and *wide* there are none, and no request to that service at all.  GitHub and Wikipedia asked for no worker.  On the iPad no page of the set asked for one.

### P6: the shim under the policy

| | Android | iPad |
|---|---|---|
| POST bodies: a script's, httpbin's form by `submit()` and by a click | Arrive, as in *shim* | Arrive |
| `fetch` and `XMLHttpRequest` to an address built at run time | 200 | 200 |
| `document.cookie` | Works | **Fails in *policy*; works in *wide*** |

On iOS the shim asks for `document.cookie` by a request to `grs:`, which `connect-src 'none'` stops.  Letting `grs:` through costs nothing, since every `grs:` request goes to the App.

### P7: the pages

| Page | Android, *policy* and *wide* against *shim* | iPad |
|---|---|---|
| Own page | The same but for the service worker | The same but for the cookie, in *policy* |
| example.com, httpbin's form, redirect, sign-in, cookies, video, download | The same | The same |
| Wikipedia | The same | The same |
| GitHub | The same; 133 of 133 addresses | The same; `document.cookie` fails in *policy* |
| BBC | Looks the same but for which advertisement came.  Lost: the worker above, and one preload by the advertising script, for which `connect-src` was named | As in *shim*, its pictures blank as in p8; `document.cookie` fails in *policy* |

The load times and the App's processor time differ no more between these modes than between two loads of the same mode.

### P8: ways around the policy

| Way | Does the policy follow? |
|---|---|
| The page replaces itself with `document.open()` and `write()` | Yes, also into a blank frame made afterwards |
| `data:` frame, `javascript:` frame | Yes |
| `blob:` frame, blank frame filled by `document.write()` (added) | Yes |
| **A frame showing an SVG image with a script in it, served by the App** (added) | **No, where the policy is on HTML only**: WebTransport goes past, on both platforms.  **Yes in *wide***, where it is on every answer |

On Android the shim is missing from the `javascript:` frame and the written one, as from a blank frame: WebRTC goes past from those too.

## Answers

**Android, with the shim and the policy on every answer: one thing still gets past the App, WebRTC from a frame where the shim does not run; and little breaks, only workers.**

**iPad, with the shim and the policy on every answer, `grs:` allowed: nothing tried here gets past the App, and the policy breaks nothing in these pages.**

**Added from p10:** on the iPad WebRTC does get past, from a `javascript:` frame that runs its own code; the `javascript:` frame tried here was patched in time.  And on Android a VPN of the App's own stops WebRTC.  See `p10-remaining-gaps.md`.

**For question 2:** on iOS the App can be the boundary for every way tried; what it lacks is pages that work, as p8 found.  On Android it is closed but for WebRTC, so it still cannot be called a boundary.

## What follows for an App that does this

- Put the policy on every answer, not on HTML only.
- On iOS let `connect-src` name `grs:`.
- `connect-src` alone holds a page's own worker; `worker-src 'none'` can perhaps be left out, so that workers live.  A worker served from an address, and a service worker, were not tried under it.

## Not measured

- A way to stop WebRTC in Android's blank frames.
- What a page can make known by lookups and connections alone (`preconnect`, `dns-prefetch`), and ways beyond those of P8.
- Shared workers; a worker inside a worker.
- The policy together with p8's *shim-src*; an iPhone.

## Departures from the request

- The modes without the shim, *wide*, and the `blob:`, written and SVG frames were added.
- "With `webrtc 'block'` and without it" is *bare* against *connect*, which also differ in `worker-src`; that has no part in WebRTC.
