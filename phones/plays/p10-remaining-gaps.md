# p10: what p9 left unmeasured

p9 found that with the shim and the App's own policy on every answer, nothing it tried gets past the App on the iPad, and on Android only WebRTC does.  This play tries to stop that, and tries links, workers, *shim-src* with the policy, and streaming video.  The request, with the sections R, L, W, S and V, is by the UDI session, 2027-01-01, for Dan.

## The modes

Every mode but *shim*, *direct* and *vpn* has p9's *wide* policy on every answer: `connect-src blob: data:` (on iOS also `grs:`), `worker-src 'none'`, `webrtc 'block'`.

| Mode | What it changes |
|---|---|
| *getters* (R1) | The shim, in the parent, patches a frame's window in the getters `contentWindow`, `contentDocument` |
| *observer* (R2) | A `MutationObserver` patches each new frame's window |
| *all* (R1 and R2) | Both, and every method that puts an element in the page, the frames' load events, and shadow roots |
| *frames*, *noframes* (R3) | `frame-src` and `child-src` `'self'`; `'none'` |
| *sandbox* (R3) | `sandbox allow-scripts allow-forms`, so without `allow-same-origin` |
| *vpn*, *vpn-wide* (R5) | A `VpnService` of the App's own, for its package only, drops every packet; *vpn* has neither shim nor policy |
| *workers*, *workers-blob* (W5) | `worker-src 'self'` (iOS also `grs:`); the same and `blob:` |
| *best* (Android) | *all* and *workers-blob* |
| *src* (S, iPad) | p8's *shim-src* and the policy |
| *media* (V, iPad) | `media-src grs: blob:` |

## Steps

1. Build and install as in p8, steps 1 and 2.
2. Android: `adb shell am start -n app.grassroots.isohost/.Fetch -e only levers,gaps -e modes wide,all`; clear the App's data before each mode, since a service worker stored by an earlier mode goes on without the policy.  The two *vpn* modes ask for the VPN once.  iPad: launch with `fetch levers,gaps wide,all`.
3. For L, a listener on a server of ours records the time and port of every packet from the test network.  The App answers for that server itself and sends nothing on, so an arrival went past the App.
4. Uninstall the app; the VPN goes with it.

## Record, 2027-01-01, at commits cec9598fc and eb4075ea4, on the home Wi-Fi

Two Pixel 10 Pros, Android 16 and 17, WebView 159.0.8154.107, which agree but where said; iPad Pro 11-inch (3rd generation), iPadOS 26.5 (23F77).  The iPad's frame levers are at eb4075ea4, all else at cec9598fc.

"Past" is a connection the App never saw; for WebRTC, a srflx candidate.

### R: WebRTC from frames

`levers` takes `RTCPeerConnection` from a frame in 29 ways.

| Way | Android *wide* | *getters* | *observer* | *all*, *best* | *vpn*, *vpn-wide* | iPad *wide* | iPad *all* |
|---|---|---|---|---|---|---|---|
| Blank frame, `contentWindow`, at once | Past | Stopped | Past | Stopped | Stopped | Stopped | Stopped |
| Blank frame, `window[n]` or by name, at once | Past | Past | Past | Stopped | Stopped | Stopped | Stopped |
| Blank frame, after 1 s, by `contentWindow` | Past | Stopped | Stopped | Stopped | Stopped | Stopped | Stopped |
| `srcdoc` frame, before it loads | Past | Past by `window[n]` | Past | Stopped | Stopped | No candidate | Stopped |
| `document.write()` frame | Past | Stopped | Past | Stopped | Stopped | Stopped | Stopped |
| `javascript:` frame running its own code | Past | Past | Stopped | Stopped | Stopped | **Past** | Stopped |
| The same, in a shadow root (2 ways) | Past | Past | Past | Stopped | Stopped | **Past** | Stopped |
| The same, in a **closed shadow root written in the HTML** | Past | Past | Past | **Past** | Stopped | **Past** | **Past** |
| A frame parsed in a document that a `javascript:` frame writes | Past | Past | Past | **Past** | Stopped | Stopped | Stopped |

- **R1 and R2.**  Neither is enough.  A page that takes the frame's window in the same task as `appendChild` beats the observer, always.  Together, with the insertion methods wrapped, they stop 27 of 29 ways on Android.  The pages look and load as in *wide*.
- **R3.**  Blank frames still run scripts under `frame-src 'none'`, and WebRTC goes past from them; the page's frames with an address are refused.  Under *sandbox* the parent cannot reach into a frame, but `javascript:` frames running their own code still go past, and the page loses cookies, `localStorage` and IndexedDB.
- **R4: NOT RUN.**  No setting was found that turns off WebRTC or limits its candidates, in `WebSettings`, `WebSettingsCompat`, `WebViewFeature` or the feature names in the WebView's support library.
- **R5.**  Nothing got past in any of the ways, on either Pixel, with a STUN server given by name or by address: its packets were seen entering the VPN and dropped there.  WebSocket and WebTransport fail too, with no shim and no policy.  The App still fetches pages (own, Wikipedia, GitHub, BBC) and the stream.  What it costs: the person allows a VPN once, and a phone has one VPN at a time, so another VPN app and this one exclude each other.
- **The iPad.**  p9 said that nothing tried gets past there.  Four ways tried here do, all a `javascript:` frame running its own code; *all* leaves one.  p9's `javascript:` frame was patched in time, and so missed this.

Results of the `javascript:` ways can differ from run to run, being a race between the frame's script and the shim.

### L: links

| Link, to the server | Without shim and policy | With both |
|---|---|---|
| `preconnect` | Arrives, all three devices | Nothing arrives |
| `prefetch` | Arrives, both Pixels; WebKit does not fetch it | Nothing arrives; on Android it comes to the App |
| `preload` | No connection of its own seen | Nothing arrives; on Android it comes to the App |
| `dns-prefetch` | NOT RUN, no name server of ours | NOT RUN |

`preload` has no positive control, so it is UNVERIFIED that it would have gone past.  Only ports 80 and 443 reach the server.

### W: workers, under the policy

| Worker | Android, *workers-blob* | iPad, *workers-blob* |
|---|---|---|
| From an address; from a `blob:`; inside either | Live.  `fetch`, WebSocket and WebTransport refused | Live.  WebSocket and WebTransport refused; a `fetch` to `grs:` comes to the App with its body |
| Shared | `SharedWorker` is not there | Live.  WebSocket refused, WebTransport not there, `grs:` `fetch` fails |
| Service | Lives.  `fetch`, WebSocket and WebTransport refused; **a page whose requests it passes on loses them** | Not there |

- Under `worker-src 'none'` none of them starts.  WebRTC is not there in any worker, and the shim runs in none.
- `worker-src` can be loosened: nothing new got past.  A worker from a `blob:` needs `blob:` named.
- Without the policy (*shim*), WebTransport goes past from the dedicated workers on both platforms and from the service worker, and WebSocket on Android.  There a service worker's `fetch` comes to the App, without its body.
- The BBC's worker: no request from it was seen in *best* on either phone, so whether it lives again is UNVERIFIED.
- The App's `deleteAllData` does not remove a stored service worker.  One stored before the policy came goes on without it.

### S: *shim-src* and the policy, iPad

It works as p8's did, and nothing more gets past.  The BBC sends 116 requests to the App, against 74 in *wide*, but **the pictures on its first screen stay blank**.  GitHub shows 24 pictures of 36, against 9.  The other pages are as in *wide*.

### V: streaming video

| | Android, *wide* and *best* | iPad, *wide* |
|---|---|---|
| Natively, `<video src>` with the page's `https:` address | Plays and seeks; the pieces come to the App | Refused; **plays in *src*** |
| Natively, with a `grs:` address | | Plays and seeks; the pieces come to the App |
| hls.js 1.7.5 | Plays and seeks; the pieces come to the App by the shim | The same |
| A list in a `data:` address, pieces at `https:` | | Past the App in *direct*; with the shim it does not play, and nothing reached the server |

hls.js's own `blob:` worker is refused under `worker-src 'none'`; it plays without it.

## Answers

**Android: with the shim, the policy and a VPN of the App's own, nothing tried gets past the App.**  It costs a VPN permission and the phone's one VPN place.  Without the VPN, WebRTC still gets past by two contrived frames.  What breaks: a service worker that passes a page's requests on.

**iPad: with the shim, the policy and the frame levers, one thing still gets past the App, WebRTC from a `javascript:` frame in a closed shadow root.**  p9's answer, "nothing tried here", no longer holds.  What breaks is as in p9, the BBC's pictures among it; workers can live, and streams play.

**For question 2, Dan's comment changes on both platforms.**  On Android the App can be the boundary for every way tried, with a VPN.  On the iPad it is closed but for WebRTC.

## Not measured

- A VPN or content filter of the App's own on iOS, where it needs an entitlement from Apple.
- `dns-prefetch`.  Lookups in general.
- The VPN over mobile data, beside another VPN app, or across a restart; its battery use.
- The iPad's *all* with workers and with streams; an iPhone; a real sign-in.
- Streams with protection (DRM) or live ones.

## Departures from the request

- The App's fetcher goes round the VPN by opening its connections on the Wi-Fi network itself (`Network.openConnection`), not by `protect()` on each socket.
- hls.js is loaded by the page through the App, not bundled.
- *all*, *noframes*, *workers-blob*, *best*, *vpn-wide* and *media* were added; the frame levers were also tried on the iPad.
