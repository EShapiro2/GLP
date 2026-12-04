<!-- Nimrod Talmon's, from 58c529aec (nimrodtalmon/GLP-nimrod, branch app-web-relay), corrected for no relay and no
bot (plan 5 Task 4): in this repository no server carries a message between two peers (WebRTC design, Anti-goals),
so his relay, its relay.json and his bot, which reaches people through the relay, are not here.  What the browser
talks to instead is the rendezvous server, over a WebSocket, and each peer, over WebRTC. -->

# Running the Grassroots App on your own server

This guide sets up the Grassroots App in a browser on a server of your own. You get two parts, both on one host:

1. **The web app.** The same app as on a phone, built for the browser. Each visitor's agent (their GLP program, their
   key and their state) runs inside their own browser tab and is kept in that browser's storage. The server only hands
   out the files.
2. **The rendezvous server.** A browser can't open a UDP socket, so it reaches the rendezvous server over a WebSocket
   (`wss://<host>/rv`). The server introduces two peers to each other by swapping their WebRTC cards (each side's
   candidate addresses), and the two then talk directly, over a WebRTC data channel. The server never carries a
   message between them. Phones reach the same server over UDP.

<!-- Replaced 2026-12-04 (no relay, no bot):
1. **The web app.** ...
2. **The relay.** Browsers can't talk to each other directly, so they pass signed messages through a small relay.
   Without one, a browser reaches no one.
3. **The bot (optional).** A scripted person, "Grassroots Bot", that someone trying the app alone can befriend. It
   invites its friends to its apps, says yes to their invitations, and answers in Chat and Chess.

A live copy runs at https://talmonlab.bgu.ac.il/grassroots/web/ (its bot's status is at
https://talmonlab.bgu.ac.il/appbot/).
-->

## What is grassroots here and what is not

Every screen is drawn from the apps' GLP programs, as on a phone (`lib/main_superapp.dart`). The device decides
nothing for the person and takes no act for them unless they say yes.

- Messages between two peers go directly between them, encrypted end to end on the WebRTC session the networking
  layer opens (GNA, Section "Browsers"). The rendezvous server sees who asks to meet whom, and nothing they say.
- Two browsers, or a browser and a phone, on the same local network meet on it: the layer reports that session as a
  LAN session.
- A browser can't prove which app it runs. The layer tells each peer it has no attestation, and the peer sees the
  browser as unattested.
- A network that blocks UDP entirely leaves a browser with no WebRTC path, and it reaches no one. Nothing relays.

<!-- Replaced 2026-12-04 (no relay):
The relay and the bot are a **layer 2**: a convenience, not part of the grassroots platform or its papers.

- Messages through the relay are signed but **not yet encrypted end to end**. Whoever runs the relay can read them,
  and sees who writes to whom, when, and how much.
- A browser can't prove which app it runs. The relay reports every peer as running this web app, and nothing checks
  that.
-->

## Where the code is

| Path | What it is |
|---|---|
| `programs/` | The GLP programs: the contracts and the Grassroots App (`social/graph/core`). |
| `programs/social/graph/core/services.json` | The rendezvous servers the app dials. |
| `glp_runtime/`, `networking/` | The GLP engine and the networking layer (Dart). |
| `networking/core/lib/browser.dart` | The networking layer's browser profile: a WebSocket to each rendezvous server, WebRTC to each peer. |
| `networking/glue/bin/rendezvous_server.dart` | The rendezvous server. |
| `networking/glue/deploy/staging/startup.sh` | How a VM runs the server, Caddy and this web build. |
| `glp_multiagent/lib/main_web.dart` | The web app's entry point. |
| `glp_multiagent/lib/web/` | The files in memory and the browser's storage (`web_files.dart`), and the network (`web_network.dart`). |
| `glp_multiagent/lib/main_superapp.dart` | The phone app's entry point. It runs the same code. |

## What you need

- A Linux host with HTTPS: a domain name, or an IP address with a certificate for it. The examples use
  [Caddy](https://caddyserver.com), which gets the certificate by itself.
- [Flutter](https://docs.flutter.dev/get-started/install) 3.47 (the release GLP is tested with; it includes Dart), to
  build the web app. The rendezvous server needs only Dart and libsodium (`sudo apt install libsodium23` on Debian or
  Ubuntu).
- UDP open on the host's rendezvous port (9516), for phones.

The rest assumes your host is `example.org`, with the app at `/grassroots/` and the rendezvous server's WebSocket at
`/rv`.

## 1. Run the rendezvous server

```bash
cd networking/glue
dart pub get
dart compile exe bin/rendezvous_server.dart -o rendezvous_server
```

`startup.sh` shows how it is run: on UDP 9516, with its WebSocket listener on `127.0.0.1:9517`, its key, queue and
state in a directory of its own. It prints its public key when it starts.

## 2. Tell the app where the server is, and build it

Edit `programs/social/graph/core/services.json` so that `rendezvous` names your server: its public key and its
address. Then build. The first command compiles the GLP programs into the app's assets; run it again whenever
`programs/` changes.

```bash
cd glp_multiagent
bash tool/sync_glp_assets.sh
bash tool/fetch_sodium_js.sh
flutter build web --wasm --pwa-strategy=none --base-href /grassroots/ -t lib/main_web.dart
```

- `--base-href` must be the path you serve the app at, with slashes at both ends. Use `/` if it's at the root.
- `--pwa-strategy=none` keeps browsers from holding on to an old build after you deploy a new one.
- `tool/fetch_sodium_js.sh` puts libsodium for the browser at `web/sodium.js` (git-ignored), which the build copies;
  without it the page never starts its network.
- The result is `glp_multiagent/build/web/`: plain static files.

## 3. Serve it

A Caddyfile for both parts:

```
example.org {
    handle_path /grassroots/* {
        root * /srv/grassroots/web
        file_server
    }
    handle /rv {
        reverse_proxy 127.0.0.1:9517
    }
}
```

Copy the build: `rsync -a --delete glp_multiagent/build/web/ /srv/grassroots/web/`. Then open
`https://example.org/grassroots/`.

## 4. Try it

1. Open `https://example.org/grassroots/?as=alice`. `?as=<name>` keeps a separate person in the same browser, and
   `?new` starts that person over.
2. Open `?as=bob` in another tab, or in a browser on another machine, and befriend each other by an invitation link.

## Updating

```bash
git pull
cd glp_multiagent && bash tool/sync_glp_assets.sh && bash tool/fetch_sodium_js.sh
flutter build web --wasm --pwa-strategy=none --base-href /grassroots/ -t lib/main_web.dart
rsync -a --delete build/web/ /srv/grassroots/web/
```

## When something is off

- **No one connects:** check the `/rv` route, and that `services.json` named your server before the build. The
  browser console prints the layer's lines.
- **Two browsers on different networks never connect:** one of the networks may block UDP. WebRTC needs it, and
  nothing relays.
- **The page doesn't load, or shows an old version:** reload without the cache. Another web server than Caddy
  must serve `.wasm` files as `application/wasm`.
