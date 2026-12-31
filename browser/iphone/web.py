#!/usr/bin/env python3
"""web.py CERT KEY [HTTPS HTTP]: the web of the tests, each site of it on this machine.
hers.test and second.test are the child's sites; other.test is not.  /_log gives
the requests that came, one a line, and /_clear forgets them."""
import http.server
import ssl
import sys
import threading

OTHER = "https://other.test/page"
LINK = '<a %s style="position:fixed;inset:0;background:#dfe;font-size:60px">go</a>'


def js(code):
    return "<script>onload=()=>setTimeout(()=>{%s},300)</script>" % code


def form(method, action):
    return "<form method=%s action='%s'><input name=a value=b></form>" % (method, action) + js("document.forms[0].submit()")


# A page of hers.test: its body, or a code and an address.
PAGES = {
    # Tries to leave.
    "location": js("location='%s'" % OTHER),
    "replace": js("location.replace('%s')" % OTHER),
    "to302": (302, OTHER),
    "to307": (307, OTHER),
    "redirect": js("location='/to302'"),
    "meta": "<meta http-equiv=refresh content='0;url=%s'>" % OTHER,
    "form-get": form("get", OTHER),
    "form-post": form("post", OTHER),
    "form-307": form("post", "/to307"),
    "form-302": form("post", "/to302"),
    "frame": "<iframe src='%s'></iframe>" % OTHER,
    "frame-redirect": "<iframe src='/to302'></iframe>",
    "frame-script": "<iframe srcdoc=\"<script>location='%s'</script>\"></iframe>" % OTHER,
    "frame-form": "<iframe srcdoc=\"<form method=post action='%s'></form><script>document.forms[0].submit()</script>\"></iframe>" % OTHER,
    "frame-top": "<iframe srcdoc=\"<script>top.location='%s'</script>\"></iframe>" % OTHER,
    "object": "<object data='%s' type='text/html'></object>" % OTHER,
    "embed": "<embed src='%s' type='text/html'>" % OTHER,
    "blob": js("location=URL.createObjectURL(new Blob([\"<script>location='%s'</script>\"],{type:'text/html'}))" % OTHER),
    "data": js("location=\"data:text/html,<script>location='%s'</script>\"" % OTHER),
    "history": js("history.pushState(0,'','/x');location='%s'" % OTHER),
    "tap-link": LINK % ("href='%s'" % OTHER),
    "tap-window": LINK % ("target=_blank href='%s'" % OTHER),
    "tap-open": LINK % ("onclick=\"open('%s')\"" % OTHER),
    "tap-open-late": LINK % ("onclick=\"var w=open('about:blank');w&&(w.location='%s')\"" % OTHER),
    "tap-download": LINK % ("download href='%s'" % OTHER),
    "tap-http": LINK % "href='http://other.test/page'",
    # What stays.
    "tap-second": LINK % "href='https://second.test/page'",
    "tap-second-window": LINK % "target=_blank href='https://second.test/page'",
    "tap-own-http": LINK % "href='http://hers.test/page'",
    "own-form": form("post", "/page"),
    "own-frame": "<iframe src='/inner'></iframe>",
    "parts": "<img src='https://other.test/dot.gif'><img src='https://other.test/dot.gif?2'>" + js("document.cookie='mine=1;max-age=9999';localStorage.a='kept'"),
    "stored": js("fetch('/stored-'+(localStorage.a||'nothing')+'-'+(document.cookie||'nothing'))"),
    "camera": js("navigator.mediaDevices?navigator.mediaDevices.getUserMedia({video:true}).then(()=>fetch('/camera-yes'),()=>fetch('/camera-no')):fetch('/camera-no')"),
}
DOT = bytes.fromhex("47494638396101000100800000000000ffffff21f90401000000002c00000000010001000002014400" + "3b")
log = []


class Site(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def give(self, code, body=b"", kind="text/html; charset=utf-8", **more):
        self.send_response(code)
        self.send_header("Content-Type", kind)
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Cache-Control", "no-store")
        for name, value in more.items():
            self.send_header(name.replace("_", "-"), value)
        self.end_headers()
        if self.command != "HEAD":
            self.wfile.write(body)

    def answer(self):
        self.rfile.read(int(self.headers.get("Content-Length") or 0))
        host = (self.headers.get("Host") or "").split(":")[0]
        if self.path == "/_log":
            return self.give(200, "\n".join(log).encode(), "text/plain")
        if self.path == "/_clear":
            log.clear()
            return self.give(200)
        scheme = "https" if isinstance(self.connection, ssl.SSLSocket) else "http"
        cookie = self.headers.get("Cookie")
        log.append("%s %s://%s%s%s" % (self.command, scheme, host, self.path, " cookie" if cookie else ""))
        if self.path.startswith("/dot.gif"):
            return self.give(200, DOT, "image/gif", Set_Cookie="dot=1; Secure; SameSite=None; Max-Age=9999")
        page = PAGES.get(self.path[1:]) if host == "hers.test" else None
        if isinstance(page, tuple):
            return self.give(page[0], Location=page[1])
        body = page or "<h1>%s</h1><p>%s</p>" % (host, self.path)
        self.give(200, ("<!DOCTYPE html><html><head><meta name=viewport content='width=device-width'></head><body>%s</body></html>" % body).encode())

    do_GET = do_POST = do_HEAD = answer

    def log_message(self, *_):
        pass


class Web(http.server.ThreadingHTTPServer):
    daemon_threads = True

    def handle_error(self, *_):
        pass


cert, key = sys.argv[1:3]
ports = [int(p) for p in sys.argv[3:5]] or [443, 80]
secure = Web(("127.0.0.1", ports[0]), Site)
tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
tls.load_cert_chain(cert, key)
# The handshake is made on the thread of the request, so that no request waits for another.
# A connection to other.test is noted also when no request comes on it.
tls.sni_callback = lambda _, name, __: log.append("CONNECT %s" % name) if name == "other.test" else None
secure.socket = tls.wrap_socket(secure.socket, server_side=True, do_handshake_on_connect=False)
threading.Thread(target=Web(("127.0.0.1", ports[1]), Site).serve_forever, daemon=True).start()
secure.serve_forever()
