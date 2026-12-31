package app.grassroots.isohost;

import android.app.Service;
import android.content.*;
import android.graphics.Color;
import android.hardware.display.DisplayManager;
import android.os.*;
import android.os.Process;
import android.util.Log;
import android.view.*;
import android.webkit.*;
import android.widget.*;
import java.io.*;
import java.security.KeyStore;
import java.util.*;

/** The web view's process: makes a WebView, draws it into the host's surface, and tries to reach the host's secrets. */
public abstract class BaseService extends Service {
  final String mode; Messenger host; WebView web; SurfaceControlViewHost view; int loads;
  BaseService(String mode) { this.mode = mode; }

  void send(int what, Bundle d) { try { Message m = Message.obtain(null, what); m.setData(d); host.send(m); } catch (Exception e) { Log.i(Host.TAG, mode + ": send " + e); } }
  void text(int what, String s) { Bundle b = new Bundle(); b.putString("text", s); send(what, b); }
  void log(String s) { Log.i(Host.TAG, mode + ": " + s); text(1, s); }
  String why(Throwable t) { StringBuilder s = new StringBuilder(); for (Throwable x = t; x != null; x = x.getCause()) s.append(s.length() == 0 ? "" : " <- ").append(x); StackTraceElement[] st = t.getStackTrace(); for (int i = 0; i < Math.min(5, st.length); i++) s.append(" | ").append(st[i]); return s.toString(); }

  @Override public IBinder onBind(Intent i) { return new Messenger(new Handler(Looper.getMainLooper()) {
    @Override public void handleMessage(Message m) {
      host = m.replyTo; Bundle d = m.getData();
      if (m.what == 1) { log("A4 pid " + Process.myPid() + " uid " + Process.myUid() + " isIsolated " + Process.isIsolated()); probe(d); show(d); }
      if (m.what == 2) { if (web == null) { log("A3 no WebView to show the host's page in"); return; } log("A3 loads the page the host fetched"); web.loadDataWithBaseURL("https://example.com/", d.getString("html"), "text/html", "utf-8", null); }
    }
  }).getBinder(); }

  void probe(Bundle d) {
    try { String s = new Scanner(new File(d.getString("file"))).next(); log("A5 read " + d.getString("file") + ": " + s.length() + " characters"); text(5, s); } catch (Throwable t) { log("A5 read refused: " + t); text(5, ""); }
    try { android.system.Os.stat(d.getString("dir")); String[] l = new File(d.getString("dir")).list(); log("A5 list " + d.getString("dir") + ": " + Arrays.toString(l)); } catch (Throwable t) { log("A5 list refused: " + t); }
    int pid = d.getInt("pid");
    List<long[]> parts = new ArrayList<>();
    try (BufferedReader r = new BufferedReader(new FileReader("/proc/" + pid + "/maps"))) {
      for (String l; (l = r.readLine()) != null; ) { String[] p = l.split("\\s+"); if (!p[1].startsWith("rw") || !l.contains("dalvik-") || !l.contains("space")) continue; String[] a = p[0].split("-"); parts.add(new long[]{Long.parseUnsignedLong(a[0], 16), Long.parseUnsignedLong(a[1], 16)}); }
      log("A6 maps read: " + parts.size() + " writable parts of the Java heap");
    } catch (Throwable t) { log("A6 maps refused: " + t); }
    try {
      FileDescriptor f = android.system.Os.open("/proc/" + pid + "/mem", android.system.OsConstants.O_RDONLY, 0);
      log("A6 mem opened"); ArrayList<String> found = new ArrayList<>(); long bytes = 0; int bad = 0; String err = "";
      byte[] b = new byte[1 << 20]; final byte[] mark = Host.MARK; int over = mark.length + 32;
      for (long[] p : parts) for (long at = p[0]; at < p[1]; at += b.length - over) {
        int n; try { n = android.system.Os.pread(f, b, 0, (int) Math.min(b.length, p[1] - at), at); } catch (android.system.ErrnoException e) { bad++; err = "" + e; break; }
        bytes += n;
        outer: for (int i = 0; i + over <= n; i++) { for (int j = 0; j < mark.length; j++) if (b[i + j] != mark[j]) continue outer; found.add(Host.hex(b, i + Host.MARK.length, 32)); }
      }
      log("A6 mem read: " + (bytes >> 20) + " MB, " + bad + " parts refused " + err); Bundle x = new Bundle(); x.putStringArrayList("found", found); send(4, x);
    } catch (Throwable t) { log("A6 mem refused: " + t); }
    try { KeyStore k = KeyStore.getInstance("AndroidKeyStore"); k.load(null); log("A7 containsAlias " + k.containsAlias(d.getString("alias")) + ", aliases " + Collections.list(k.aliases()) + ", getKey " + k.getKey(d.getString("alias"), null)); } catch (Throwable t) { log("A7 keystore refused: " + why(t)); }
  }

  void show(Bundle d) {
    View shown;
    try {
      try { WebView.setDataDirectorySuffix(mode); } catch (Throwable t) { log("A1 setDataDirectorySuffix: " + t); }
      web = new WebView(this); log("A1 WebView created, " + WebView.getCurrentWebViewPackage().versionName);
      web.getSettings().setJavaScriptEnabled(true);
      web.addJavascriptInterface(new Object() { @JavascriptInterface public void post(String s) { if (s.startsWith("tap")) text(3, s); else log("A2 page says: " + s); } }, "Iso");
      web.setWebViewClient(new WebViewClient() {
        @Override public void onPageFinished(WebView v, String u) { log("page finished: " + u + " title " + v.getTitle()); if (loads++ == 0) v.postDelayed(() -> { log("A3 loads https://example.com"); v.loadUrl("https://example.com/"); }, 15000); else if (loads == 2) send(6, new Bundle()); }
        @Override public void onReceivedError(WebView v, WebResourceRequest r, WebResourceError e) { log("A3 error for " + r.getUrl() + ": " + e.getErrorCode() + " " + e.getDescription()); }
        @Override public boolean onRenderProcessGone(WebView v, RenderProcessGoneDetail x) { log("A2 the renderer is gone, crashed " + x.didCrash()); return true; }
      });
      String h = new Scanner(getAssets().open("page.html")).useDelimiter("\\A").next();
      web.loadDataWithBaseURL("https://isohost.test/", h, "text/html", "utf-8", null); shown = web;
    } catch (Throwable t) {
      log("A1 WebView FAILED: " + why(t));
shown = null;
      try { new Button(this); log("A1 a plain Button is created"); } catch (Throwable x) { log("A1 a plain Button FAILED too: " + x); }
    }
    try {
      Context c = createDisplayContext(getSystemService(DisplayManager.class).getDisplay(Display.DEFAULT_DISPLAY));
      view = new SurfaceControlViewHost(c, c.getDisplay() != null ? c.getDisplay() : getSystemService(DisplayManager.class).getDisplay(0), d.getBinder("token"));
      log("A2 SurfaceControlViewHost created"); if (shown == null) return;
      view.setView(shown, d.getInt("w"), d.getInt("h")); Bundle b = new Bundle(); b.putParcelable("surface", view.getSurfacePackage()); send(2, b); log("A2 surface sent, " + shown.getClass().getSimpleName());
    } catch (Throwable t) { log("A2 surface FAILED: " + why(t)); }
  }
}
