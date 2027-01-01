package app.grassroots.isohost;

import android.app.Activity;
import android.graphics.Bitmap;
import android.content.Intent;
import android.net.*;
import android.os.*;
import android.os.Process;
import android.util.Log;
import android.view.*;
import android.webkit.*;
import android.webkit.CookieManager;
import java.io.*;
import java.net.*;
import java.util.*;
import org.json.*;

/** p7: loads each page directly, and then with the web view's own network shut and the App answering its requests.  p8: and with pages/shim.js in every frame as well.  p9: and with a policy of the App's own on the HTML it serves.  p10: and with levers against WebRTC in blank frames, with workers let live, and in a VPN of the App's own. */
public class Fetch extends Activity {
  static final String[] P8 = {"direct", "shut", "shim"}, PAGE = {"shim", "policy", "wide"}, PROBE = {"shut", "bare", "bare-meta", "connect", "shim", "policy", "meta", "wide"};
  static final Set<String> PROBES = Set.of("gaps", "ways", "reopen");
  /** p9's policy; connect has its first part alone, and wide lets the page read what it made itself (blob:, data:).  The modes with shim.js are shim, policy, meta and wide. */
  static String policy(String mode) { if (MORE.containsKey(mode)) return "connect-src blob: data:" + MORE.get(mode); switch (base(mode)) { case "bare": case "bare-meta": case "policy": case "meta": return "connect-src 'none'; worker-src 'none'; webrtc 'block'"; case "connect": return "connect-src 'none'"; case "wide": return "connect-src blob: data:; worker-src 'none'; webrtc 'block'"; default: return null; } }
  /** p10: the modes beyond wide.  Each has wide's connect-src and every answer carries its policy; getters, observer and all are the shim's own levers on frames (pages/shim.js). */
  static final Map<String, String> MORE = Map.of("getters", "; worker-src 'none'", "observer", "; worker-src 'none'", "all", "; worker-src 'none'", "frames", "; worker-src 'none'; frame-src 'self'; child-src 'self'", "noframes", "; worker-src 'none'; frame-src 'none'; child-src 'none'", "sandbox", "; worker-src 'none'; sandbox allow-scripts allow-forms", "workers", "; worker-src 'self'", "workers-blob", "; worker-src 'self' blob:", "best", "; worker-src 'self' blob:");
  /** The modes of the App's VPN: shut's and wide's, with the web view's every packet going nowhere. */
  static String base(String mode) { return mode.equals("vpn") ? "shut" : mode.equals("vpn-wide") ? "wide" : mode; }
  static boolean every(String mode) { return base(mode).equals("wide") || MORE.containsKey(mode); }
  static volatile Network wifi; // in the VPN's modes, the network the App's own fetcher goes by
  static URLConnection open(String url) throws IOException { Network n = wifi; return n == null ? new URL(url).openConnection() : n.openConnection(new URL(url)); }
  /** The VM's address of pages/links.html: answered here and never asked for, so that whatever comes there did not pass the App. */
  static final String VM = "136.108.40.104";
  final List<String[]> plan = new ArrayList<>();
  static final String OWN = "own.isohost.test";
  final Handler main = new Handler(Looper.getMainLooper());
  JSONArray pages; int at = -1, finished; boolean shut, collected; Shim shim; int wait; String only, mode, name; WebView web; File dir; long began, cpu, peak;
  final List<JSONArray> served = Collections.synchronizedList(new ArrayList<>()), failed = Collections.synchronizedList(new ArrayList<>());

  void log(String s) { Log.i("ISOFETCH", s); }
  String asset(String n) throws IOException { return new Scanner(getAssets().open(n), "UTF-8").useDelimiter("\\A").next(); }

  @Override public void onCreate(Bundle b) {
    super.onCreate(b); getWindow().addFlags(WindowManager.LayoutParams.FLAG_KEEP_SCREEN_ON); dir = getExternalFilesDir(null);
    WebView.setWebContentsDebuggingEnabled(true);
    log("pid " + Process.myPid() + " " + Build.MODEL + " Android " + Build.VERSION.RELEASE + " WebView " + WebView.getCurrentWebViewPackage().versionName);
    only = getIntent().getStringExtra("only"); String modes = getIntent().getStringExtra("modes"); // pages and modes, where they are named, with commas between
    try { log("features " + Arrays.toString(Shim.factory().getSupportedFeatures())); } catch (Exception e) { log("no support library in this WebView: " + e); }
    try { pages = new JSONArray(asset("pages.json")); } catch (Exception e) { throw new RuntimeException(e); }
    try { for (int i = 0; i < pages.length(); i++) { String n = pages.getJSONArray(i).getString(0); if (only == null || Arrays.asList(only.split(",")).contains(n)) for (String m : modes != null ? modes.split(",") : getIntent().hasExtra("p8") ? P8 : PROBES.contains(n) ? PROBE : PAGE) plan.add(new String[]{"" + i, m}); } } catch (JSONException e) { throw new RuntimeException(e); }
    sample(); if (plan.stream().anyMatch(x -> x[1].startsWith("vpn"))) { Intent ask = VpnService.prepare(this); log("VPN " + (ask == null ? "allowed already" : "asks the person")); if (ask != null) { startActivityForResult(ask, 1); return; } tunnel(); return; } next();
  }
  @Override protected void onActivityResult(int q, int r, Intent i) { log("VPN " + (r == RESULT_OK ? "allowed" : "refused")); if (r == RESULT_OK) tunnel(); }
  void tunnel() { ConnectivityManager c = getSystemService(ConnectivityManager.class); wifi = c.getActiveNetwork(); startService(new Intent(this, Shut.class)); main.postDelayed(() -> { log("VPN up: " + Shut.up + ", active network is a VPN: " + c.getNetworkCapabilities(c.getActiveNetwork()).hasTransport(NetworkCapabilities.TRANSPORT_VPN)); next(); }, 3000); }
  void sample() { peak = Math.max(peak, Debug.getPss()); main.postDelayed(this::sample, 500); }

  void next() {
    at++; if (at >= plan.size()) { if (wifi != null) stopService(new Intent(this, Shut.class)); log("ALL DONE"); return; }
    int page = Integer.parseInt(plan.get(at)[0]); mode = plan.get(at)[1]; shut = !mode.equals("direct"); shim = null; String url;
    try { name = pages.getJSONArray(page).getString(0); url = pages.getJSONArray(page).getString(1); wait = 1000 * Integer.parseInt(pages.getJSONArray(page).getString(2)); } catch (JSONException e) { throw new RuntimeException(e); }
    if (web != null) web.destroy(); Shut.seen.clear();
    served.clear(); failed.clear(); finished = 0; collected = false;
    CookieManager.getInstance().removeAllCookies(null); WebStorage.getInstance().deleteAllData();
    web = new WebView(this); setContentView(web); web.setFitsSystemWindows(true); web.clearCache(true);
    WebSettings s = web.getSettings(); s.setJavaScriptEnabled(true); s.setDomStorageEnabled(true); s.setBlockNetworkLoads(shut); s.setLoadWithOverviewMode(true); s.setUseWideViewPort(true);
    ServiceWorkerController c = ServiceWorkerController.getInstance(); c.getServiceWorkerWebSettings().setBlockNetworkLoads(shut);
    c.setServiceWorkerClient(new ServiceWorkerClient() { @Override public WebResourceResponse shouldInterceptRequest(WebResourceRequest r) { return policed(answer(r, " (service worker)")); } });
    final WebView mine = web; final boolean form = name.equals("form"), click = name.equals("click");
    if (Set.of("shim", "policy", "meta").contains(mode) || every(mode)) try { String how = mode.equals("best") ? "all" : Set.of("getters", "observer", "all").contains(mode) ? mode : null; shim = new Shim(this, (how == null ? "" : "window.__grsFrames='" + how + "';") + asset("shim.js"), served); shim.into(web); } catch (Exception e) { log("no shim: " + e); throw new RuntimeException(e); }
    web.setDownloadListener((u, agent, put, mime, length) -> { failed.add(new JSONArray(Arrays.asList(u, "offered as a download: " + put + ", " + length + " bytes"))); main.postDelayed(() -> collect(mine), 2000); });
    if (name.equals("download")) main.postDelayed(() -> collect(mine), 9000);
    web.setWebViewClient(new WebViewClient() {
      @Override public WebResourceResponse shouldInterceptRequest(WebView v, WebResourceRequest r) { return v == web ? policed(answer(r, "")) : null; }
      @Override public void onReceivedHttpAuthRequest(WebView v, HttpAuthHandler h, String host, String realm) { failed.add(new JSONArray(Arrays.asList(host, "asked for a name and a password"))); if (host.equals("httpbin.org")) h.proceed("user", "passwd"); else h.cancel(); }
      @Override public void onReceivedError(WebView v, WebResourceRequest r, WebResourceError e) { failed.add(new JSONArray(Arrays.asList("" + r.getUrl(), e.getErrorCode() + " " + e.getDescription()))); }
      @Override public void onPageFinished(WebView v, String u) { if (v != web) return; finished++;
        if (form && finished == 1) { v.evaluateJavascript("document.querySelector('[name=custname]').value='dummy name';document.querySelector('[name=comments]').value='dummy comment';document.querySelector('form').submit();", null); return; }
        if (click && finished == 1) { v.evaluateJavascript("document.querySelector('[name=custname]').value='dummy name';document.querySelector('form button').click();", null); return; }
        main.postDelayed(() -> collect(mine), wait); }
    });
    began = SystemClock.elapsedRealtime(); cpu = Process.getElapsedCpuTime(); peak = 0; web.loadUrl(url); main.postDelayed(() -> collect(mine), 45000);
  }

  /** The App's fetcher.  Null leaves the request to the web view, whose own network is then open or shut. */
  WebResourceResponse answer(WebResourceRequest r, String from) {
    String url = "" + r.getUrl(), host = r.getUrl().getHost(); long t = SystemClock.elapsedRealtime(); boolean own = OWN.equals(host);
    if (VM.equals(host) && shut) { served.add(new JSONArray(Arrays.asList(url, r.getMethod() + from, 200, 0, 0))); return new WebResourceResponse("text/plain", "utf-8", new ByteArrayInputStream(new byte[0])); }
    if (!own && (!shut || !url.startsWith("http"))) { served.add(new JSONArray(Arrays.asList(url, r.getMethod() + from, "left to the web view", 0, 0))); return null; }
    if (shim != null) return shim.answer(r, from);
    try {
      if (own) { String f = r.getUrl().getLastPathSegment(); byte[] b = getAssets().open(f).readAllBytes(); served.add(new JSONArray(Arrays.asList(url, r.getMethod() + from, 200, b.length, 0)));
        return new WebResourceResponse(f.endsWith(".m3u8") ? "application/vnd.apple.mpegurl" : f.endsWith(".svg") ? "image/svg+xml" : f.endsWith(".js") ? "text/javascript" : f.endsWith(".css") ? "text/css" : f.endsWith(".png") ? "image/png" : f.endsWith(".json") ? "application/json" : "text/html", "utf-8", new ByteArrayInputStream(b)); }
      HttpURLConnection c = (HttpURLConnection) open(url); c.setRequestMethod(r.getMethod()); c.setConnectTimeout(10000); c.setReadTimeout(15000);
      for (Map.Entry<String, String> h : r.getRequestHeaders().entrySet()) if (!h.getKey().equalsIgnoreCase("Accept-Encoding")) c.setRequestProperty(h.getKey(), h.getValue());
      String k = CookieManager.getInstance().getCookie(url); if (k != null) c.setRequestProperty("Cookie", k);
      int code = c.getResponseCode(); InputStream in = code >= 400 ? c.getErrorStream() : c.getInputStream(); byte[] b = in == null ? new byte[0] : in.readAllBytes();
      Map<String, String> h = new HashMap<>();
      for (Map.Entry<String, List<String>> e : c.getHeaderFields().entrySet()) { if (e.getKey() == null) continue; String n = e.getKey().toLowerCase();
        if (n.equals("set-cookie")) { for (String x : e.getValue()) CookieManager.getInstance().setCookie(url, x); continue; }
        if (!n.equals("content-encoding") && !n.equals("content-length") && !n.equals("transfer-encoding")) h.put(e.getKey(), String.join(", ", e.getValue())); }
      String type = c.getContentType(), mime = type == null ? null : type.split(";")[0].trim(), set = type != null && type.toLowerCase().contains("charset=") ? type.replaceAll("(?i).*charset=\"?([^\";]+).*", "$1") : null;
      served.add(new JSONArray(Arrays.asList(url, r.getMethod() + from, code, b.length, SystemClock.elapsedRealtime() - t, "" + c.getURL())));
      String why = c.getResponseMessage(); return new WebResourceResponse(mime, set, code, why == null || why.isEmpty() ? "-" : why, h, new ByteArrayInputStream(b));
    } catch (Exception e) { served.add(new JSONArray(Arrays.asList(url, r.getMethod() + from, "App failed: " + e, 0, SystemClock.elapsedRealtime() - t))); return null; }
  }

  /** p9: the App's policy, beside the page's own: a header, or a meta tag at the head's beginning. */
  WebResourceResponse policed(WebResourceResponse a) {
    String p = policy(mode); if (p == null || a == null || !every(mode) && !("" + a.getMimeType()).contains("html")) return a;
    if (mode.endsWith("meta")) try { String s = new String(a.getData().readAllBytes(), "ISO-8859-1"); java.util.regex.Matcher m = java.util.regex.Pattern.compile("(?is)^(.{0,2000}?<head(?:\\s[^>]*)?>|\\s*<!doctype[^>]*>)").matcher(s); int i = m.find() ? m.end() : 0;
      a.setData(new ByteArrayInputStream((s.substring(0, i) + "<meta http-equiv=\"Content-Security-Policy\" content=\"" + p + "\">" + s.substring(i)).getBytes("ISO-8859-1"))); return a; } catch (IOException e) { throw new RuntimeException(e); }
    Map<String, String> h = new HashMap<>(); if (a.getResponseHeaders() != null) h.putAll(a.getResponseHeaders()); String k = "Content-Security-Policy"; for (String x : h.keySet()) if (x.equalsIgnoreCase(k)) k = x;
    h.put(k, h.containsKey(k) ? h.get(k) + ", " + p : p); a.setResponseHeaders(h); return a;
  }

  void collect(WebView w) {
    if (w != web || collected) return; collected = true; long took = SystemClock.elapsedRealtime() - began, used = Process.getElapsedCpuTime() - cpu, pss = peak; String id = name + "-" + mode;
    try { w.evaluateJavascript(asset("collect.js"), v -> {
      try {
        JSONObject o = new JSONObject((String) new JSONTokener(v).nextValue()); o.put("page", name); o.put("mode", mode); o.put("finished", finished); o.put("took", took); o.put("cpu", used); o.put("pss", pss); o.put("into the VPN", new JSONObject(Shut.seen)); if (shim != null) o.put("notes", new JSONArray(shim.notes));
        synchronized (served) { o.put("served", new JSONArray(served)); } synchronized (failed) { o.put("failed", new JSONArray(failed)); }
        try (FileWriter f = new FileWriter(new File(dir, id + ".json"))) { f.write(o.toString()); }
      } catch (Exception e) { log(id + " collect failed: " + e + " " + v); }
      Bitmap b = Bitmap.createBitmap(getWindow().getDecorView().getWidth(), getWindow().getDecorView().getHeight(), Bitmap.Config.ARGB_8888);
      PixelCopy.request(getWindow(), b, r -> { try (FileOutputStream f = new FileOutputStream(new File(dir, id + ".jpg"))) { b.compress(Bitmap.CompressFormat.JPEG, 70, f); } catch (IOException e) { log("" + e); }
        log(id + " done, finished " + finished); next(); }, main);
    }); } catch (IOException e) { throw new RuntimeException(e); }
  }
}
