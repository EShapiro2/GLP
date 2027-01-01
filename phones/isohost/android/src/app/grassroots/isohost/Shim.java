package app.grassroots.isohost;

import android.app.Activity;
import android.content.*;
import android.net.Uri;
import android.os.*;
import android.provider.MediaStore;
import android.util.Base64;
import android.webkit.*;
import android.webkit.CookieManager;
import java.io.*;
import java.lang.reflect.*;
import java.lang.reflect.Proxy;
import java.net.*;
import java.util.*;
import java.util.concurrent.*;
import org.chromium.support_lib_boundary.*;
import org.json.*;

/** p8: the App's side of pages/shim.js.  AndroidX WebKit's WebViewCompat is a wrapper of the interface called here, which the WebView itself holds. */
class Shim {
  static class Answer { int code; String why = "-", type, at, to; Map<String, String> head = new HashMap<>(); byte[] body = new byte[0]; }
  final Activity host; final String script; final List<JSONArray> served; final List<JSONArray> notes = Collections.synchronizedList(new ArrayList<>()); final Map<String, Answer> kept = new ConcurrentHashMap<>();
  final ExecutorService pool = Executors.newCachedThreadPool(); final Handler main = new Handler(Looper.getMainLooper());
  Shim(Activity host, String script, List<JSONArray> served) { this.host = host; this.script = script; this.served = served; }

  @SuppressWarnings("unchecked") static <T> T as(Class<T> c, InvocationHandler h) { return (T) Proxy.newProxyInstance(Shim.class.getClassLoader(), new Class<?>[]{c}, h); }
  static WebViewProviderFactoryBoundaryInterface factory() throws Exception {
    Method m = Class.forName("org.chromium.support_lib_glue.SupportLibReflectionUtil", false, WebView.getWebViewClassLoader()).getDeclaredMethod("createWebViewProviderFactory"); m.setAccessible(true);
    return as(WebViewProviderFactoryBoundaryInterface.class, (InvocationHandler) m.invoke(null));
  }
  void into(WebView w) throws Exception {
    WebViewProviderBoundaryInterface p = as(WebViewProviderBoundaryInterface.class, factory().createWebView(w)); String[] all = {"*"};
    p.addWebMessageListener("grsApp", all, (proxy, m, a) -> { switch (m.getName()) {
      case "getSupportedFeatures": return new String[]{"WEB_MESSAGE_LISTENER", "WEB_MESSAGE_ARRAY_BUFFER"};
      case "onPostMessage": WebMessageBoundaryInterface g = as(WebMessageBoundaryInterface.class, (InvocationHandler) a[1]);
        String s = as(WebMessagePayloadBoundaryInterface.class, g.getMessagePayload()).getAsString(), origin = "" + a[2]; boolean top = (Boolean) a[3]; JsReplyProxyBoundaryInterface to = as(JsReplyProxyBoundaryInterface.class, (InvocationHandler) a[4]);
        pool.execute(() -> { String r = asked(s, origin, top); if (r != null) main.post(() -> to.postMessage(r)); }); return null;
      case "hashCode": return System.identityHashCode(proxy); case "equals": return proxy == a[0]; default: return "listener"; } });
    p.addDocumentStartJavaScript(script, all);
  }

  String asked(String s, String origin, boolean top) {
    try {
      JSONObject q = new JSONObject(s), o = new JSONObject(); String url = q.optString("url"); o.put("id", q.getInt("id"));
      if (q.getString("kind").equals("note")) { notes.add(new JSONArray(Arrays.asList(q.getString("what"), url, origin, top))); return o.toString(); }
      long t = SystemClock.elapsedRealtime(); boolean form = q.getString("kind").equals("form"); String how = q.getString("method") + " (shim, " + q.getString("via") + ")";
      byte[] body = q.isNull("body") ? null : Base64.decode(q.getString("body"), 0); Map<String, String> h = new HashMap<>(); JSONObject j = q.getJSONObject("headers"); for (Iterator<String> i = j.keys(); i.hasNext(); ) { String k = i.next(); h.put(k, j.getString(k)); }
      Uri u = Uri.parse(url); boolean same = origin.equals(u.getScheme() + "://" + u.getAuthority()); h.put("User-Agent", q.getString("agent")); if (!same || body != null) h.put("Origin", origin); h.put("Referer", same || form ? q.getString("page") : origin + "/");
      try {
        Answer a = u.getHost().equals(Fetch.OWN) ? own(u.getLastPathSegment()) : fetch(url, q.getString("method"), h, body, form || q.getString("credentials").equals("include") || same && !q.getString("credentials").equals("omit"), false);
        served.add(new JSONArray(Arrays.asList(url, how, a.code, a.body.length, SystemClock.elapsedRealtime() - t, a.at, body == null ? -1 : body.length)));
        if (form) { kept.put(a.at, a); return o.put("status", a.code).put("url", a.at).toString(); }
        // The browser's own rule between sites is the App's to keep now.  No preflight is asked here.
        String may = null; for (String k : a.head.keySet()) if (k.equalsIgnoreCase("Access-Control-Allow-Origin")) may = a.head.get(k);
        if (!same && q.getString("mode").equals("no-cors")) return o.put("status", 200).put("headers", new JSONObject()).put("body", "").toString();
        if (!same && !"*".equals(may) && !origin.equals(may)) { notes.add(new JSONArray(Arrays.asList("refused: the site does not allow " + origin, url, origin, top))); return o.put("status", 0).put("error", "not allowed by the site").toString(); }
        return o.put("status", a.code).put("why", a.why).put("url", a.at).put("headers", new JSONObject(a.head)).put("body", Base64.encodeToString(a.body, Base64.NO_WRAP)).toString();
      } catch (IOException e) { served.add(new JSONArray(Arrays.asList(url, how, "App failed: " + e, 0, SystemClock.elapsedRealtime() - t))); return o.put("status", 0).put("error", "" + e).toString(); }
    } catch (JSONException e) { throw new RuntimeException(e); }
  }

  Answer own(String f) throws IOException { Answer a = new Answer(); a.code = 200; a.at = "https://" + Fetch.OWN + "/" + f; a.type = f.endsWith(".m3u8") ? "application/vnd.apple.mpegurl" : f.endsWith(".svg") ? "image/svg+xml" : f.endsWith(".js") ? "text/javascript" : f.endsWith(".css") ? "text/css" : f.endsWith(".png") ? "image/png" : f.endsWith(".json") ? "application/json" : "text/html"; a.head.put("Content-Type", a.type); a.body = host.getAssets().open(f).readAllBytes(); return a; }

  /** One request, by the App.  Redirects are followed here, so that no cookie on the way is lost; with `stop` the first is given back. */
  Answer fetch(String url, String method, Map<String, String> head, byte[] body, boolean cookies, boolean stop) throws IOException {
    boolean asked = false;
    for (int hop = 0; hop < 20; hop++) {
      HttpURLConnection c = (HttpURLConnection) Fetch.open(url); c.setInstanceFollowRedirects(false); c.setRequestMethod(method); c.setConnectTimeout(10000); c.setReadTimeout(20000);
      for (Map.Entry<String, String> h : head.entrySet()) if (!h.getKey().equalsIgnoreCase("Accept-Encoding") && (body != null || !h.getKey().equalsIgnoreCase("Content-Type"))) c.setRequestProperty(h.getKey(), h.getValue());
      String k = cookies ? CookieManager.getInstance().getCookie(url) : null; if (k != null) c.setRequestProperty("Cookie", k);
      // httpbin's own dummy values, which are part of its address: the App's answer to a site that asks for a name and a password.
      if (asked) c.setRequestProperty("Authorization", "Basic " + Base64.encodeToString("user:passwd".getBytes(), Base64.NO_WRAP));
      if (body != null) { c.setDoOutput(true); c.setFixedLengthStreamingMode(body.length); try (OutputStream o = c.getOutputStream()) { o.write(body); } }
      Answer a = new Answer(); a.code = c.getResponseCode(); a.at = url; String why = c.getResponseMessage(); if (why != null && !why.isEmpty()) a.why = why; a.type = c.getContentType();
      for (Map.Entry<String, List<String>> e : c.getHeaderFields().entrySet()) { if (e.getKey() == null) continue; String n = e.getKey().toLowerCase();
        if (n.equals("set-cookie")) { if (cookies) for (String x : e.getValue()) CookieManager.getInstance().setCookie(url, x); continue; }
        if (!n.equals("content-encoding") && !n.equals("content-length") && !n.equals("transfer-encoding")) a.head.put(e.getKey(), String.join(", ", e.getValue())); }
      String to = c.getHeaderField("Location"); if (a.code == 401 && !asked && url.startsWith("https://httpbin.org/basic-auth/user/")) { asked = true; c.disconnect(); continue; }
      if (a.code >= 301 && a.code <= 308 && a.code != 304 && to != null) { a.to = new URL(new URL(url), to).toString(); c.disconnect(); if (stop) return a; url = a.to; if (a.code <= 303 && !method.equals("HEAD")) { method = "GET"; body = null; } continue; }
      InputStream in = a.code >= 400 ? c.getErrorStream() : c.getInputStream(); if (in != null) a.body = in.readAllBytes(); a.head.put("Content-Length", "" + a.body.length); return a;
    }
    throw new IOException("too many redirects");
  }

  /** What the web view itself asks for, answered by the App. */
  WebResourceResponse answer(WebResourceRequest r, String from) {
    String url = "" + r.getUrl(); long t = SystemClock.elapsedRealtime(); boolean page = false; for (Map.Entry<String, String> h : r.getRequestHeaders().entrySet()) if (h.getKey().equalsIgnoreCase("Accept") && h.getValue().startsWith("text/html")) page = true; page |= r.isForMainFrame();
    String range = null; for (String k : r.getRequestHeaders().keySet()) if (k.equalsIgnoreCase("Range")) range = r.getRequestHeaders().get(k);
    try {
      Answer a = page ? kept.remove(url) : null; if (a != null) from += " (kept from the form)"; else a = Fetch.OWN.equals(r.getUrl().getHost()) ? own(r.getUrl().getLastPathSegment()) : fetch(url, r.getMethod(), r.getRequestHeaders(), null, true, page);
      served.add(new JSONArray(Arrays.asList(url, r.getMethod() + from + (range == null ? "" : " Range " + range), a.code, a.body.length, SystemClock.elapsedRealtime() - t, a.at)));
      if (a.to != null) { notes.add(new JSONArray(Arrays.asList("redirect " + a.code + " answered by a page", url, a.to))); a.code = 200; a.why = "OK"; a.type = "text/html"; a.head.clear(); a.body = ("<!DOCTYPE html><script>location.replace(" + JSONObject.quote(a.to).replace("<", "\\u003c") + ")</script>").getBytes(); }
      String put = null; for (String k : a.head.keySet()) if (k.equalsIgnoreCase("Content-Disposition")) put = a.head.get(k);
      if (page && put != null && put.startsWith("attachment")) { hand(put, a); return new WebResourceResponse("text/plain", "utf-8", 204, "No Content", new HashMap<>(), new ByteArrayInputStream(new byte[0])); }
      String mime = a.type == null ? null : a.type.split(";")[0].trim(), set = a.type != null && a.type.toLowerCase().contains("charset=") ? a.type.replaceAll("(?i).*charset=\"?([^\";]+).*", "$1") : null;
      return new WebResourceResponse(mime, set, a.code, a.why, a.head, new ByteArrayInputStream(a.body));
    } catch (Exception e) { served.add(new JSONArray(Arrays.asList(url, r.getMethod() + from, "App failed: " + e, 0, SystemClock.elapsedRealtime() - t))); return null; }
  }

  /** A download, handed to the person: put into the phone's Downloads, read back, and, this being a test, taken out again. */
  void hand(String put, Answer a) throws IOException {
    String name = put.replaceAll("(?i).*filename=\"?([^\";]+).*", "$1"); ContentResolver c = host.getContentResolver(); ContentValues v = new ContentValues(); v.put(MediaStore.Downloads.DISPLAY_NAME, name);
    Uri u = c.insert(MediaStore.Downloads.EXTERNAL_CONTENT_URI, v); try (OutputStream o = c.openOutputStream(u)) { o.write(a.body); } byte[] back; try (InputStream i = c.openInputStream(u)) { back = i.readAllBytes(); }
    notes.add(new JSONArray(Arrays.asList("download put into Downloads as " + name + ", " + back.length + " bytes, the same: " + Arrays.equals(back, a.body) + ", taken out again: " + c.delete(u, null, null), a.at)));
  }
}
