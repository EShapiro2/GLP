import SwiftUI
import UIKit
import WebKit

/// The scheme grs: in the web view.  Every request goes to the App, over XPC.  p8: so do the messages of pages/shim.js.
@MainActor final class AppScheme: NSObject, WKURLSchemeHandler, WKScriptMessageHandlerWithReply {
  let host: FetchSide, rewrite: Bool, shim: Bool; var live = Set<ObjectIdentifier>(), served = [[Any]](), notes = [[Any]](), kept = [String: (Data, Data)]()
  let mode: String; static let every: Set = ["wide", "getters", "observer", "all", "src", "workers", "workers-blob", "media"] // p10: src has shim-src's rewriting of addresses; media names what may play
  init(host: FetchSide, rewrite: Bool, shim: Bool, mode: String) { self.host = host; self.rewrite = rewrite; self.shim = shim; self.mode = mode }
  /// p9: the App's policy, beside the page's own: a header, or a meta tag at the head's beginning.
  func policed(_ head: [String: String], _ data: Data) -> ([String: String], Data) {
    let all = "connect-src 'none'; worker-src 'none'; webrtc 'block'", p = ["bare": all, "bare-meta": all, "policy": all, "meta": all, "connect": "connect-src 'none'", "wide": "connect-src grs: blob: data:; worker-src 'none'; webrtc 'block'", "getters": "connect-src grs: blob: data:; worker-src 'none'", "observer": "connect-src grs: blob: data:; worker-src 'none'", "all": "connect-src grs: blob: data:; worker-src 'none'", "src": "connect-src grs: blob: data:; worker-src 'none'; webrtc 'block'", "workers": "connect-src grs: blob: data:; worker-src 'self' grs:", "workers-blob": "connect-src grs: blob: data:; worker-src 'self' grs: blob:", "media": "connect-src grs: blob: data:; worker-src 'none'; media-src grs: blob:"][mode]
    guard let p, Self.every.contains(mode) || (head.first { $0.key.lowercased() == "content-type" }?.value ?? "").contains("html") else { return (head, data) }
    var h = head
    if mode.hasSuffix("meta") {
      let s = String(data: data, encoding: .isoLatin1)!, i = (try? #/(?is)^(?:.{0,2000}?<head(?:\s[^>]*)?>|\s*<!doctype[^>]*>)/#.firstMatch(in: s))?.range.upperBound ?? s.startIndex
      let d = (s[..<i] + "<meta http-equiv=\"Content-Security-Policy\" content=\"\(p)\">" + s[i...]).data(using: .isoLatin1)!; for k in h.keys where k.lowercased() == "content-length" { h[k] = "\(d.count)" }; return (h, d)
    }
    let k = h.keys.first { $0.lowercased() == "content-security-policy" } ?? "Content-Security-Policy"; h[k] = h[k].map { "\($0), \(p)" } ?? p; return (h, data)
  }
  func userContentController(_ c: WKUserContentController, didReceive m: WKScriptMessage, replyHandler: @escaping @MainActor @Sendable (Any?, String?) -> Void) {
    let q = m.body as? [String: Any] ?? [:], url = q["url"] as? String ?? "", kind = q["kind"] as? String ?? "", via = q["via"] as? String ?? "", method = q["method"] as? String ?? "GET", began = Date.now
    let s = m.frameInfo.securityOrigin, origin = s.host.isEmpty ? "null" : "https://\(s.host)"
    if kind == "note" { notes.append([q["what"] as? String ?? "?", url, origin, m.frameInfo.isMainFrame]); replyHandler(nil, nil); return }
    let body = (q["body"] as? String).flatMap { Data(base64Encoded: $0) }, size = body?.count ?? -1
    let ask = json(["url": url, "method": method, "headers": q["headers"] ?? [:], "rewrite": true, "shim": kind, "mode": q["mode"] ?? "cors", "credentials": q["credentials"] ?? "same-origin", "origin": origin, "agent": q["agent"] ?? "", "page": q["page"] ?? ""])
    host.fetch(ask, body: body) { head, data in DispatchQueue.main.async {
      let h = object(head), status = h["status"] as? Int ?? 0, final = h["final"] as? String ?? url
      self.served.append([url, "\(method) (shim, \(via))", status > 0 ? status : "App failed: \(h["error"] ?? "?")", data.count, Int(Date.now.timeIntervalSince(began) * 1000), final, size])
      if let n = h["note"] as? String { self.notes.append([n, url, origin]) }
      if kind == "form" && status > 0 { self.kept[final.replacingOccurrences(of: "https://", with: "grs://", options: .anchored)] = (head, data) }
      replyHandler(["status": status, "error": h["error"] ?? "", "headers": h["headers"] ?? [:], "url": final, "body": kind == "form" ? "" : data.base64EncodedString()], nil)
    } }
  }
  func webView(_ w: WKWebView, start t: any WKURLSchemeTask) {
    let r = t.request, id = ObjectIdentifier(t), began = Date.now; live.insert(id)
    var body = r.httpBody
    if body == nil, let s = r.httpBodyStream { s.open(); var d = Data(), b = [UInt8](repeating: 0, count: 4096); while case let n = s.read(&b, maxLength: 4096), n > 0 { d.append(contentsOf: b.prefix(n)) }; s.close(); body = d }
    if r.url!.host() == "136.108.40.104" { live.remove(id); served.append([r.url!.absoluteString, r.httpMethod ?? "GET", 200, 0, 0, "", -1]); t.didReceive(HTTPURLResponse(url: r.url!, statusCode: 200, httpVersion: "HTTP/1.1", headerFields: ["Content-Type": "text/plain"])!); t.didReceive(Data()); t.didFinish(); return } // pages/links.html: answered here and never asked for
    let q = json(["url": r.url!.absoluteString, "method": r.httpMethod ?? "GET", "headers": r.allHTTPHeaderFields ?? [:], "rewrite": rewrite, "shim": shim ? "load" : "", "navigation": r.mainDocumentURL == r.url || (r.value(forHTTPHeaderField: "Accept") ?? "").hasPrefix("text/html")])
    let range = r.value(forHTTPHeaderField: "Range").map { " Range \($0)" } ?? ""
    if let (head, data) = kept.removeValue(forKey: r.url!.absoluteString) {
      let h = object(head), out = policed(h["headers"] as? [String: String] ?? [:], data); live.remove(id); served.append([r.url!.absoluteString, "GET (kept from the form)", h["status"] ?? 0, data.count, 0, "", -1])
      t.didReceive(HTTPURLResponse(url: r.url!, statusCode: h["status"] as! Int, httpVersion: "HTTP/1.1", headerFields: out.0)!); t.didReceive(out.1); t.didFinish(); return
    }
    nonisolated(unsafe) let task = t; let sent = body?.count ?? -1
    host.fetch(q, body: body) { head, data in DispatchQueue.main.async {
      let h = object(head), status = h["status"] as? Int ?? 0
      if let n = h["note"] as? String { self.notes.append([n, r.url!.absoluteString]) }
      self.served.append([r.url!.absoluteString, (r.httpMethod ?? "GET") + range, status > 0 ? status : "App failed: \(h["error"] ?? "?")", data.count, Int(Date.now.timeIntervalSince(began) * 1000), h["final"] ?? "", sent])
      guard self.live.remove(id) != nil else { return }
      if status == 0 { task.didFailWithError(URLError(.cannotLoadFromNetwork)); return }
      let out = self.policed(h["headers"] as? [String: String] ?? [:], data); task.didReceive(HTTPURLResponse(url: r.url!, statusCode: status, httpVersion: "HTTP/1.1", headerFields: out.0)!); task.didReceive(out.1); task.didFinish()
    } }
  }
  func webView(_ w: WKWebView, stop t: any WKURLSchemeTask) { live.remove(ObjectIdentifier(t)) }
}

@MainActor final class Pages: NSObject, PageSide, WKNavigationDelegate {
  static let it = Pages(); let frame = UIView(); var link: NSXPCConnection?, host: FetchSide?
  var web: WKWebView?, scheme: AppScheme?, finished = 0, failed = [String](), began = Date.now, page = ("", "", ""), wait = 5.0, done: ((Data, Data) -> Void)?, cpu = 0
  let secret = UnsafeMutablePointer<UInt8>.allocate(capacity: 32)

  nonisolated func accept(_ c: NSXPCConnection) -> Bool {
    nonisolated(unsafe) let c = c
    c.exportedInterface = NSXPCInterface(with: PageSide.self); c.exportedObject = self; c.remoteObjectInterface = NSXPCInterface(with: FetchSide.self); c.resume()
    DispatchQueue.main.async { self.link = c; self.host = c.remoteObjectProxy as? FetchSide; Side.it.toHost = { self.host?.tapped($0) } }
    return true
  }
  nonisolated func load(mode: String, name: String, url: String, wait: Int, collect: String, shim: String, reply: @escaping (Data, Data) -> Void) { nonisolated(unsafe) let reply = reply; Task { @MainActor in self.wait = Double(wait); await self.show(mode, name, url, collect, shim, reply) } }
  func show(_ mode: String, _ name: String, _ url: String, _ collect: String, _ shim: String, _ reply: @escaping (Data, Data) -> Void) async {
    let c = WKWebViewConfiguration(); c.websiteDataStore = .nonPersistent()
    let shimmed = mode.hasPrefix("shim") || ["policy", "meta"].contains(mode) || AppScheme.every.contains(mode); scheme = AppScheme(host: host!, rewrite: mode == "rewrite" || shimmed, shim: shimmed, mode: mode); c.setURLSchemeHandler(scheme, forURLScheme: "grs")
    if shimmed { c.userContentController.addScriptMessageHandler(scheme!, contentWorld: .page, name: "grs"); c.userContentController.addUserScript(WKUserScript(source: (["getters", "observer", "all"].contains(mode) ? "window.__grsFrames = '\(mode)';" : "") + (["shim-src", "src"].contains(mode) ? "window.__grsSrc = 1;" : "") + shim, injectionTime: .atDocumentStart, forMainFrameOnly: false, in: .page)) }
    if mode != "direct" {
      do { let l = try await WKContentRuleListStore.default().compileContentRuleList(forIdentifier: "shut", encodedContentRuleList: "[" + (["^https?:"] + (mode == "shut-ws" || shimmed ? ["^wss?:"] : [])).map { #"{"trigger":{"url-filter":"\#($0)"},"action":{"type":"block"}}"# }.joined(separator: ",") + "]"); c.userContentController.add(l!) }
      catch { reply(json(["error": "the network was not shut: \(error)"]), Data()); return }
    }
    web?.removeFromSuperview(); let w = WKWebView(frame: frame.bounds, configuration: c); w.autoresizingMask = [.flexibleWidth, .flexibleHeight]; w.navigationDelegate = self; frame.addSubview(w); web = w
    finished = 0; failed = []; page = (mode, name, collect); done = reply; began = .now; cpu = usage().0
    let own = url.contains("://own.isohost.test/"); w.load(URLRequest(url: URL(string: mode == "direct" && !own ? url : url.replacingOccurrences(of: "https://", with: "grs://", options: .anchored))!))
    DispatchQueue.main.asyncAfter(deadline: .now() + 45) { if self.web === w { self.end() } }
  }
  func webView(_ w: WKWebView, didFinish n: WKNavigation!) {
    guard w === web else { return }; finished += 1
    if page.1 == "form" && finished == 1 { w.evaluateJavaScript("document.querySelector('[name=custname]').value='dummy name';document.querySelector('[name=comments]').value='dummy comment';document.querySelector('form').submit();0"); return }
    if page.1 == "click" && finished == 1 { w.evaluateJavaScript("document.querySelector('[name=custname]').value='dummy name';document.querySelector('form button').click();0"); return }
    DispatchQueue.main.asyncAfter(deadline: .now() + wait) { if self.web === w { self.end() } }
  }
  func webView(_ w: WKWebView, respondTo c: URLAuthenticationChallenge) async -> (URLSession.AuthChallengeDisposition, URLCredential?) {
    guard c.protectionSpace.authenticationMethod == NSURLAuthenticationMethodHTTPBasic, c.protectionSpace.host == "httpbin.org", c.previousFailureCount == 0 else { return (.performDefaultHandling, nil) }
    failed.append("asked for a name and a password"); return (.useCredential, URLCredential(user: "user", password: "passwd", persistence: .none)) // httpbin's own dummy values, part of its address
  }
  func webView(_ w: WKWebView, didFail n: WKNavigation!, withError e: Error) { failed.append("\(e)") }
  func webView(_ w: WKWebView, didFailProvisionalNavigation n: WKNavigation!, withError e: Error) { failed.append("not begun: \(e)"); if w === web { DispatchQueue.main.asyncAfter(deadline: .now() + 2) { if self.web === w { self.end() } } } }
  func end() {
    guard let reply = done, let w = web else { return }; done = nil; let took = Int(Date.now.timeIntervalSince(began) * 1000), u = usage()
    w.evaluateJavaScript(page.2) { v, e in
      var o = object(Data(((v as? String) ?? "{}").utf8)); o["mode"] = self.page.0; o["page"] = self.page.1; o["finished"] = self.finished; o["failed"] = self.failed; o["took"] = took; o["served"] = self.scheme!.served; o["notes"] = self.scheme!.notes; o["extension cpu"] = u.0 - self.cpu; o["extension memory"] = u.1
      if let e { o["collect failed"] = "\(e)" }
      w.takeSnapshot(with: nil) { i, _ in reply(json(o), i?.jpegData(compressionQuality: 0.6) ?? Data()) }
    }
  }

  nonisolated func describe(reply: @escaping (Data) -> Void) { nonisolated(unsafe) let reply = reply; DispatchQueue.main.async {
    let id = Bundle.main.bundleIdentifier!; _ = SecRandomCopyBytes(kSecRandomDefault, 32, self.secret)
    let f = URL.documentsDirectory.appending(path: "secret.txt"); try? FileManager.default.createDirectory(at: .documentsDirectory, withIntermediateDirectories: true); let wrote = (try? Data("file of \(id)".utf8).write(to: f)) != nil
    let q: [String: Any] = [kSecClass as String: kSecClassGenericPassword, kSecAttrService as String: id, kSecAttrAccount as String: "secret"]
    SecItemDelete(q as CFDictionary); var add = q; add[kSecValueData as String] = Data("key of \(id)".utf8); add[kSecReturnAttributes as String] = true; var r: CFTypeRef?; let s = SecItemAdd(add as CFDictionary, &r)
    let c = HTTPCookie(properties: [.domain: "isohost.test", .path: "/", .name: "who", .value: id, .expires: Date.now + 86400])!
    Side.it.web.view.configuration.websiteDataStore.httpCookieStore.setCookie(c) {
      reply(json(["id": id, "pid": Int(getpid()), "dir": NSHomeDirectory(), "file": f.path, "wrote": wrote, "service": id, "group": (r as? [String: Any])?[kSecAttrAccessGroup as String] as? String ?? "?", "keychain add": Int(s), "address": String(UInt(bitPattern: self.secret), radix: 16)]))
    }
  } }
  nonisolated func reach(_ other: Data, reply: @escaping (String) -> Void) { nonisolated(unsafe) let reply = reply; DispatchQueue.main.async {
    let o = object(other); var lines = [String]()
    probe(pid: Int32(o["pid"] as! Int), file: o["file"] as! String, dir: o["dir"] as! String, service: o["service"] as! String, group: o["group"] as! String, address: UInt64(o["address"] as! String, radix: 16)!) { lines.append($0) }
    reply(lines.joined(separator: "\n"))
  } }
  nonisolated func cookies(reply: @escaping (String) -> Void) { nonisolated(unsafe) let reply = reply; DispatchQueue.main.async { Side.it.web.view.configuration.websiteDataStore.httpCookieStore.getAllCookies { reply("\($0.map { "\($0.name)=\($0.value)" })") } } }
}
