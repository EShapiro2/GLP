import CryptoKit
import Foundation
import UIKit

/// Stops at the first redirect where the App answers it with a page, and answers a site that asks for a name and a password.
final class Careful: NSObject, URLSessionTaskDelegate {
  let stop: Bool; init(stop: Bool) { self.stop = stop }
  func urlSession(_ s: URLSession, task: URLSessionTask, willPerformHTTPRedirection r: HTTPURLResponse, newRequest: URLRequest) async -> URLRequest? { stop ? nil : newRequest }
  func urlSession(_ s: URLSession, task: URLSessionTask, didReceive c: URLAuthenticationChallenge) async -> (URLSession.AuthChallengeDisposition, URLCredential?) {
    guard c.protectionSpace.authenticationMethod == NSURLAuthenticationMethodHTTPBasic, c.protectionSpace.host == "httpbin.org", c.previousFailureCount == 0 else { return (.performDefaultHandling, nil) }
    return (.useCredential, URLCredential(user: "user", password: "passwd", persistence: .none)) // httpbin's own dummy values, part of its address
  }
}

/// p8: the App's side of pages/shim.js.
extension Fetcher {
  func shimmed(_ q: [String: Any], _ how: String, _ u: URL, _ body: Data?, _ reply: @escaping (Data, Data) -> Void) {
    nonisolated(unsafe) let reply = reply; let store = session.configuration.httpCookieStorage!, method = q["method"] as? String ?? "GET", origin = q["origin"] as? String ?? "", navigation = q["navigation"] as? Bool ?? false
    let same = how == "load" || how == "form" || origin == "https://\(u.host() ?? "")"
    if u.path() == "/.grs/cookie" { // document.cookie, of the page's real site
      let path = URLComponents(url: u, resolvingAgainstBaseURL: false)?.queryItems?.first { $0.name == "path" }?.value ?? "/", site = URL(string: "https://\(u.host()!)\(path)") ?? u
      if method == "POST", let body { HTTPCookie.cookies(withResponseHeaderFields: ["Set-Cookie": String(decoding: body, as: UTF8.self)], for: site).filter { !$0.isHTTPOnly }.forEach { store.setCookie($0) } }
      reply(json(["status": 200, "headers": ["Content-Type": "text/plain; charset=utf-8", "Cache-Control": "no-store"]]), Data((store.cookies(for: site) ?? []).filter { !$0.isHTTPOnly }.map { "\($0.name)=\($0.value)" }.joined(separator: "; ").utf8)); return
    }
    if u.host() == "own.isohost.test" {
      let f = u.lastPathComponent as NSString; guard let b = Bundle.main.url(forResource: f.deletingPathExtension, withExtension: f.pathExtension), let d = try? Data(contentsOf: b) else { reply(json(["status": 404, "headers": [:]]), Data()); return }
      let t = ["m3u8": "application/vnd.apple.mpegurl", "svg": "image/svg+xml", "js": "text/javascript", "css": "text/css", "png": "image/png", "json": "application/json"][f.pathExtension] ?? "text/html"; reply(json(["status": 200, "headers": ["Content-Type": t, "Content-Length": "\(d.count)"], "final": u.absoluteString]), d); return
    }
    var r = URLRequest(url: u, timeoutInterval: 20); r.httpMethod = method; r.httpBody = body?.isEmpty == true ? nil : body
    for (k, v) in q["headers"] as? [String: String] ?? [:] { r.setValue(v.replacingOccurrences(of: "grs://", with: "https://"), forHTTPHeaderField: k) }
    if how != "load" {
      r.setValue(q["agent"] as? String, forHTTPHeaderField: "User-Agent"); if !same || body != nil { r.setValue(origin, forHTTPHeaderField: "Origin") }
      r.setValue(same ? (q["page"] as? String ?? "").replacingOccurrences(of: "grs://", with: "https://", options: .anchored) : origin + "/", forHTTPHeaderField: "Referer")
      let c = q["credentials"] as? String; r.httpShouldHandleCookies = c == "include" || same && c != "omit"
    }
    let task = session.dataTask(with: r) { data, response, error in
      guard let h = response as? HTTPURLResponse, var d = data else { reply(json(["status": 0, "error": "\(error?.localizedDescription ?? "?")"]), Data()); return }
      var head = [String: String](), note: String?; for (k, v) in h.allHeaderFields { let k = "\(k)"; if !["content-encoding", "content-length", "transfer-encoding", "set-cookie"].contains(k.lowercased()) { head[k] = "\(v)" } }
      if navigation, (301...308).contains(h.statusCode), h.statusCode != 304, let l = h.value(forHTTPHeaderField: "Location"), let to = URL(string: l, relativeTo: u)?.absoluteString {
        let text = String(decoding: try! JSONEncoder().encode(to.replacingOccurrences(of: "https://", with: "grs://", options: .anchored)), as: UTF8.self).replacingOccurrences(of: "<", with: "\\u003c")
        reply(json(["status": 200, "headers": ["Content-Type": "text/html"], "note": "redirect \(h.statusCode) answered by a page, to \(to)"]), Data("<!DOCTYPE html><script>location.replace(\(text))</script>".utf8)); return
      }
      if navigation, let put = h.value(forHTTPHeaderField: "Content-Disposition"), put.hasPrefix("attachment") {
        let f = URL.documentsDirectory.appending(path: h.suggestedFilename ?? "download"); try? d.write(to: f); let n = d.count
        DispatchQueue.main.async { // the share sheet hands it to the person
          let v = UIActivityViewController(activityItems: [f], applicationActivities: nil), top = (UIApplication.shared.connectedScenes.first as? UIWindowScene)?.keyWindow?.rootViewController; v.popoverPresentationController?.sourceView = top?.view
          top?.present(v, animated: false) { later("G8 download \(f.lastPathComponent), \(n) bytes, on the share sheet: \(v.presentingViewController != nil)"); DispatchQueue.main.asyncAfter(deadline: .now() + 3) { v.dismiss(animated: false) } }
        }
        reply(json(["status": 204, "headers": [:], "note": "download kept as \(f.lastPathComponent), \(n) bytes, given to the share sheet"]), Data()); return
      }
      for k in head.keys where k.lowercased().hasPrefix("content-security-policy") { head[k] = head[k]!.replacingOccurrences(of: "https://", with: "grs://") }
      let allow = head.first { $0.key.lowercased() == "access-control-allow-origin" }?.value
      for k in head.keys where k.lowercased() == "access-control-allow-origin" { head[k] = head[k]!.replacingOccurrences(of: "https://", with: "grs://") }
      // The browser's own rule between sites is the App's to keep now.  No preflight is asked here.
      if !same && q["mode"] as? String == "no-cors" { reply(json(["status": 200, "headers": [:], "final": h.url?.absoluteString ?? ""]), Data()); return }
      if !same && allow != "*" && allow != origin { reply(json(["status": 0, "error": "not allowed by the site", "note": "refused: the site does not allow \(origin)"]), Data()); return }
      let m = h.mimeType ?? ""; if m.contains("html") || m == "text/css", let s = String(data: d, encoding: .utf8) {
        // A policy names an inline script by its checksum, which the rewriting changes.
        func sum(_ t: String) -> String { "sha256-" + Data(SHA256.hash(data: Data(t.utf8))).base64EncodedString() }
        for x in s.matches(of: #/<script[^>]*>(?<text>.+?)<\/script>/#.dotMatchesNewlines()) where x.text.contains("https://") { let t = String(x.text); for k in head.keys where k.lowercased().hasPrefix("content-security-policy") { head[k] = head[k]!.replacingOccurrences(of: sum(t), with: sum(t.replacingOccurrences(of: "https://", with: "grs://"))) } }
        d = Data(s.replacingOccurrences(of: "https://", with: "grs://").utf8) }
      head["Content-Length"] = "\(d.count)"
      reply(json(["status": h.statusCode, "headers": head, "final": h.url?.absoluteString ?? ""]), d)
    }
    task.delegate = Careful(stop: navigation); task.resume()
  }
}
