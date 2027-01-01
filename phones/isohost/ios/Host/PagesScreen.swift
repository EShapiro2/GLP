import ExtensionFoundation
import ExtensionKit
import SwiftUI
import UIKit

/// The App's fetcher, and one connection to one scene of an extension.
final class Fetcher: NSObject, FetchSide, @unchecked Sendable {
  let label: String; let say: @Sendable (String) -> Void; var session = URLSession(configuration: .ephemeral)
  init(_ label: String, say: @escaping @Sendable (String) -> Void) { self.label = label; self.say = say }
  func tapped(_ t: String) { say("S4 tap over the channel of \(label): \(t)") }
  func fetch(_ request: Data, body: Data?, reply: @escaping (Data, Data) -> Void) {
    nonisolated(unsafe) let reply = reply; let q = object(request), url = q["url"] as! String, rewrite = q["rewrite"] as! Bool, u = URL(string: url)!
    if let how = q["shim"] as? String, !how.isEmpty { shimmed(q, how, URL(string: url.replacingOccurrences(of: "grs://", with: "https://", options: .anchored))!, body, reply); return }
    if u.host() == "own.isohost.test" {
      let f = u.lastPathComponent as NSString; guard let b = Bundle.main.url(forResource: f.deletingPathExtension, withExtension: f.pathExtension), let d = try? Data(contentsOf: b) else { reply(json(["status": 404, "headers": [:]]), Data()); return }
      let t = ["m3u8": "application/vnd.apple.mpegurl", "svg": "image/svg+xml", "js": "text/javascript", "css": "text/css", "png": "image/png", "json": "application/json"][f.pathExtension] ?? "text/html"; reply(json(["status": 200, "headers": ["Content-Type": t]]), d); return
    }
    var r = URLRequest(url: URL(string: url.replacingOccurrences(of: "grs://", with: "https://", options: .anchored))!, timeoutInterval: 20); r.httpMethod = q["method"] as? String; r.httpBody = body
    for (k, v) in q["headers"] as? [String: String] ?? [:] { r.setValue(v.replacingOccurrences(of: "grs://", with: "https://"), forHTTPHeaderField: k) }
    session.dataTask(with: r) { data, response, error in
      guard let h = response as? HTTPURLResponse, var d = data else { reply(json(["status": 0, "error": "\(error?.localizedDescription ?? "?")"]), Data()); return }
      var head = [String: String](); for (k, v) in h.allHeaderFields { let k = "\(k)"; if !["content-encoding", "content-length", "transfer-encoding"].contains(k.lowercased()) { head[k] = "\(v)" } }
      // The request's Origin was given to the site as https://, so the site's permission to it comes back as https:// too.
      for k in head.keys where k.lowercased() == "access-control-allow-origin" { head[k] = head[k]!.replacingOccurrences(of: "https://", with: "grs://") }
      if rewrite {
        for k in head.keys where k.lowercased().hasPrefix("content-security-policy") { head[k] = head[k]!.replacingOccurrences(of: "https://", with: "grs://") }
        let m = h.mimeType ?? ""; if m.contains("html") || m == "text/css", let s = String(data: d, encoding: .utf8) { d = Data(s.replacingOccurrences(of: "https://", with: "grs://").utf8) }
      }
      reply(json(["status": h.statusCode, "headers": head, "final": h.url?.absoluteString ?? ""]), d)
    }.resume()
  }
}

/// One scene of one extension.
struct Scened: UIViewControllerRepresentable {
  let identity: AppExtensionIdentity, scene: String, side: Fetcher, ready: (PageSide) -> Void
  final class Delegate: NSObject, EXHostViewControllerDelegate {
    let s: Scened; var c: NSXPCConnection?; init(_ s: Scened) { self.s = s }
    func hostViewControllerDidActivate(_ v: EXHostViewController) {
      do { let c = try v.makeXPCConnection(); self.c = c; c.exportedInterface = NSXPCInterface(with: FetchSide.self); c.exportedObject = s.side; c.remoteObjectInterface = NSXPCInterface(with: PageSide.self)
        let say = s.side.say, l = s.side.label; c.interruptionHandler = { say("\(l): connection interrupted") }; c.resume()
        s.ready(c.remoteObjectProxyWithErrorHandler { say("\(l): xpc error \($0)") } as! PageSide)
      } catch { s.side.say("no connection: \(error)") }
    }
    func hostViewControllerWillDeactivate(_ v: EXHostViewController, error: Error?) { s.side.say("\(s.side.label): deactivated \(String(describing: error))") }
  }
  func makeCoordinator() -> Delegate { Delegate(self) }
  func makeUIViewController(context: Context) -> EXHostViewController { let v = EXHostViewController(); v.delegate = context.coordinator; v.configuration = .init(appExtension: identity, sceneID: scene); return v }
  func updateUIViewController(_ v: EXHostViewController, context: Context) {}
}
@MainActor func extensions() async throws -> [AppExtensionIdentity] {
  let m = try await AppExtensionPoint.Monitor(appExtensionPoint: .web); for _ in 0..<50 where m.identities.count < 2 { try await Task.sleep(for: .milliseconds(100)) }
  Model.it.add("host pid \(getpid()) \(ProcessInfo.processInfo.operatingSystemVersionString) extensions \(m.identities.map(\.bundleIdentifier))"); return m.identities
}
let later: @Sendable (String) -> Void = { t in DispatchQueue.main.async { Model.it.add(t) } }

struct PagesScreen: View {
  @State var identity: AppExtensionIdentity?; @State var now = "starting"; @State var peak = 0; let side = Fetcher("web", say: later)
  var body: some View {
    VStack { Text(now).font(.caption); if let identity { Scened(identity: identity, scene: "pages", side: side) { p in Task { await run(p) } } } }
      .task { UIApplication.shared.isIdleTimerDisabled = true; do { identity = try await extensions().first { $0.bundleIdentifier.hasSuffix(".web") } } catch { Model.it.add("\(error)") }
        while true { peak = max(peak, usage().1); try? await Task.sleep(for: .milliseconds(300)) } }
  }
  func run(_ p: PageSide) async {
    func text(_ n: String, _ e: String) -> Data { try! Data(contentsOf: Bundle.main.url(forResource: n, withExtension: e)!) }
    let pages = try! JSONSerialization.jsonObject(with: text("pages", "json")) as! [[String]], collect = String(decoding: text("collect", "js"), as: UTF8.self), shim = String(decoding: text("shim", "js"), as: UTF8.self)
    let given = CommandLine.arguments.dropFirst(2).map { $0.split(separator: ",").map(String.init) }, only = given.first, modes = given.dropFirst().first // pages and modes, where they are named, with commas between
    for q in pages where only == nil || only!.contains(q[0]) { for mode in (modes ?? (["gaps", "ways", "reopen"].contains(q[0]) ? ["shut", "bare", "bare-meta", "connect", "shim", "policy", "meta", "wide"] : ["shim", "policy", "wide"])) {
      now = "\(q[0]) \(mode)"; side.session = URLSession(configuration: .ephemeral); peak = 0; let c = usage().0
      let (d, picture) = await withCheckedContinuation { (k: CheckedContinuation<(Data, Data), Never>) in p.load(mode: mode, name: q[0], url: q[1], wait: Int(q[2])!, collect: collect, shim: shim) { k.resume(returning: ($0, $1)) } }
      var o = object(d); o["cpu"] = usage().0 - c; o["memory"] = peak
      try! json(o).write(to: .documentsDirectory.appending(path: "\(q[0])-\(mode).json")); try! picture.write(to: .documentsDirectory.appending(path: "\(q[0])-\(mode).jpg")); Model.it.add("\(q[0]) \(mode) done")
    } }
    now = "ALL DONE"; Model.it.add("ALL DONE")
  }
}

/// S1 to S4.
struct SplitScreen: View {
  let twice: Bool; @State var all = [AppExtensionIdentity](); @State var sides = [String: PageSide](); @State var m = Model.it
  var body: some View {
    VStack {
      ScrollView { Text(m.lines.joined(separator: "\n")).font(.system(size: 8)).frame(maxWidth: .infinity, alignment: .leading) }.frame(height: 200)
      if twice, let w = all.first(where: { $0.bundleIdentifier.hasSuffix(".web") }) {
        Scened(identity: w, scene: "plain", side: Fetcher("first", say: later)) { got("first", $0) }.border(.green); Scened(identity: w, scene: "plain", side: Fetcher("second", say: later)) { got("second", $0) }.border(.blue)
      } else if !twice { ForEach(all) { i in let l = i.bundleIdentifier.hasSuffix(".own") ? "own pages" : "web"; Scened(identity: i, scene: "split", side: Fetcher(l, say: later)) { got(l, $0) }.border(l == "web" ? .red : .green) } }
    }.padding().task { UIApplication.shared.isIdleTimerDisabled = true; do { all = try await extensions().sorted { $0.bundleIdentifier < $1.bundleIdentifier } } catch { m.add("\(error)") } }
  }
  func got(_ l: String, _ p: PageSide) { sides[l] = p; m.add("S1 \(l): its view is active"); if sides.count == 2 { Task { await check() } } }
  func ask<T: Sendable>(_ f: (@escaping (T) -> Void) -> Void) async -> T { await withCheckedContinuation { k in f { k.resume(returning: $0) } } }
  func check() async {
    var d = [String: Data](); for (l, p) in sides.sorted(by: { $0.key < $1.key }) { let x: Data = await ask { p.describe(reply: $0) }; d[l] = x; m.add("S1 \(l): \(String(decoding: x, as: UTF8.self))") }
    if twice { return }
    for (l, p) in sides.sorted(by: { $0.key < $1.key }) {
      let other = d.first { $0.key != l }!; let r: String = await ask { p.reach(other.value, reply: $0) }; r.split(separator: "\n").forEach { m.add("S3 \(l) to \(other.key): \($0)") }
      let own: String = await ask { p.reach(d[l]!, reply: $0) }; own.split(separator: "\n").forEach { m.add("S3 control, \(l) to itself: \($0)") }
      let c: String = await ask { p.cookies(reply: $0) }; m.add("S3 \(l) sees the cookies \(c)")
    }
    m.add("ALL DONE")
  }
}
