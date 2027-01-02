import ExtensionFoundation
import Security
import ExtensionKit
import SwiftUI
import WebKit

/// The web view's process: IsoHost's own UI extension.
@MainActor final class Side: NSObject, WebSide {
  static let it = Side(); var host: HostSide?; var held = [String](); var link: NSXPCConnection?
  let memory = UnsafeMutablePointer<UInt8>.allocate(capacity: 32) // the extension's own in-memory secret, for T2 (host -> extension)
  var toHost: ((String) -> Void)? // p7's channel, where that is the one in use
  lazy var web = Web(say: { self.say($0) }, tap: { if let f = self.toHost { f($0) } else { self.host?.tap($0) } })
  func say(_ t: String) { if let host { host.say(t) } else { held.append(t) } }
  nonisolated func accept(_ c: NSXPCConnection) -> Bool {
    nonisolated(unsafe) let c = c
    c.exportedInterface = NSXPCInterface(with: WebSide.self); c.exportedObject = self; c.remoteObjectInterface = NSXPCInterface(with: HostSide.self); c.resume()
    DispatchQueue.main.async { self.link = c; self.host = c.remoteObjectProxy as? HostSide; self.held.forEach { self.host?.say($0) }; self.held = [] }
    return true
  }
  nonisolated func begin(pid: Int32, file: String, dir: String, service: String, group: String, address: UInt64) {
    DispatchQueue.main.async {
      self.say("I3 the extension's pid \(getpid()), the host's \(pid), own container \(NSHomeDirectory())")
      probe(pid: pid, file: file, dir: dir, service: service, group: group, address: address) { self.say($0) }
      // T2: the extension makes its own secret in memory and in a container file, and asks the host to try to reach them.
      _ = SecRandomCopyBytes(kSecRandomDefault, 32, self.memory)
      let canary = (0..<32).map { String(format: "%02x", self.memory[$0]) }.joined()
      let ef = URL.documentsDirectory.appending(path: "ext-secret.txt")
      try? Data(("EXT-" + canary).utf8).write(to: ef)
      self.say("T2 the extension's own memory canary \(canary), file \(ef.path)")
      self.host?.extReady(pid: getpid(), address: UInt64(UInt(bitPattern: self.memory)), file: ef.path, dir: NSHomeDirectory())
      DispatchQueue.main.asyncAfter(deadline: .now() + 14) { self.say("I2 loads https://example.com"); self.web.view.load(URLRequest(url: URL(string: "https://example.com/")!)) }
    }
  }
}

@main struct WebExtension: AppExtension {
  @AppExtensionPoint.Bind var boundExtensionPoint: AppExtensionPoint { AppExtensionPoint.Identifier(host: "co.bachar.isohost", name: "web") }
  @AppExtensionSceneBuilder var scenes: some AppExtensionScene {
    PrimitiveAppExtensionScene(id: "web") { Shown(view: Side.it.web.view) } onConnection: { Side.it.accept($0) }
    PrimitiveAppExtensionScene(id: "split") { Shown(view: Side.it.web.view) } onConnection: { Pages.it.accept($0) }
    PrimitiveAppExtensionScene(id: "pages") { Shown(view: Pages.it.frame) } onConnection: { Pages.it.accept($0) }
    PrimitiveAppExtensionScene(id: "plain") { Text("a second scene of pid \(getpid())") } onConnection: { Pages.it.accept($0) }
  }
  var configuration: AppExtensionSceneConfiguration { AppExtensionSceneConfiguration(scenes) }
}
