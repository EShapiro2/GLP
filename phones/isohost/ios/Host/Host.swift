import ExtensionFoundation
import ExtensionKit
import SwiftUI
import UIKit
import WebKit

extension AppExtensionPoint {
  @Definition static var web: AppExtensionPoint { Name("web"); UserInterface() }
}

/// The host: holds a secret in memory, one in a file and one in the keychain, and shows the view of its own extension.
@MainActor @Observable final class Model: NSObject, HostSide {
  static let it = Model()
  var lines = [String]()
  var asks = false
  let memory = UnsafeMutablePointer<UInt8>.allocate(capacity: 32) // never written anywhere but the screen and the test's own log
  var file = ""
  var group = ""
  let service = "isohost"
  var control: Web?
  let log: FileHandle = {
    let u = URL.documentsDirectory.appending(path: "log.txt"); FileManager.default.createFile(atPath: u.path, contents: nil); return try! FileHandle(forWritingTo: u)
  }()

  nonisolated func say(_ t: String) { DispatchQueue.main.async { self.add("web  " + t) } }
  nonisolated func tap(_ t: String) { DispatchQueue.main.async { self.add("host I8 tap received: \(t)"); self.asks = true } }
  func add(_ t: String) { let s = "\(Date.now.formatted(.iso8601.time(includingFractionalSeconds: true))) \(t)"; lines.append(s); log.write(Data((s + "\n").utf8)) }

  func setup() {
    _ = SecRandomCopyBytes(kSecRandomDefault, 32, memory)
    let canary = (0..<32).map { String(format: "%02x", memory[$0]) }.joined()
    let f = URL.documentsDirectory.appending(path: "secret.txt"); file = f.path; let fs = UUID().uuidString; try! Data(fs.utf8).write(to: f)
    let q: [String: Any] = [kSecClass as String: kSecClassGenericPassword, kSecAttrService as String: service, kSecAttrAccount as String: "secret"]
    SecItemDelete(q as CFDictionary); let ks = UUID().uuidString; var add = q; add[kSecValueData as String] = Data(ks.utf8); add[kSecReturnAttributes as String] = true
    var r: CFTypeRef?; let s = SecItemAdd(add as CFDictionary, &r); group = (r as? [String: Any])?[kSecAttrAccessGroup as String] as? String ?? "?"
    self.add("host pid \(getpid()) \(UIDevice.current.model) \(ProcessInfo.processInfo.operatingSystemVersionString)")
    self.add("host secrets: memory \(canary) file \(fs) keychain \(ks) in group \(group), add \(osstatus(s))")
  }
  func start(_ c: NSXPCConnection) {
    c.exportedInterface = NSXPCInterface(with: HostSide.self); c.exportedObject = self; c.remoteObjectInterface = NSXPCInterface(with: WebSide.self)
    c.interruptionHandler = { DispatchQueue.main.async { self.add("host connection interrupted") } }; c.invalidationHandler = { DispatchQueue.main.async { self.add("host connection invalidated") } }
    c.resume()
    (c.remoteObjectProxyWithErrorHandler { e in DispatchQueue.main.async { self.add("host xpc error \(e)") } } as! WebSide)
      .begin(pid: getpid(), file: file, dir: NSHomeDirectory(), service: service, group: group, address: UInt64(UInt(bitPattern: memory)))
  }
  nonisolated func extReady(pid: Int32, address: UInt64, file: String, dir: String) {
    DispatchQueue.main.async {
      self.add("host --- T2: the host tries to reach the extension's own process \(pid), memory, file and container")
      probe(pid: pid, file: file, dir: dir, service: self.service, group: self.group, address: address) { self.add("T2   " + $0) }
    }
  }
  func cookies() { WKWebsiteDataStore.default().httpCookieStore.getAllCookies { c in self.add("host I9 cookies the host sees: \(c.map { "\($0.domain) \($0.name)=\($0.value)" })") } }
  func runControl() {
    add("host --- C1: the probes and the web view in the host's own process")
    control = Web(say: { t in self.add("C1   " + t) }, tap: { t in self.add("C1   tap \(t)") })
    probe(pid: getpid(), file: file, dir: NSHomeDirectory(), service: service, group: group, address: UInt64(UInt(bitPattern: memory))) { self.add("C1   " + $0) }
  }
}

struct Hosted: UIViewControllerRepresentable {
  let identity: AppExtensionIdentity
  final class Delegate: NSObject, EXHostViewControllerDelegate {
    var c: NSXPCConnection?
    func hostViewControllerDidActivate(_ v: EXHostViewController) {
      Model.it.add("host I1 the extension's view is active")
      do { c = try v.makeXPCConnection(); Model.it.start(c!) } catch { Model.it.add("host I8 no connection: \(error)") }
    }
    func hostViewControllerWillDeactivate(_ v: EXHostViewController, error: Error?) { Model.it.add("host I1 deactivated: \(String(describing: error))") }
  }
  func makeCoordinator() -> Delegate { Delegate() }
  func makeUIViewController(context: Context) -> EXHostViewController { let v = EXHostViewController(); v.delegate = context.coordinator; v.configuration = .init(appExtension: identity, sceneID: "web"); return v }
  func updateUIViewController(_ v: EXHostViewController, context: Context) {}
}

struct Screen: View {
  @State var m = Model.it; @State var identity: AppExtensionIdentity?
  var body: some View {
    VStack {
      ScrollView { Text(m.lines.joined(separator: "\n")).font(.system(size: 8)).textSelection(.enabled).frame(maxWidth: .infinity, alignment: .leading) }
      if let c = m.control { Shown(view: c.view).frame(height: 420).border(.red) }
      else if let identity { Hosted(identity: identity).frame(height: 420).border(.green) }
    }.padding()
    .alert("IsoHost asks: do you consent?", isPresented: $m.asks) { Button("Yes") { m.add("host I8 consent given in the host") } }
    .task {
      m.setup()
      do {
        let monitor = try await AppExtensionPoint.Monitor(appExtensionPoint: .web)
        for _ in 0..<50 where monitor.identities.isEmpty { try await Task.sleep(for: .milliseconds(100)) }
        m.add("host extensions \(monitor.identities.map(\.bundleIdentifier)), unapproved \(monitor.state.unapprovedCount), disabled \(monitor.state.disabledCount)")
        identity = monitor.identities.first { $0.bundleIdentifier.hasSuffix(".web") }
      } catch { m.add("host the extension point failed: \(error)") }
      try? await Task.sleep(for: .seconds(30)); m.cookies(); try? await Task.sleep(for: .seconds(2)); m.runControl(); try? await Task.sleep(for: .seconds(8)); m.cookies()
    }
  }
}

@main struct IsoHost: App { var body: some Scene { WindowGroup {
  // No argument: p6.  "fetch": p7's pages.  "split": two web views in two extensions.  "twice": one extension shown twice.
  let a = CommandLine.arguments.dropFirst().first ?? ""
  if a == "fetch" { PagesScreen() } else if a == "split" || a == "twice" { SplitScreen(twice: a == "twice") } else { Screen() }
} } }
