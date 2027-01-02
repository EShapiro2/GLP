import Foundation
import Security
import WebKit
import SwiftUI

/// What the host tells the web view's process: where its secrets are, as a worst-case attacker would know.
@objc protocol HostSide { func say(_ text: String); func tap(_ text: String); func extReady(pid: Int32, address: UInt64, file: String, dir: String) }
@objc protocol WebSide { func begin(pid: Int32, file: String, dir: String, service: String, group: String, address: UInt64) }

func osstatus(_ s: OSStatus) -> String { "\(s) (\(SecCopyErrorMessageString(s, nil) as String? ?? "?"))" }

/// The probes I4 to I7, run in whichever process calls them.
func probe(pid: Int32, file: String, dir: String, service: String, group: String, address: UInt64, say: (String) -> Void) {
  func why() -> String { "errno \(errno) (\(String(cString: strerror(errno))))" }
  let fd = open(file, O_RDONLY)
  if fd < 0 { say("I4 open the secret file refused: \(why())") } else {
    var b = [UInt8](repeating: 0, count: 200); let n = read(fd, &b, 200); close(fd)
    say(n < 0 ? "I4 read refused: \(why())" : "I4 READ the secret file: \(String(decoding: b.prefix(n), as: UTF8.self))")
  }
  if let d = opendir(dir) { var names = [String](); while let e = readdir(d) { names.append(withUnsafePointer(to: &e.pointee.d_name) { $0.withMemoryRebound(to: CChar.self, capacity: 256) { String(cString: $0) } }) }; closedir(d); say("I5 LISTED the container: \(names)") }
  else { say("I5 list the container refused: \(why())") }
  for g in [nil, group] as [String?] {
    var q: [String: Any] = [kSecClass as String: kSecClassGenericPassword, kSecAttrService as String: service, kSecAttrAccount as String: "secret", kSecReturnData as String: true]
    if let g { q[kSecAttrAccessGroup as String] = g }
    var r: CFTypeRef?; let s = SecItemCopyMatching(q as CFDictionary, &r)
    say("I6 keychain, group \(g ?? "not named"): " + (s == errSecSuccess ? "READ \(String(decoding: r as! Data, as: UTF8.self))" : osstatus(s)))
  }
  // task_for_pid is looked up by name: Apple's headers for iOS declare it unavailable to some callers.
  typealias TFP = @convention(c) (mach_port_t, Int32, UnsafeMutablePointer<mach_port_t>) -> kern_return_t
  typealias READ = @convention(c) (mach_port_t, UInt64, UInt64, UInt64, UnsafeMutablePointer<UInt64>) -> kern_return_t
  let lib = dlopen(nil, RTLD_NOW)
  func text(_ k: kern_return_t) -> String { "\(k) (\(String(cString: mach_error_string(k))))" }
  var task: mach_port_t = 0
  if let f = dlsym(lib, "task_for_pid") {
    let k = unsafeBitCast(f, to: TFP.self)(mach_task_self_, pid, &task); say("I7 task_for_pid(\(pid)): \(text(k)) port \(task)")
    if pid == getpid() { task = mach_task_self_ }
    if let g = dlsym(lib, "mach_vm_read_overwrite") {
      var b = [UInt8](repeating: 0, count: 32); var n: UInt64 = 0
      let k = b.withUnsafeMutableBytes { unsafeBitCast(g, to: READ.self)(task, address, 32, UInt64(UInt(bitPattern: $0.baseAddress!)), &n) }
      say("I7 read 32 bytes of the target's memory at \(String(address, radix: 16)): \(text(k))" + (k == 0 ? " READ \(b.map { String(format: "%02x", $0) }.joined())" : ""))
    }
  } else { say("I7 task_for_pid is not there") }
  // The same address in the caller's own address space: it holds no secret, unless the caller is the host.
  if let f = dlsym(lib, "proc_pidinfo") {
    typealias PI = @convention(c) (Int32, Int32, UInt64, UnsafeMutableRawPointer?, Int32) -> Int32
    var b = [UInt8](repeating: 0, count: 512); errno = 0; let n = unsafeBitCast(f, to: PI.self)(pid, 4, 0, &b, 512); say("I7 proc_pidinfo(PROC_PIDTASKINFO): \(n) bytes, \(why())")
  } else { say("I7 proc_pidinfo is not there") }
}

/// The web view, used by the extension and, as the control, by the host in its own process.
final class Web: NSObject, WKNavigationDelegate, WKScriptMessageHandler {
  let view: WKWebView; let say: (String) -> Void, tap: (String) -> Void
  init(say: @escaping (String) -> Void, tap: @escaping (String) -> Void) {
    self.say = say; self.tap = tap
    view = WKWebView(frame: .zero, configuration: WKWebViewConfiguration()); super.init()
    view.configuration.userContentController.add(self, name: "iso"); view.navigationDelegate = self
    view.isInspectable = true
    let h = try! String(contentsOf: Bundle.main.url(forResource: "page", withExtension: "html")!, encoding: .utf8)
    say("I2 WKWebView made"); view.loadHTMLString(h, baseURL: URL(string: "https://isohost.test/"))
  }
  func userContentController(_ c: WKUserContentController, didReceive m: WKScriptMessage) { let s = "\(m.body)"; if s.hasPrefix("tap") { tap(s) } else { say("I2 page says: \(s)") } }
  func webView(_ w: WKWebView, didFinish n: WKNavigation!) {
    say("I2 page finished: \(w.url?.absoluteString ?? "?") title \(w.title ?? "?")")
    w.configuration.websiteDataStore.httpCookieStore.getAllCookies { c in self.say("I9 cookies of this process's web view: \(c.map { "\($0.domain) \($0.name)=\($0.value)" })") }
  }
  func webView(_ w: WKWebView, didFail n: WKNavigation!, withError e: Error) { say("I2 failed: \(e)") }
  func webView(_ w: WKWebView, didFailProvisionalNavigation n: WKNavigation!, withError e: Error) { say("I2 failed to load: \(e)") }
  func webViewWebContentProcessDidTerminate(_ w: WKWebView) { say("I2 the web content process ended") }
}

struct Shown: UIViewRepresentable { let view: UIView; func makeUIView(context: Context) -> UIView { view }; func updateUIView(_ v: UIView, context: Context) {} }
