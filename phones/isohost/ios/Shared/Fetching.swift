import Foundation
import Security

/// p7.  What the host asks of a web view's process, and what that process asks of the host.
@objc protocol PageSide {
  /// Loads one page in a new web view.  `mode` is direct, shut (the web view's own http and https are blocked) rewrite (shut, and the App rewrites the addresses) or shim (rewrite, with WebSockets blocked and pages/shim.js in every frame), or shim-src (shim, and the addresses scripts give to elements turned as well).  p9 puts the App's policy on the HTML: bare and bare-meta (shut, with the policy as a header or a tag), connect (shut, with its first part alone), policy and meta (shim, with the policy as a header or a tag), wide (shim, with a policy that lets a page ask the App and read what it made itself, on every answer).  Answers with what the page got, as JSON, and a picture.
  func load(mode: String, name: String, url: String, wait: Int, collect: String, shim: String, reply: @escaping (Data, Data) -> Void)
  /// Makes this process's own secrets and answers where they are: pid, container, file, keychain service and group, address in memory.
  func describe(reply: @escaping (Data) -> Void)
  /// Tries to reach another process's secrets, named as describe answers them.
  func reach(_ other: Data, reply: @escaping (String) -> Void)
  func cookies(reply: @escaping (String) -> Void)
}
@objc protocol FetchSide { func fetch(_ request: Data, body: Data?, reply: @escaping (Data, Data) -> Void); func tapped(_ text: String) }

/// The processor time of this process, in ms, and its memory, in KB.
func usage() -> (Int, Int) {
  var u = rusage(); getrusage(RUSAGE_SELF, &u)
  var i = task_vm_info_data_t(); var n = mach_msg_type_number_t(MemoryLayout<task_vm_info_data_t>.size / MemoryLayout<natural_t>.size)
  _ = withUnsafeMutablePointer(to: &i) { $0.withMemoryRebound(to: integer_t.self, capacity: Int(n)) { task_info(mach_task_self_, task_flavor_t(TASK_VM_INFO), $0, &n) } }
  return (Int(u.ru_utime.tv_sec + u.ru_stime.tv_sec) * 1000 + Int(u.ru_utime.tv_usec + u.ru_stime.tv_usec) / 1000, Int(i.phys_footprint / 1024))
}
func json(_ o: Any) -> Data { try! JSONSerialization.data(withJSONObject: o) }
func object(_ d: Data) -> [String: Any] { (try? JSONSerialization.jsonObject(with: d)) as? [String: Any] ?? [:] }
