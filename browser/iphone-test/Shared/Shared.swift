import Foundation

/// What the app asks of the page's process.  The names of the two protocols and of
/// the scene are all that the two sides share.
@objc protocol PageSide {
    func open(_ address: String)
    func run(_ script: String)
    func address(reply: @escaping (String) -> Void)
    func process(reply: @escaping (Int32) -> Void)
    /// Tries to read the key that the app keeps under `account`.
    func readKey(_ account: String, reply: @escaping (String) -> Void)
    func readFile(_ path: String, reply: @escaping (String) -> Void)
    func attest(reply: @escaping (String) -> Void)
}

/// What the page's process asks of the app.
@objc protocol AppSide {
    func may(_ address: String, whole: Bool, reply: @escaping (Bool) -> Void)
    func loaded(_ address: String, title: String)
    func failed(_ why: String)
}

let sceneName = "Page"
