import ExtensionFoundation
import ExtensionKit
import Security
import SwiftUI

extension AppExtensionPoint {
    @Definition
    static var page: AppExtensionPoint {
        Name("Page")
        UserInterface(true)
    }
}

@main
struct BrowserTestApp: App {
    @StateObject private var test = Test()

    var body: some Scene {
        WindowGroup {
            VStack(spacing: 0) {
                if let identity = test.identity, test.showing {
                    Host(identity: identity, test: test).frame(maxHeight: .infinity)
                }
                List(test.lines, id: \.self) { Text($0).font(.footnote) }.frame(maxHeight: .infinity)
                ShareLink(item: test.lines.joined(separator: "\n")).padding()
            }
            .task { await test.run() }
        }
    }
}

struct Host: UIViewControllerRepresentable {
    let identity: AppExtensionIdentity
    let test: Test

    func makeUIViewController(context: Context) -> EXHostViewController {
        let host = EXHostViewController()
        host.delegate = test
        host.configuration = .init(appExtension: identity, sceneID: sceneName)
        return host
    }

    func updateUIViewController(_ host: EXHostViewController, context: Context) {}
}

/// Runs the steps one after the other, and writes a line for each: "yes" when it is
/// as the plan of the Browser needs, "NO" when not, "--" for a fact.
@MainActor
final class Test: NSObject, ObservableObject, AppSide, EXHostViewControllerDelegate {
    @Published var identity: AppExtensionIdentity?
    @Published var showing = false
    @Published var lines: [String] = []

    private var connection: NSXPCConnection?
    private var loadedPages: [String] = []
    private var asked: [String] = []
    private var ended = false
    private let hers = "https://example.com/"
    private let other = "https://example.org/"

    private func say(_ sign: String, _ line: String) {
        lines.append("\(sign) \(line)")
        print("RESULT \(sign) \(line)")
        fflush(stdout)
        let file = URL.documentsDirectory.appending(path: "results.txt")
        try? (lines.joined(separator: "\n") + "\n").write(to: file, atomically: true, encoding: .utf8)
    }

    private func check(_ holds: Bool, _ line: String) { say(holds ? "yes" : "NO", line) }

    private func wait(_ seconds: Double, until done: () -> Bool) async -> Bool {
        let end = Date().addingTimeInterval(seconds)
        while Date() < end {
            if done() { return true }
            try? await Task.sleep(for: .milliseconds(100))
        }
        return done()
    }

    /// Asks the page's process, and gives nil if it does not answer in 8 seconds.
    private func ask<T: Sendable>(_ question: @escaping (PageSide, @escaping (T) -> Void) -> Void) async -> T? {
        await withCheckedContinuation { (all: CheckedContinuation<T?, Never>) in
            let once = Once(all)
            guard let page = connection?.remoteObjectProxyWithErrorHandler({ _ in once.give(nil) }) as? PageSide else { return once.give(nil) }
            question(page) { once.give($0) }
            DispatchQueue.global().asyncAfter(deadline: .now() + 8) { once.give(nil) }
        }
    }

    func run() async {
        guard lines.isEmpty else { return }
        say("--", "\(UIDevice.current.systemName) \(UIDevice.current.systemVersion), \(ProcessInfo.processInfo.environment["SIMULATOR_DEVICE_NAME"].map { "simulator \($0)" } ?? "a phone")")
        do {
            let found = try await AppExtensionPoint.Monitor(appExtensionPoint: .page).identities
            check(found.count == 1, "1. the app finds its extension: \(found.count)")
            identity = found.first
        } catch {
            return check(false, "1. the app finds its extension: \(error)")
        }
        guard identity != nil else { return }
        showing = true
        guard await wait(20, until: { connection != nil }) else { return check(false, "2. the extension shows its screen: no answer in 20 s") }
        check(true, "2. the extension shows its screen")

        let its: Int32? = await ask { $0.process(reply: $1) }
        check(its != nil && its != getpid(), "3. it runs in a process of its own: \(its.map(String.init) ?? "no answer"), the app in \(getpid())")

        page?.open(hers)
        let came = await wait(30) { !loadedPages.isEmpty }
        check(came, "4. a web view works in it, and shows a page: \(loadedPages.first ?? "no page in 30 s")")
        check(UIApplication.shared.applicationState == .active, "5. the app runs while the page is on the screen")
        try? await Task.sleep(for: .seconds(2))

        asked = []
        page?.run("location.href = '\(other)'")
        let link = await wait(6) { asked.contains("page \(other)") }
        try? await Task.sleep(for: .seconds(3))
        let now: String? = await ask { $0.address(reply: $1) }
        check(link && now == hers, "6. the app is asked for another page, and its no holds: asked \(asked), the page is \(now ?? "no answer")")

        asked = []
        page?.run("var f = document.createElement('iframe'); f.src = '\(other)'; document.body.append(f)")
        let frame = await wait(6) { asked.contains("frame \(other)") }
        check(frame, "7. the app is asked for a frame: \(asked)")

        let key = "browsertest"
        SecItemDelete([kSecClass: kSecClassGenericPassword, kSecAttrAccount: key] as CFDictionary)
        let kept = SecItemAdd([kSecClass: kSecClassGenericPassword, kSecAttrAccount: key, kSecValueData: Data("secret".utf8)] as CFDictionary, nil)
        let read: String? = await ask { $0.readKey(key, reply: $1) }
        check(kept == errSecSuccess && read?.hasPrefix("not read") == true, "8. it cannot read a key of the app: \(read ?? "no answer"); the app kept it with status \(kept)")

        let file: String? = await ask { $0.readFile(URL.documentsDirectory.appending(path: "results.txt").path, reply: $1) }
        check(file?.hasPrefix("not read") == true, "9. it cannot read a file of the app: \(file ?? "no answer")")

        let attested: String? = await ask { $0.attest(reply: $1) }
        check(attested?.hasPrefix("no key") == true, "10. it cannot attest: \(attested ?? "no answer")")

        ended = false
        showing = false
        _ = await wait(5) { ended }
        let after: Int32? = await ask { $0.process(reply: $1) }
        check(!showing, "11. the app takes the page away")
        say("--", "after that the extension \(ended ? "was ended" : "was not reported as ended"), and its process \(after == nil ? "does not answer" : "still answers")")
        say("--", "end")
    }

    private var page: PageSide? { connection?.remoteObjectProxyWithErrorHandler { _ in } as? PageSide }

    // The app's answers.

    nonisolated func may(_ address: String, whole: Bool, reply: @escaping (Bool) -> Void) {
        Task { @MainActor in
            asked.append("\(whole ? "page" : "frame") \(address)")
            reply(address.hasPrefix(hers))
        }
    }

    nonisolated func loaded(_ address: String, title: String) {
        Task { @MainActor in loadedPages.append("\(title), \(address)") }
    }

    nonisolated func failed(_ why: String) {
        Task { @MainActor in say("--", "the web view says: \(why)") }
    }

    func hostViewControllerDidActivate(_ host: EXHostViewController) {
        do {
            let made = try host.makeXPCConnection()
            made.exportedInterface = NSXPCInterface(with: AppSide.self)
            made.exportedObject = self
            made.remoteObjectInterface = NSXPCInterface(with: PageSide.self)
            made.resume()
            connection = made
        } catch {
            say("--", "no connection: \(error)")
        }
    }

    func hostViewControllerWillDeactivate(_ host: EXHostViewController, error: Error?) {
        ended = true
        if let error { say("--", "the extension ended: \(error)") }
    }
}

/// Gives the first value and drops the rest.
final class Once<T>: @unchecked Sendable {
    private var waiting: CheckedContinuation<T?, Never>?
    private let lock = NSLock()
    init(_ waiting: CheckedContinuation<T?, Never>) { self.waiting = waiting }
    func give(_ value: T?) {
        lock.lock(); defer { lock.unlock() }
        waiting?.resume(returning: value)
        waiting = nil
    }
}
