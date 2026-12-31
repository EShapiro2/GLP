import ExtensionFoundation
import ExtensionKit
import UIKit

@available(iOS 26, *)
extension AppExtensionPoint {
    @Definition
    static var browser: AppExtensionPoint {
        Name("Browser")
        UserInterface(true)
    }
}

/// The App's half of the link: it holds the sites, shows the Browser over its own
/// screen, answers for each page, and closes the Browser when a site it showed is gone.
/// The App runs all the while, since it is the App that shows the Browser.
@available(iOS 26, *)
@MainActor
final class Opener: NSObject, EXHostViewControllerDelegate {
    /// How the Browser ended: at the way back, at the sign for help, or with a request
    /// for `site`, by a page at `address`.
    enum Ended {
        case back
        case help
        case request(site: String, address: String)
    }

    /// The website of the friend `name`.  `read` fetches from the friend the page under a
    /// path, HTML, or gives nil for no page.
    struct Website {
        let name: String
        let read: (_ path: String) async -> String?
    }

    private var website: Website?
    private let ended: (Ended) -> Void
    private var sites = Sites([])

    /// The sites of which a page was allowed since the Browser opened; nil when it is not open.
    private var asked: Set<String>?
    private var host: EXHostViewController?
    private var connection: NSXPCConnection?
    private var first: ((BrowserSide) -> Void)?

    init(ended: @escaping (Ended) -> Void) { self.ended = ended }

    /// The sites are `names` now.
    func take(_ names: [String]) {
        sites = Sites(names)
        if let asked, !asked.isSubset(of: sites.names) { close() }
    }

    /// The Browser in this App.
    private func browser() async -> AppExtensionIdentity? {
        try? await AppExtensionPoint.Monitor(appExtensionPoint: .browser).identities.first
    }

    func installed() async -> Bool { await browser() != nil }

    /// Opens the page at `address` over `screen`, and gives whether it did: the page is
    /// of one of the sites, and the Browser is there.  `help` and `ask` are the words of
    /// the Browser's two buttons, nil for a button that is not there.
    func open(_ address: String, over screen: UIViewController, name: String, icon: Data?,
              help: String?, ask: String?, strict: Bool = true) async -> Bool {
        guard asked == nil, sites.allows(address), let site = Sites.hostOf(address) else { return false }
        asked = [site]
        guard let identity = await browser(), asked != nil, sites.allows(address) else {
            asked = nil
            return false
        }
        show(identity, over: screen) { $0.open(address, friend: nil, strict: strict, name: name, icon: icon, help: help, ask: ask) }
        return true
    }

    /// Opens the page under `path` of `website` over `screen`, and gives whether it did:
    /// the Browser is there.
    func open(_ website: Website, path: String, over screen: UIViewController, name: String, icon: Data?,
              help: String?, ask: String?, strict: Bool = true) async -> Bool {
        guard asked == nil else { return false }
        asked = []
        guard let identity = await browser(), asked != nil else {
            asked = nil
            return false
        }
        self.website = website
        let address = Link.website + (path.addingPercentEncoding(withAllowedCharacters: .urlPathAllowed) ?? "")
        show(identity, over: screen) { $0.open(address, friend: website.name, strict: strict, name: name, icon: icon, help: help, ask: ask) }
        return true
    }

    private func show(_ identity: AppExtensionIdentity, over screen: UIViewController, first: @escaping (BrowserSide) -> Void) {
        let host = EXHostViewController()
        host.delegate = self
        host.configuration = .init(appExtension: identity, sceneID: Link.scene)
        host.view.backgroundColor = .white
        // Over the App's screen, and not in its place: an App whose screen is taken away
        // is told that it is out of sight, and stops.
        host.modalPresentationStyle = .overFullScreen
        self.first = first
        self.host = host
        screen.present(host, animated: true)
        // A Browser that does not start leaves nobody before an empty screen.
        DispatchQueue.main.asyncAfter(deadline: .now() + 15) { [weak self, weak host] in
            guard let self, let host, self.host === host, connection == nil else { return }
            end(.back)
        }
    }

    /// Takes the Browser off the screen.
    func close() { end(.back) }

    private func end(_ how: Ended) {
        guard asked != nil else { return }
        asked = nil
        website = nil
        first = nil
        let host = host
        self.host = nil
        connection?.invalidate()
        connection = nil
        if let host, host.presentingViewController != nil {
            host.dismiss(animated: true) { [ended] in ended(how) }
        } else {
            ended(how)
        }
    }

    func hostViewControllerDidActivate(_ host: EXHostViewController) {
        guard host === self.host, connection == nil, let made = try? host.makeXPCConnection() else { return }
        made.exportedInterface = NSXPCInterface(with: AppSide.self)
        made.exportedObject = Answers(self, host)
        made.remoteObjectInterface = NSXPCInterface(with: BrowserSide.self)
        made.resume()
        connection = made
        if let browser = made.remoteObjectProxyWithErrorHandler({ _ in }) as? BrowserSide { first?(browser) }
        first = nil
    }

    // The phone may end the Browser at any time.
    func hostViewControllerWillDeactivate(_ host: EXHostViewController, error: Error?) {
        if host === self.host { end(.back) }
    }

    /// The App's answers to the Browser in `host`, and to no Browser that was before it.
    private final class Answers: NSObject, AppSide, @unchecked Sendable {
        private weak var opener: Opener?
        private weak var host: EXHostViewController?

        init(_ opener: Opener, _ host: EXHostViewController) {
            self.opener = opener
            self.host = host
        }

        private func now(_ act: @escaping @MainActor (Opener?) -> Void) {
            DispatchQueue.main.async { [self] in
                act(host != nil && opener?.host === host ? opener : nil)
            }
        }

        func may(_ address: String, reply: @escaping (Bool) -> Void) {
            now { opener in
                guard let opener, opener.sites.allows(address), let site = Sites.hostOf(address) else { return reply(false) }
                opener.asked?.insert(site)
                reply(true)
            }
        }

        func page(_ path: String, reply: @escaping (String?) -> Void) {
            now { opener in
                guard let website = opener?.website else { return reply(nil) }
                Task { reply(await website.read(path)) }
            }
        }

        func back() { now { $0?.end(.back) } }
        func help() { now { $0?.end(.help) } }
        func request(_ address: String) {
            now { $0?.end(Sites.hostOf(address).map { .request(site: $0, address: address) } ?? .back) }
        }
    }
}
