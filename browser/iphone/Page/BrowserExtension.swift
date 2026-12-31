import ExtensionFoundation
import ExtensionKit
import SwiftUI

/// The Browser on an iPhone, from iOS 26: an extension of the App, in a process and a
/// sandbox of its own.  The App shows its screen, and it ends with the App.
@main
struct BrowserExtension: AppExtension {
    // The build of an App writes its own id here: the compiler takes only a literal.
    @AppExtensionPoint.Bind
    var extensionPoint: AppExtensionPoint {
        AppExtensionPoint.Identifier(host: "com.eshapiro.browserhost", name: "Browser")
    }

    var configuration: AppExtensionSceneConfiguration {
        AppExtensionSceneConfiguration(BrowserScene())
    }
}

struct BrowserScene: AppExtensionScene {
    private let browser = Browser()

    var body: some AppExtensionScene {
        PrimitiveAppExtensionScene(id: Link.scene) {
            BrowserView(browser: browser)
        } onConnection: { connection in
            browser.take(connection)
            return true
        }
    }
}

struct BrowserView: View {
    @ObservedObject var browser: Browser

    var body: some View {
        if let screen = browser.screen { ScreenView(screen: screen) } else { Color.white.ignoresSafeArea() }
    }
}

/// The screen of the connection that the App has now.
final class Browser: ObservableObject {
    @Published var screen: Screen?

    func take(_ connection: NSXPCConnection) {
        let side = Side(self, connection)
        connection.exportedInterface = NSXPCInterface(with: BrowserSide.self)
        connection.exportedObject = side
        connection.remoteObjectInterface = NSXPCInterface(with: AppSide.self)
        connection.invalidationHandler = { side.end() }
        connection.interruptionHandler = { side.end() }
        connection.resume()
    }

    private final class Side: NSObject, BrowserSide {
        private let browser: Browser
        private weak var connection: NSXPCConnection?
        private var screen: Screen?

        init(_ browser: Browser, _ connection: NSXPCConnection) {
            self.browser = browser
            self.connection = connection
        }

        func open(_ address: String, friend: String?, strict: Bool, name: String, icon: Data?, help: String?, ask: String?) {
            DispatchQueue.main.async { [self] in
                guard screen == nil else { return }
                let look = Look(name: name, icon: icon.flatMap(UIImage.init(data:)), help: help, ask: ask)
                screen = Screen(look: look, strict: strict, gate: Gate(friend: friend, allows: may, page: page), end: tell)
                browser.screen = screen
                screen?.open(address)
            }
        }

        /// With no App to answer, nothing opens.
        private func may(_ address: String, answer: @escaping (Bool) -> Void) {
            let app = connection?.remoteObjectProxyWithErrorHandler { _ in answer(false) } as? AppSide
            guard let app else { return answer(false) }
            app.may(address, reply: answer)
        }

        private func page(_ path: String, answer: @escaping (String?) -> Void) {
            let app = connection?.remoteObjectProxyWithErrorHandler { _ in answer(nil) } as? AppSide
            guard let app else { return answer(nil) }
            app.page(path, reply: answer)
        }

        private func tell(_ how: End) {
            let app = connection?.remoteObjectProxyWithErrorHandler { _ in } as? AppSide
            switch how {
            case .back: app?.back()
            case .help: app?.help()
            case .ask(let address): app?.request(address)
            }
        }

        func end() {
            DispatchQueue.main.async { [self] in
                screen?.close()
                if browser.screen === screen { browser.screen = nil }
                screen = nil
            }
        }
    }
}
