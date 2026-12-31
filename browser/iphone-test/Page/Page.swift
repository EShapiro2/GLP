import DeviceCheck
import ExtensionFoundation
import ExtensionKit
import Security
import SwiftUI
import WebKit

/// The Browser as an extension of the app: a web view in a process of its own.
@main
struct PageExtension: AppExtension {
    @AppExtensionPoint.Bind
    var extensionPoint: AppExtensionPoint {
        AppExtensionPoint.Identifier(host: "com.eshapiro.browsertest", name: "Page")
    }

    var configuration: AppExtensionSceneConfiguration {
        AppExtensionSceneConfiguration(PageScene())
    }
}

struct PageScene: AppExtensionScene {
    let page = Page()

    var body: some AppExtensionScene {
        PrimitiveAppExtensionScene(id: sceneName) {
            WebScreen(page: page).ignoresSafeArea()
        } onConnection: { connection in
            connection.exportedInterface = NSXPCInterface(with: PageSide.self)
            connection.exportedObject = page
            connection.remoteObjectInterface = NSXPCInterface(with: AppSide.self)
            page.connection = connection
            connection.resume()
            return true
        }
    }
}

struct WebScreen: UIViewRepresentable {
    let page: Page
    func makeUIView(context: Context) -> WKWebView { page.web }
    func updateUIView(_ view: WKWebView, context: Context) {}
}

final class Page: NSObject, PageSide, WKNavigationDelegate {
    var connection: NSXPCConnection?

    lazy var web: WKWebView = {
        let web = WKWebView(frame: .zero)
        web.navigationDelegate = self
        return web
    }()

    private var app: AppSide? {
        connection?.remoteObjectProxyWithErrorHandler { _ in } as? AppSide
    }

    func open(_ address: String) {
        DispatchQueue.main.async { URL(string: address).map { _ = self.web.load(URLRequest(url: $0)) } }
    }

    func run(_ script: String) {
        DispatchQueue.main.async { self.web.evaluateJavaScript(script, completionHandler: nil) }
    }

    func address(reply: @escaping (String) -> Void) {
        DispatchQueue.main.async { reply(self.web.url?.absoluteString ?? "") }
    }

    func process(reply: @escaping (Int32) -> Void) { reply(getpid()) }

    func readKey(_ account: String, reply: @escaping (String) -> Void) {
        var found: CFTypeRef?
        let status = SecItemCopyMatching([
            kSecClass: kSecClassGenericPassword, kSecAttrAccount: account, kSecReturnData: true,
        ] as CFDictionary, &found)
        reply(status == errSecSuccess ? "read" : "not read, status \(status)")
    }

    func readFile(_ path: String, reply: @escaping (String) -> Void) {
        do {
            _ = try Data(contentsOf: URL(fileURLWithPath: path))
            reply("read")
        } catch {
            reply("not read, \((error as NSError).domain) \((error as NSError).code)")
        }
    }

    func attest(reply: @escaping (String) -> Void) {
        DCAppAttestService.shared.generateKey { key, error in
            reply(key == nil ? "no key, \(error.map { "\(($0 as NSError).domain) \(($0 as NSError).code)" } ?? "")" : "a key")
        }
    }

    // Each page, also in a frame and after a redirect, waits for the app's answer.
    func webView(_ webView: WKWebView, decidePolicyFor action: WKNavigationAction,
                 decisionHandler: @escaping @MainActor (WKNavigationActionPolicy) -> Void) {
        guard let address = action.request.url?.absoluteString, address != "about:blank" else { return decisionHandler(.allow) }
        let asked = connection?.remoteObjectProxyWithErrorHandler { _ in
            DispatchQueue.main.async { decisionHandler(.cancel) }
        } as? AppSide
        guard let asked else { return decisionHandler(.cancel) }
        asked.may(address, whole: action.targetFrame?.isMainFrame ?? true) { yes in
            DispatchQueue.main.async { decisionHandler(yes ? .allow : .cancel) }
        }
    }

    func webView(_ webView: WKWebView, didFinish navigation: WKNavigation!) {
        app?.loaded(webView.url?.absoluteString ?? "", title: webView.title ?? "")
    }

    func webView(_ webView: WKWebView, didFailProvisionalNavigation navigation: WKNavigation!, withError error: Error) {
        app?.failed(error.localizedDescription)
    }

    func webViewWebContentProcessDidTerminate(_ webView: WKWebView) { app?.failed("the web content process ended") }
}
