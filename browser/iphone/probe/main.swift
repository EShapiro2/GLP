import AppKit
import WebKit

/// Which way of giving a friend's page to the engine shows it.  It runs on a Mac,
/// whose engine is the iPhone's, and each way takes a few seconds.  It is no part of the Browser.
final class Pages: NSObject, WKURLSchemeHandler {
    let headers: [String: String], late: Bool
    init(_ headers: [String: String], late: Bool) { self.headers = headers; self.late = late }

    func webView(_ webView: WKWebView, start task: any WKURLSchemeTask) {
        print("  asked", task.request.url?.absoluteString ?? "none", "of", task.request.mainDocumentURL?.absoluteString ?? "none")
        let give = { [headers] in
            task.didReceive(HTTPURLResponse(url: task.request.url!, statusCode: 200, httpVersion: nil, headerFields: headers)!)
            task.didReceive(Data("<body style='background:#0a0'><p>words</p>".utf8))
            task.didFinish()
        }
        if late { DispatchQueue.main.asyncAfter(deadline: .now() + 0.2, execute: give) } else { give() }
    }

    func webView(_ webView: WKWebView, stop task: any WKURLSchemeTask) { print("  stopped") }
}

final class Watch: NSObject, WKNavigationDelegate {
    func webView(_ w: WKWebView, decidePolicyFor r: WKNavigationResponse, decisionHandler: @escaping @MainActor (WKNavigationResponsePolicy) -> Void) {
        print("  response", r.response.mimeType ?? "none", r.canShowMIMEType)
        decisionHandler(r.canShowMIMEType ? .allow : .cancel)
    }
    func webView(_ w: WKWebView, didCommit n: WKNavigation!) { print("  commit", w.url?.absoluteString ?? "none") }
    func webView(_ w: WKWebView, didFinish n: WKNavigation!) { print("  finish") }
    func webView(_ w: WKWebView, didFail n: WKNavigation!, withError e: Error) { print("  fail", e as NSError) }
    func webView(_ w: WKWebView, didFailProvisionalNavigation n: WKNavigation!, withError e: Error) { print("  fail early", e as NSError) }
    func webViewWebContentProcessDidTerminate(_ w: WKWebView) { print("  the engine ended") }
}

let html = ["Content-Type": "text/html; charset=utf-8"]
let parts = "default-src 'none'; style-src 'unsafe-inline'; img-src data:"
func with(_ rule: String) -> [String: String] { html.merging(["Content-Security-Policy": rule]) { $1 } }
let full = with("sandbox; " + parts).merging(["X-DNS-Prefetch-Control": "off", "Referrer-Policy": "no-referrer", "Cache-Control": "no-store"]) { $1 }
/// A name, the headers, the scheme and address, whether the page comes late, and whether its scripts are off.
let ways: [(String, [String: String], String, Bool, Bool)] = [
    ("no rule", html, "friend://page/", true, false),
    ("the Browser's", full, "friend://page/", true, false),
    ("the Browser's, at once", full, "friend://page/", false, false),
    ("sandbox alone", with("sandbox"), "friend://page/", true, false),
    ("sandbox allow-same-origin", with("sandbox allow-same-origin; " + parts), "friend://page/", true, false),
    ("no sandbox", with(parts), "friend://page/", true, false),
    ("no sandbox, scripts off", with(parts), "friend://page/", true, true),
    ("the Browser's, scripts off", full, "friend://page/", true, true),
    ("the Browser's, a longer address", full, "friend://page/a", true, false),
]

@MainActor func green(_ view: WKWebView) async -> String {
    guard let image = try? await view.takeSnapshot(configuration: nil), let data = image.tiffRepresentation,
          let bits = NSBitmapImageRep(data: data), let c = bits.colorAt(x: bits.pixelsWide / 2, y: bits.pixelsHigh / 2) else { return "no picture" }
    return c.greenComponent > c.redComponent + 0.2 ? "SHOWN" : "BLANK"
}

NSApplication.shared.setActivationPolicy(.regular)
Task { @MainActor in
    for (name, headers, address, late, off) in ways {
        print(name)
        let setup = WKWebViewConfiguration()
        setup.websiteDataStore = .nonPersistent()
        setup.defaultWebpagePreferences.allowsContentJavaScript = !off
        setup.setURLSchemeHandler(Pages(headers, late: late), forURLScheme: "friend")
        let window = NSWindow(contentRect: .init(x: 0, y: 0, width: 300, height: 300), styleMask: [.titled], backing: .buffered, defer: false)
        let view = WKWebView(frame: window.contentView!.bounds, configuration: setup), watch = Watch()
        view.navigationDelegate = watch
        window.contentView = view
        window.orderFrontRegardless()
        view.load(URLRequest(url: URL(string: address)!))
        try? await Task.sleep(for: .seconds(3))
        print("  " + (await green(view)))
        window.orderOut(nil)
    }
    exit(0)
}
NSApplication.shared.run()
