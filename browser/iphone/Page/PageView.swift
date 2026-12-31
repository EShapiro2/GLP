import UIKit
import WebKit

/// The App, which decides each page.  The Browser knows no reason for its answer.
typealias Gate = (_ address: String, _ answer: @escaping (Bool) -> Void) -> Void

@MainActor
protocol PageEvents: AnyObject {
    /// The page at `address` is on the screen.
    func shown(_ address: String)

    /// The page at `address` was not allowed, and is not opened.
    func refused(_ address: String)

    /// The page at `address` did not load, or the engine ended.
    func failed(_ address: String?)

    /// The page at `address` was not allowed, and took the view: close it.
    func lost(_ address: String)
}

/// The phone's web view, which asks `gate` for each page before it opens: a link, a
/// redirect, a form, a new window and a frame each open a page.  A part that is no
/// page, as a picture or a script, loads from any site, which gets and sets no cookie.
/// What the pages stored is in memory only, and goes with the view.
final class PageView: WKWebView, WKNavigationDelegate, WKUIDelegate {
    private let strict: Bool
    private let gate: Gate
    private weak var events: PageEvents?

    /// The sites of which the App allowed a page in this view.
    private var allowed: Set<String> = []

    init(strict: Bool, gate: @escaping Gate, events: PageEvents) {
        self.strict = strict
        self.gate = gate
        self.events = events
        let setup = WKWebViewConfiguration()
        setup.websiteDataStore = .nonPersistent()
        setup.preferences.javaScriptCanOpenWindowsAutomatically = false
        // A film stays in the page, so it ends with it.
        setup.allowsInlineMediaPlayback = true
        setup.allowsPictureInPictureMediaPlayback = false
        setup.allowsAirPlayForMediaPlayback = false
        setup.dataDetectorTypes = []
        if strict {
            setup.userContentController.addUserScript(
                WKUserScript(source: Self.rule, injectionTime: .atDocumentStart, forMainFrameOnly: false))
        }
        super.init(frame: .zero, configuration: setup)
        navigationDelegate = self
        uiDelegate = self
        allowsLinkPreview = false
    }

    required init?(coder: NSCoder) { nil }

    func open(_ address: String) {
        guard let url = URL(string: address) else { return events?.failed(address) ?? () }
        load(URLRequest(url: url))
    }

    /// Ends the view, with what its pages stored.
    func close() {
        events = nil
        stopLoading()
        navigationDelegate = nil
        uiDelegate = nil
        configuration.websiteDataStore.removeData(
            ofTypes: WKWebsiteDataStore.allWebsiteDataTypes(), modifiedSince: .distantPast) {}
        load(URLRequest(url: URL(string: "about:blank")!))
    }

    private func may(_ address: String, _ answer: @escaping @MainActor (Bool) -> Void) {
        guard address.hasPrefix("https://") else { return answer(false) }
        gate(address) { yes in DispatchQueue.main.async { answer(yes) } }
    }

    // Each page, before it opens: also a redirect, a form and a page in a frame.
    func webView(_ webView: WKWebView, decidePolicyFor action: WKNavigationAction,
                 decisionHandler: @escaping @MainActor (WKNavigationActionPolicy) -> Void) {
        let request = action.request
        guard let url = request.url, !action.shouldPerformDownload else { return decisionHandler(.cancel) }
        let address = url.absoluteString
        if let frame = action.targetFrame, !frame.isMainFrame {
            // A frame with no address of the web has what its page wrote in it.
            if ["about", "data", "blob"].contains(url.scheme) { return decisionHandler(.allow) }
            if strict { return decisionHandler(.cancel) }
            return may(address) { decisionHandler($0 ? .allow : .cancel) }
        }
        if address == "about:blank" { return decisionHandler(.allow) }
        may(address) { [weak self] yes in
            guard let self, events != nil else { return decisionHandler(.cancel) }
            guard yes else {
                decisionHandler(.cancel)
                return refuse(address)
            }
            allowed.insert(url.host() ?? "")
            // A new window opens in this view.  A link to another site opens as a page of
            // the Browser's, since the phone opens a link in the app of its site.
            let leaves = action.navigationType == .linkActivated && url.host() != self.url?.host()
            if request.httpMethod == "GET" && (action.targetFrame == nil || leaves) {
                decisionHandler(.cancel)
                load(request)
            } else {
                decisionHandler(action.targetFrame == nil ? .cancel : .allow)
            }
        }
    }

    /// A page that is not allowed at http may be allowed at https.
    private func refuse(_ address: String) {
        guard address.hasPrefix("http://") else { return events?.refused(address) ?? () }
        let secure = "https://" + address.dropFirst("http://".count)
        may(secure) { [weak self] yes in
            if yes { self?.open(secure) } else { self?.events?.refused(address) }
        }
    }

    // A file that is no page is not loaded.
    func webView(_ webView: WKWebView, decidePolicyFor response: WKNavigationResponse,
                 decisionHandler: @escaping @MainActor (WKNavigationResponsePolicy) -> Void) {
        decisionHandler(response.canShowMIMEType ? .allow : .cancel)
    }

    // The address of the page that takes the view, whatever led to it.
    func webView(_ webView: WKWebView, didCommit navigation: WKNavigation!) {
        guard let url, url.absoluteString != "about:blank" else { return }
        if url.scheme == "https", allowed.contains(url.host() ?? "") {
            events?.shown(url.absoluteString)
        } else {
            stopLoading()
            events?.lost(url.absoluteString)
        }
    }

    func webView(_ webView: WKWebView, didFinish navigation: WKNavigation!) {
        if let url, url.absoluteString != "about:blank" { events?.shown(url.absoluteString) }
    }

    func webView(_ webView: WKWebView, didFailProvisionalNavigation navigation: WKNavigation!, withError error: Error) {
        let error = error as NSError
        // The page was stopped by another page, or by the answers above.
        if error.domain == NSURLErrorDomain && error.code == NSURLErrorCancelled { return }
        if error.domain == "WebKitErrorDomain" { return }
        events?.failed((error.userInfo[NSURLErrorFailingURLErrorKey] as? URL)?.absoluteString)
    }

    func webViewWebContentProcessDidTerminate(_ webView: WKWebView) { events?.failed(url?.absoluteString) }

    // The phone's camera, microphone, movement and files are not for a page.
    func webView(_ webView: WKWebView, requestMediaCapturePermissionFor origin: WKSecurityOrigin,
                 initiatedByFrame frame: WKFrameInfo, type: WKMediaCaptureType,
                 decisionHandler: @escaping @MainActor (WKPermissionDecision) -> Void) { decisionHandler(.deny) }

    func webView(_ webView: WKWebView, requestDeviceOrientationAndMotionPermissionFor origin: WKSecurityOrigin,
                 initiatedByFrame frame: WKFrameInfo,
                 decisionHandler: @escaping @MainActor (WKPermissionDecision) -> Void) { decisionHandler(.deny) }

    @available(iOS 18.4, *)
    func webView(_ webView: WKWebView, runOpenPanelWith parameters: WKOpenPanelParameters,
                 initiatedByFrame frame: WKFrameInfo,
                 completionHandler: @escaping @MainActor ([URL]?) -> Void) { completionHandler(nil) }

    // A long press on a link or a picture, and the menu on selected text, lead to no other app.
    func webView(_ webView: WKWebView, contextMenuConfigurationForElement element: WKContextMenuElementInfo,
                 completionHandler: @escaping @MainActor (UIContextMenuConfiguration?) -> Void) { completionHandler(nil) }

    override func canPerformAction(_ action: Selector, withSender sender: Any?) -> Bool {
        let own = [#selector(copy(_:)), #selector(cut(_:)), #selector(paste(_:)), #selector(select(_:)), #selector(selectAll(_:))]
        return own.contains(action) && super.canPerformAction(action, withSender: sender)
    }

    override func buildMenu(with builder: UIMenuBuilder) {
        super.buildMenu(with: builder)
        for menu in [UIMenu.Identifier.lookup, .share, .learn] { builder.remove(menu: menu) }
    }

    /// Puts the rule in a page, as a Content Security Policy, before the page loads.
    /// The same rule is in the Browser on Android (PageView.kt).
    private static let rule = """
    (function () {
      var html = 'http://www.w3.org/1999/xhtml', root = document.documentElement;
      if (!root) return;
      var head = document.createElementNS(html, 'head'), meta = document.createElementNS(html, 'meta');
      meta.setAttribute('http-equiv', 'Content-Security-Policy');
      meta.setAttribute('content', "frame-src data: blob:; object-src data: blob:; form-action 'self'");
      head.appendChild(meta);
      root.insertBefore(head, root.firstChild);
      root.removeChild(head);
    })();
    """
}
