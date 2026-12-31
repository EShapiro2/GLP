import Flutter
import UIKit

/// The `Opener` for the App's Dart, over the channel `grassroots/browser`: the calls
/// are those of the Browser on Android (BrowserChannel.kt).  Before iOS 26 the phone
/// has no Browser.
@MainActor
final class BrowserChannel {
    private let channel: FlutterMethodChannel
    private let screen: () -> UIViewController?
    private var opener: Any?

    init(messenger: FlutterBinaryMessenger, screen: @escaping () -> UIViewController?) {
        channel = FlutterMethodChannel(name: "grassroots/browser", binaryMessenger: messenger)
        self.screen = screen
        if #available(iOS 26, *) {
            opener = Opener { [channel] how in
                switch how {
                case .back: channel.invokeMethod("ended", arguments: ["how": "back"])
                case .help: channel.invokeMethod("ended", arguments: ["how": "help"])
                case .request(let site, let address):
                    channel.invokeMethod("ended", arguments: ["how": "request", "site": site, "address": address])
                }
            }
        }
        channel.setMethodCallHandler { [weak self] call, result in self?.take(call, result) }
    }

    private func take(_ call: FlutterMethodCall, _ result: @escaping FlutterResult) {
        guard ["sites", "open", "friend", "installed"].contains(call.method) else { return result(FlutterMethodNotImplemented) }
        guard #available(iOS 26, *), let opener = opener as? Opener else { return result(call.method == "sites" ? nil : false) }
        switch call.method {
        case "sites":
            opener.take(call.arguments as? [String] ?? [])
            result(nil)
        case "installed":
            Task { result(await opener.installed()) }
        default:
            let given = call.arguments as? [String: Any] ?? [:]
            guard let screen = screen() else { return result(false) }
            let name = given["name"] as? String ?? "", help = given["help"] as? String, ask = given["ask"] as? String
            let strict = given["strict"] as? Bool ?? true
            Task {
                if let address = given["address"] as? String {
                    result(await opener.open(address, over: screen, name: name, icon: Self.icon(), help: help, ask: ask, strict: strict))
                } else if let friend = given["friend"] as? String, let path = given["path"] as? String {
                    let website = Opener.Website(name: friend) { [channel] path in
                        await withCheckedContinuation { page in
                            channel.invokeMethod("page", arguments: ["friend": friend, "path": path]) { page.resume(returning: $0 as? String) }
                        }
                    }
                    result(await opener.open(website, path: path, over: screen, name: name, icon: Self.icon(), help: help, ask: ask, strict: strict))
                } else {
                    result(false)
                }
            }
        }
    }

    /// The App's own icon.
    private static func icon() -> Data? {
        let icons = Bundle.main.infoDictionary?["CFBundleIcons"] as? [String: Any]
        let files = (icons?["CFBundlePrimaryIcon"] as? [String: Any])?["CFBundleIconFiles"] as? [String]
        return files?.last.flatMap(UIImage.init(named:))?.pngData()
    }
}
