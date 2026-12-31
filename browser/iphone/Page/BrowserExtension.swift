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
