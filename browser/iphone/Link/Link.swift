import Foundation

/// What passes between the App and the Browser on an iPhone.  The two are built with
/// this one file.  The App shows the Browser's screen, `scene`, over its own, and the
/// two talk over the connection of that screen.
enum Link {
    static let scene = "Browser"
}

/// What the App asks of the Browser.
@objc protocol BrowserSide {
    /// Opens the first page, at `address`.  `strict`: a frame shows no page, and a form
    /// goes to its own site; the App of a child sets it.  `name` and `icon`, a PNG, are
    /// the App's.  `help` and `ask` are the words of two buttons, nil for no button.
    func open(_ address: String, strict: Bool, name: String, icon: Data?, help: String?, ask: String?)
}

/// What the Browser asks of the App.
@objc protocol AppSide {
    /// "May the page at this address open?"
    func may(_ address: String, reply: @escaping (Bool) -> Void)

    /// The person ended the Browser at the App's button or the way back.
    func back()

    /// The person ended it at the sign for help.
    func help()

    /// The person asks the App for the page at `address`, which it did not allow.
    func request(_ address: String)
}
