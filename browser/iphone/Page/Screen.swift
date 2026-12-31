import Combine
import SwiftUI

/// What the App gives the Browser to show.  The Browser has no word of its own.
struct Look {
    /// The App's name and icon, on the button back to the App.
    let name: String
    let icon: UIImage?
    /// The sign of the button that ends the Browser with `End.help`; nil for no button.
    let help: String?
    /// The word of the button that ends the Browser with `End.ask`; nil for no button.
    let ask: String?
}

/// How the Browser ends.  The App goes on from it.
enum End {
    case back
    case help
    /// The person asks the App for the page at this address, which it did not allow.
    case ask(String)
}

/// The Browser's one screen: a bar with the App's button, the site, the way back and
/// `Look.help`; and under it the page, or the notice of a page that is not there.
/// Only a press of the person ends it, never a page.
@MainActor
final class Screen: ObservableObject, PageEvents {
    struct Notice {
        let sign: String
        let address: String
    }

    static let refusedSign = "🌐🚫"
    static let failedSign = "🌐💤"

    let look: Look
    let end: (End) -> Void
    @Published private(set) var page: PageView?
    @Published private(set) var notice: Notice?
    /// The address of the page on the screen; before the first page, nil.
    @Published private(set) var shown: String?
    @Published private(set) var goesBack = false
    private let gate: Gate
    private var first = ""
    private var watch: AnyCancellable?

    init(look: Look, strict: Bool, gate: Gate, end: @escaping (End) -> Void) {
        self.look = look
        self.end = end
        self.gate = gate
        let page = PageView(strict: strict, gate: gate, events: self)
        self.page = page
        watch = page.publisher(for: \.canGoBack).receive(on: DispatchQueue.main).sink { [weak self] in self?.goesBack = $0 }
    }

    var site: String { host(shown ?? first) }

    /// The site of `address`, or the friend whose page it is.
    func host(_ address: String) -> String {
        gate.isFriends(address) ? gate.friend! : URL(string: address)?.host() ?? ""
    }

    func open(_ address: String) {
        first = address
        page?.open(address)
    }

    /// Closes the page, with what it stored.
    func close() {
        watch = nil
        page?.close()
        page = nil
        shown = nil
        goesBack = false
    }

    /// From a notice to the page, then back in the page, then to the App.
    func goBack() {
        guard let page, shown != nil else { return end(.back) }
        if notice != nil {
            notice = nil
        } else if page.canGoBack {
            page.goBack()
        } else {
            end(.back)
        }
    }

    func shown(_ address: String) { shown = address }

    func refused(_ address: String) { notice = Notice(sign: Self.refusedSign, address: address) }

    func failed(_ address: String?) {
        let at = address ?? shown ?? first
        close()
        notice = Notice(sign: Self.failedSign, address: at)
    }

    func lost(_ address: String) {
        close()
        refused(address)
    }
}

struct ScreenView: View {
    @ObservedObject var screen: Screen

    private static let ink = Color(red: 0x23 / 255, green: 0x1A / 255, blue: 0x38 / 255)
    private static let purple = Color(red: 0x75 / 255, green: 0x52 / 255, blue: 0xC4 / 255)
    private static let tint = Color(red: 0xF1 / 255, green: 0xEC / 255, blue: 0xFB / 255)

    var body: some View {
        VStack(spacing: 0) {
            bar
            ZStack {
                Color.white
                if let page = screen.page { WebHolder(page: page).opacity(screen.notice == nil ? 1 : 0) }
                if let notice = screen.notice { sheet(notice) }
            }
        }
        .background(Self.tint.ignoresSafeArea(edges: .top))
        .background(Color.white.ignoresSafeArea())
        .environment(\.colorScheme, .light)
    }

    private var bar: some View {
        HStack(spacing: 0) {
            Button { screen.end(.back) } label: {
                Group {
                    if let icon = screen.look.icon { Image(uiImage: icon).resizable().scaledToFit() } else { Text(screen.look.name) }
                }
                .frame(width: 44, height: 44).padding(6)
            }
            .accessibilityLabel(screen.look.name)
            // The end of a domain says whose it is.
            Text(screen.site).font(.headline).foregroundStyle(Self.ink)
                .lineLimit(1).truncationMode(.head).frame(maxWidth: .infinity)
            Button { screen.goBack() } label: { Text("◀").font(.title).foregroundStyle(Self.purple).frame(minWidth: 52, minHeight: 56) }
                .opacity(goesBack ? 1 : 0).disabled(!goesBack).accessibilityHidden(!goesBack)
            if let help = screen.look.help {
                Button { screen.end(.help) } label: { Text(help).font(.title).foregroundStyle(Self.ink).frame(minWidth: 52, minHeight: 56) }
            }
        }
    }

    private var goesBack: Bool { screen.goesBack && screen.shown != nil && screen.notice == nil }

    private func sheet(_ notice: Screen.Notice) -> some View {
        ScrollView {
            VStack(spacing: 16) {
                Text(notice.sign).font(.system(size: 64))
                Text(screen.host(notice.address)).font(.title2).foregroundStyle(Self.ink).multilineTextAlignment(.center)
                if notice.sign == Screen.refusedSign, let ask = screen.look.ask {
                    wide(ask, full: true) { screen.end(.ask(notice.address)) }
                }
                wide("◀", full: false) { screen.goBack() }
            }
            .padding(20).padding(.top, 60)
        }
        .background(Color.white)
    }

    private func wide(_ words: String, full: Bool, press: @escaping () -> Void) -> some View {
        Button(action: press) {
            Text(words).font(.title3).foregroundStyle(full ? Color.white : Self.purple)
                .frame(maxWidth: .infinity, minHeight: 56)
                .background(full ? Self.purple : Color.white, in: Capsule())
                .overlay(Capsule().stroke(Self.purple, lineWidth: 2))
        }
    }
}

private struct WebHolder: UIViewRepresentable {
    let page: PageView
    func makeUIView(context: Context) -> PageView { page }
    func updateUIView(_ view: PageView, context: Context) {}
}
