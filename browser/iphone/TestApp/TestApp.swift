import UIKit

/// An app that opens the Browser as the App does, for the tests: its environment has
/// the sites, the first page, and what the App gives.  Its screen says how the Browser ended.
@main
final class TestApp: UIResponder, UIApplicationDelegate {
    func application(_ application: UIApplication, configurationForConnecting session: UISceneSession,
                     options: UIScene.ConnectionOptions) -> UISceneConfiguration {
        let made = UISceneConfiguration(name: nil, sessionRole: session.role)
        made.delegateClass = TestScene.self
        return made
    }
}

final class TestScene: UIResponder, UIWindowSceneDelegate {
    var window: UIWindow?

    func scene(_ scene: UIScene, willConnectTo session: UISceneSession, options: UIScene.ConnectionOptions) {
        guard let scene = scene as? UIWindowScene else { return }
        window = UIWindow(windowScene: scene)
        window?.rootViewController = TestScreen()
        window?.makeKeyAndVisible()
    }
}

final class TestScreen: UIViewController {
    private let given = ProcessInfo.processInfo.environment
    private let said = UILabel()
    private var states: [String] = []
    private lazy var opener = Opener { [weak self] how in
        switch how {
        case .back: self?.say("ended back")
        case .help: self?.say("ended help")
        case .request(let site, let address): self?.say("ended request \(site) \(address)")
        }
    }

    private func say(_ line: String) {
        said.text = line
        said.accessibilityLabel = line
    }

    override func viewDidLoad() {
        super.viewDidLoad()
        view.backgroundColor = .systemYellow
        said.accessibilityIdentifier = "said"
        said.numberOfLines = 0
        let again = UIButton(type: .system, primaryAction: UIAction(title: "again") { [weak self] _ in self?.open() })
        let all = UIStackView(arrangedSubviews: [said, again])
        all.axis = .vertical
        all.frame = view.bounds.insetBy(dx: 20, dy: 120)
        all.autoresizingMask = [.flexibleWidth, .flexibleHeight]
        view.addSubview(all)
        say("started")
    }

    override func viewDidAppear(_ animated: Bool) {
        super.viewDidAppear(animated)
        if said.text == "started" { open() }
    }

    private func open() {
        opener.take(given["SITES"]?.split(separator: ",").map(String.init) ?? [])
        say("opening")
        Task {
            let opened = await opener.open(
                given["ADDRESS"] ?? "", over: self, name: "The App",
                icon: UIImage(systemName: "house.fill")?.withTintColor(.purple).pngData(),
                help: "🆘", ask: given["ASK"], strict: given["STRICT"] != "no")
            say(opened ? "open" : "not opened")
            if let after = given["REMOVE"].flatMap(Double.init) {
                try? await Task.sleep(for: .seconds(after))
                opener.take([])
            }
        }
    }
}
