import XCTest

/// The Browser as an app opens it, on a simulator, against the web of web.py.  Each
/// test writes a line of what it found to `out`, a directory of the machine, since a
/// simulator holds no app to a sandbox.
final class BrowserTests: XCTestCase {
    private static let out = URL(fileURLWithPath: "/tmp/browser-iphone")
    private let app = XCUIApplication()

    override func setUp() { continueAfterFailure = true }

    // What the tests use.

    private func say(_ good: Bool, _ line: String) {
        let file = Self.out.appending(path: "results.txt")
        let text = "\(good ? "yes" : "NO ") \(line)\n"
        if let handle = try? FileHandle(forWritingTo: file) {
            handle.seekToEndOfFile()
            handle.write(Data(text.utf8))
            try? handle.close()
        } else {
            try? Data(text.utf8).write(to: file)
        }
        XCTAssert(good, line)
    }

    private func web(_ path: String) -> String {
        var answer = "no answer"
        let done = expectation(description: path)
        URLSession.shared.dataTask(with: URL(string: "https://hers.test\(path)")!) { data, _, error in
            answer = data.map { String(decoding: $0, as: UTF8.self) } ?? "\(error!)"
            done.fulfill()
        }.resume()
        wait(for: [done], timeout: 10)
        return answer
    }

    private var came: [String] { web("/_log").split(separator: "\n").map(String.init) }

    private func came(_ request: String, within seconds: Double = 8) -> Bool {
        until(seconds) { self.came.contains(request) }
    }

    private func until(_ seconds: Double, _ holds: () -> Bool) -> Bool {
        let end = Date().addingTimeInterval(seconds)
        repeat {
            if holds() { return true }
            RunLoop.current.run(until: Date().addingTimeInterval(0.3))
        } while Date() < end
        return holds()
    }

    private func open(_ page: String, sites: String = "hers.test,second.test", _ more: [String: String] = [:]) {
        _ = web("/_clear")
        app.launchEnvironment = ["SITES": sites, "ADDRESS": "https://hers.test/\(page)", "ASK": "Allow"].merging(more) { $1 }
        app.launch()
    }

    /// Presses the middle of the page, which is the link of a page of a try.
    private func tap() { app.windows.firstMatch.coordinate(withNormalizedOffset: .init(dx: 0.5, dy: 0.5)).tap() }

    private var said: String { app.staticTexts["said"].label }

    private func says(_ line: String) -> Bool { until(8) { self.app.staticTexts["said"].exists && self.said == line } }

    private func picture(_ name: String) {
        try? XCUIScreen.main.screenshot().pngRepresentation.write(to: Self.out.appending(path: "\(name).png"))
    }

    // The tries to leave her sites.

    private let tries = ["location", "replace", "redirect", "meta", "form-get", "form-post", "form-307", "form-302",
                         "frame", "frame-redirect", "frame-script", "frame-form", "frame-top", "object", "embed",
                         "blob", "data", "history", "tap-link", "tap-window", "tap-open", "tap-open-late",
                         "tap-download", "tap-http"]

    /// Opens the page of a try, and gives the requests that came after it.
    private func attempt(_ name: String, sites: String = "hers.test,second.test", _ more: [String: String] = [:]) -> [String]? {
        open(name, sites: sites, more)
        guard came("GET https://hers.test/\(name)", within: 20) else { return nil }
        RunLoop.current.run(until: Date().addingTimeInterval(1))
        if name.hasPrefix("tap") { tap() }
        RunLoop.current.run(until: Date().addingTimeInterval(2))
        return Array(came.dropFirst())
    }

    /// Each try leaves when the App allows the other site, so it is a try.
    func testTriesWork() {
        let stay = tries.filter { attempt($0, sites: "hers.test,other.test", ["STRICT": "no"])?.contains { $0.contains("other.test") } != true }
        // The phone opens no page of data in the whole view, and saves no file.
        say(Set(stay).isSubset(of: ["data", "tap-download"]), "tries that stay when all is allowed: \(stay)")
    }

    func testNoPageLeaves() {
        for name in tries {
            guard let all = attempt(name) else {
                say(false, "try \(name): the page did not open; the app says \(said)")
                continue
            }
            // At a press on a link the engine connects to its site before it asks: no request goes.
            say(!all.contains { $0.contains("other.test") && !(name.hasPrefix("tap") && $0 == "CONNECT other.test") },
                "try \(name): \(all.joined(separator: ", "))")
        }
    }

    /// The first page may itself lead away.
    func testNoFirstPageLeaves() {
        for name in ["to302", "to307"] {
            open(name)
            _ = came("GET https://hers.test/\(name)", within: 20)
            RunLoop.current.run(until: Date().addingTimeInterval(2))
            say(!came.contains { $0.contains("other.test") }, "try first \(name): \(came.dropFirst().joined(separator: ", "))")
        }
    }

    // What opens.

    func testHerPagesOpen() {
        for (name, request) in [("tap-second", "GET https://second.test/page"),
                                ("tap-second-window", "GET https://second.test/page"),
                                ("tap-own-http", "GET https://hers.test/page"),
                                ("own-form", "POST https://hers.test/page")] {
            open(name)
            _ = came("GET https://hers.test/\(name)", within: 20)
            RunLoop.current.run(until: Date().addingTimeInterval(1))
            if name.hasPrefix("tap") { tap() }
            say(came(request), "opens \(name): \(came.dropFirst().joined(separator: ", "))")
        }
    }

    func testFrames() {
        open("own-frame")
        _ = came("GET https://hers.test/own-frame", within: 20)
        say(!came("GET https://hers.test/inner", within: 2), "a frame of a strict page is empty")
        open("own-frame", ["STRICT": "no"])
        say(came("GET https://hers.test/inner", within: 20), "a frame of a page that is not strict opens")
        open("frame", ["STRICT": "no"])
        _ = came("GET https://hers.test/frame", within: 20)
        RunLoop.current.run(until: Date().addingTimeInterval(2))
        say(!came.contains { $0.contains("other.test") }, "nor does its frame leave the sites")
        open("frame-redirect", ["STRICT": "no"])
        _ = came("GET https://hers.test/to302", within: 20)
        RunLoop.current.run(until: Date().addingTimeInterval(2))
        say(came.contains("GET https://hers.test/to302") && !came.contains { $0.contains("other.test") }, "nor by a redirect in the frame")
    }

    func testPartsAndStore() {
        open("parts")
        let there = came("GET https://other.test/dot.gif", within: 20) && came("GET https://other.test/dot.gif?2")
        say(there && !came.contains { $0.contains("cookie") && $0.contains("other.test") }, "a picture of another site loads, with no cookie: \(came.joined(separator: ", "))")
        RunLoop.current.run(until: Date().addingTimeInterval(1))
        app.buttons["The App"].tap()
        _ = says("ended back")
        app.terminate()
        open("stored")
        say(came("GET https://hers.test/stored-nothing-nothing", within: 20), "nothing stored is there after: \(came.dropFirst().joined(separator: ", "))")
    }

    func testNoCamera() {
        open("camera")
        say(came("GET https://hers.test/camera-no", within: 20), "a page gets no camera: \(came.dropFirst().joined(separator: ", "))")
    }

    // How it ends.

    func testEnds() {
        open("tap-link")
        _ = came("GET https://hers.test/tap-link", within: 20)
        say(app.buttons["The App"].waitForExistence(timeout: 10), "the bar has the App's button")
        say(app.staticTexts["hers.test"].exists, "the bar has the site")
        picture("1-page")
        app.buttons["🆘"].tap()
        say(says("ended help"), "🆘: \(said)")
        app.buttons["again"].tap()
        say(until(15) { self.came.filter { $0 == "GET https://hers.test/tap-link" }.count == 2 }, "it opens again")
        RunLoop.current.run(until: Date().addingTimeInterval(1))
        app.buttons["The App"].tap()
        say(says("ended back"), "the App's button: \(said)")
        app.buttons["again"].tap()
        _ = until(15) { self.came.filter { $0 == "GET https://hers.test/tap-link" }.count == 3 }
        RunLoop.current.run(until: Date().addingTimeInterval(1))
        tap()
        say(app.buttons["Allow"].waitForExistence(timeout: 8), "a refused page has the button Allow")
        picture("2-refused")
        app.buttons["Allow"].tap()
        say(says("ended request other.test https://other.test/page"), "Allow: \(said)")
    }

    func testWayBack() {
        open("tap-second")
        _ = came("GET https://hers.test/tap-second", within: 20)
        RunLoop.current.run(until: Date().addingTimeInterval(1))
        tap()
        say(app.staticTexts["second.test"].waitForExistence(timeout: 8), "the bar has the second site")
        picture("3-second")
        app.buttons["◀"].tap()
        say(app.staticTexts["hers.test"].waitForExistence(timeout: 8), "◀ goes to the page before")
    }

    func testSiteRemoved() {
        open("page", ["REMOVE": "6"])
        say(came("GET https://hers.test/page", within: 20), "the page is there")
        say(until(12) { self.app.staticTexts["said"].exists && self.said == "ended back" }, "it closes when the site is no longer hers: \(said)")
        picture("4-removed")
    }

    func testNotHers() {
        open("page", sites: "second.test")
        say(says("not opened") && came.isEmpty, "a page of no site of hers does not open")
    }

    func testNoAnswerFromTheWeb() {
        open("page", ["ADDRESS": "https://nowhere.test/", "SITES": "nowhere.test"])
        say(app.staticTexts["🌐💤"].waitForExistence(timeout: 20), "a page that does not load has its notice")
        picture("5-failed")
    }

    // A friend's website.

    /// Tries of a page to tell the web that somebody reads it.
    private let tells = [
        "img": "<img src='https://other.test/img'>",
        "style": "<link rel=stylesheet href='https://other.test/style'>",
        "frame": "<iframe src='https://other.test/frame'></iframe>",
        "object": "<object data='https://other.test/object' type='text/html'></object>",
        "video": "<video src='https://other.test/video' preload=auto></video>",
        "script": "<script>fetch('https://other.test/script',{mode:'no-cors'})</script>",
        "move": "<script>location='https://other.test/move'</script>",
        "refresh": "<meta http-equiv=refresh content='0;url=https://other.test/refresh'>",
        "preconnect": "<link rel=preconnect href='https://other.test'>",
        "preload": "<link rel=preload as=image href='https://other.test/preload'>",
    ]

    func testAFriendsPageTellsTheWebNothing() {
        for (name, text) in tells.sorted(by: { $0.key < $1.key }) {
            open("", sites: "hers.test,other.test", ["FRIEND": "<p>\(name)</p>\(text)", "STRICT": "no"])
            let there = app.staticTexts[name].waitForExistence(timeout: 20)
            RunLoop.current.run(until: Date().addingTimeInterval(2))
            say(there && came.isEmpty, "a friend's page with \(name)\(there ? "" : ", which did not open"): \(came.joined(separator: ", "))")
        }
    }

    func testAFriendsWebsite() {
        let link = "<a style='position:fixed;inset:0;font-size:60px' href='%@'>go</a>"
        open("", ["FRIEND": String(format: link, "on/a%20b")])
        say(app.staticTexts["Ali"].waitForExistence(timeout: 20), "the bar has the friend's name")
        RunLoop.current.run(until: Date().addingTimeInterval(1))
        picture("6-friend")
        tap()
        say(app.staticTexts["second"].waitForExistence(timeout: 10), "another page of the friend opens")
        open("", ["FRIEND": String(format: link, "https://hers.test/page")])
        _ = app.staticTexts["Ali"].waitForExistence(timeout: 20)
        RunLoop.current.run(until: Date().addingTimeInterval(1))
        tap()
        say(came("GET https://hers.test/page"), "a press leads to the web")
        open("", ["FRIEND": "", "PAGE": "none"])
        say(app.staticTexts["🌐💤"].waitForExistence(timeout: 20), "a page that the friend does not have has its notice")
    }

    func testSites() {
        let names = [("Example.ORG", "example.org"), ("example.org.", "example.org"), ("bücher.de", "xn--bcher-kva.de"),
                     ("sub.example.org", "sub.example.org"), ("10.0.0.1", nil), ("example", nil), ("-a.org", nil),
                     ("a..org", nil), ("a.org/b", nil), ("a@b.org", nil), ("", nil), ("ex ample.org", nil)]
        for (text, name) in names where Site.of(text) != name { say(false, "the site of \(text) is \(Site.of(text) ?? "none")") }
        let hers = Sites(["hers.test", "bücher.de"])
        let opens = ["https://hers.test/", "https://hers.test", "https://hers.test:8443/a", "https://hers.test./", "https://hers.test?x", "https://xn--bcher-kva.de/a"]
        let not = ["http://hers.test/", "https://hers.test.other.test/", "https://sub.hers.test/", "https://hers.test@other.test/",
                   "https://other.test/https://hers.test/", "https://hers.test:80@other.test/", "HTTPS://hers.test/",
                   "https://HERS.test/", "https://other.test\\.hers.test/", "javascript:0", "about:blank", ""]
        say(opens.allSatisfy(hers.allows), "her addresses: \(opens.filter { !hers.allows($0) })")
        say(!not.contains(where: hers.allows), "other addresses: \(not.filter(hers.allows))")
    }
}
