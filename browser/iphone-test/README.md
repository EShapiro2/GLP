# A web view in an extension of an app, on an iPhone

The smallest test of the Browser as an extension of the app, which Apple allows from iOS 26.  The app shows the extension's screen in the upper half, and a line for each step in the lower half: `yes`, `NO`, or `--` for a fact.

On a Mac with Xcode 26 and an iPhone with iOS 26:

1. `brew install xcodegen`
2. In this directory: `xcodegen`, then `open BrowserTest.xcodeproj`.
3. In Xcode choose your team for the two targets, BrowserTest and BrowserPage.
4. Choose the iPhone, and press Run.
5. After a minute the last line is `-- end`.  Press Share, and send the lines.

If Xcode says that the id is taken, change `com.eshapiro.browsertest` in `project.yml` and in `Page/Page.swift` to an id of yours, and do 2 again.

`simulator.sh` runs the same on a simulator, and GitHub runs it (`.github/workflows/browser-iphone.yml`).
