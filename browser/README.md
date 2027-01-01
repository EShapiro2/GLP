# The Grassroots Browser

The phone's web view, in a process and a sandbox of its own.  It shows a page of the web, fetched from its site, and a page of a friend's website, which the App fetches from the friend (GSA, Section 2).  It asks the App for each page before it opens, and holds no list, no key and no state of the App.

On Android it is an app of its own.  On an iPhone, from iOS 26, it is an extension of the App: `iphone`, with the same parts in Swift, and its tests (`iphone/test.sh`, `.github/workflows/browser-iphone.yml`).

- `app/src/main`: the Browser.  `PageView.kt` is the web view with its guards; it refuses the cookies of other sites, and erases what the pages stored when it closes.  `Screen.kt` is the Browser's one screen; it ends with what the person pressed, and the App goes on from there.
- `link`: what passes between the App and the Browser, one file for both.
- `appside`: the App's half in Kotlin: it holds the sites, opens the Browser, answers it, and closes it (`Opener.kt`).
- `testapp`: an app that opens the Browser as the App does, for the tests of the link.
- `app/src/androidTest`: pages that try to leave the allowed sites, in an emulator, against a web inside the test (`.github/workflows/browser.yml`).

A friend's page runs no script and loads nothing from the web, so nobody on the web learns who reads it.  It leads to the web only at a press of the person.
On an iPhone the engine connects to the site of a link at the press, before the App answers.  So the site of a link that does not open gets a connection from the phone, with no request.

On a web view of the phone that is too old for the rule on forms, a child's page posts no form.

## In the App

1. The App compiles `link/kotlin`, `appside/kotlin` and `appside/flutter`, as it compiles `networking/android`.
2. Its manifest has the lines of `testapp/src/main/AndroidManifest.xml`: the permission, declared and used, and the query for the Browser.
3. The two apps are signed with one key.  A phone gets the Browser's release build (`:app:assembleRelease`), never the debug build, which trusts the authority of the tests.
4. Its activity makes a `BrowserChannel` in `configureFlutterEngine`, and passes `onActivityResult` to it.  The comment of that class has the calls for Dart.

The App's half in Dart is `glp_multiagent/lib/sphere_browser.dart`: it takes the sites from the program's `web_pages(Sites)`, and the lines `Help` and `Ask` of the sphere's file name the buttons that the Browser leads to.

The Sphere App does all this: `phones/tools/build-sphere.sh` builds the Browser with the App, for Android as a second file with the App's key, and for an iPhone as an extension that `iphone/add_to_app.rb` adds to the App's project for the build.  `glp_multiagent/integration_test/browser_test.dart` opens a page from there on both.

On an iPhone:

1. The App compiles `iphone/Link`, `iphone/AppSide` and `iphone/AppSideFlutter`, with the build setting `EX_ENABLE_EXTENSION_POINT_GENERATION`.
2. It has a target of the type ExtensionKit extension, for iOS 26, of `iphone/Page` and `iphone/Link`.  Its id begins with the App's id, `BrowserExtension.swift` has the App's id in `host:`, and the build setting `BROWSER_APP_ID` has it for `iphone/Page/Info.plist`, which is the `INFOPLIST_FILE` of the target.
3. Its app delegate makes a `BrowserChannel`.  The calls for Dart are those of Android.
