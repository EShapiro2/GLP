# The Grassroots Browser

An app of its own, in a sandbox of its own, with the phone's web view.  It asks the App for each page before it opens, and holds no list, no key and no state of the App.

- `app/src/main`: the Browser.  `PageView.kt` is the web view with its guards; it refuses the cookies of other sites, and erases what the pages stored when it closes.  `Screen.kt` is the Browser's one screen; it ends with what the person pressed, and the App goes on from there.
- `link`: what passes between the App and the Browser, one file for both.
- `appside`: the App's half in Kotlin: it holds the sites, opens the Browser, answers it, and closes it (`Opener.kt`).
- `testapp`: an app that opens the Browser as the App does, for the tests of the link.
- `app/src/androidTest`: pages that try to leave the allowed sites, in an emulator, against a web inside the test (`.github/workflows/browser.yml`).

On a web view of the phone that is too old for the rule on forms, a child's page posts no form.

## In the App

1. The App compiles `link/kotlin`, `appside/kotlin` and `appside/flutter`, as it compiles `networking/android`.
2. Its manifest has the lines of `testapp/src/main/AndroidManifest.xml`: the permission, declared and used, and the query for the Browser.
3. The two apps are signed with one key.  A phone gets the Browser's release build (`:app:assembleRelease`), never the debug build, which trusts the authority of the tests.
4. Its activity makes a `BrowserChannel` in `configureFlutterEngine`, and passes `onActivityResult` to it.  The comment of that class has the calls for Dart.

The App's half in Dart is `glp_multiagent/lib/sphere_browser.dart`: it takes the sites from the program's `web_pages(Sites)`, and the lines `Help` and `Ask` of the sphere's file name the buttons that the Browser leads to.

Not there yet: an iPhone.
