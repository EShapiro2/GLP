# The Grassroots Browser

An app of its own, in a sandbox of its own, with the phone's web view.  It asks the App for each page before it opens, and holds no list, no key and no state of the App.

- `app/src/main`: the Browser.  `PageView.kt` is the web view with its guards.
- `appside`: the App's side, which holds the sites and answers.  Only the tests build it here.
- `app/src/androidTest`: pages that try to leave the allowed sites, in an emulator, against a web inside the test (`.github/workflows/browser.yml`).

Not there yet: the link between the two apps, and the Browser's own screen.
