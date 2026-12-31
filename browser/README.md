# The Grassroots Browser

An app of its own, in a sandbox of its own, with the phone's web view.  It asks the App for each page before it opens, and holds no list, no key and no state of the App.

- `app/src/main`: the Browser.  `PageView.kt` is the web view with its guards; it refuses the cookies of other sites, and erases what the pages stored when it closes.  `Screen.kt` is the Browser's one screen; it ends with what the person pressed, and the App goes on from there.
- `appside`: the App's side, which holds the sites and answers.  Only the tests build it here.
- `app/src/androidTest`: pages that try to leave the allowed sites, in an emulator, against a web inside the test (`.github/workflows/browser.yml`).

On a web view of the phone that is too old for the rule on forms, a child's page posts no form.

Not there yet: the link between the two apps.
