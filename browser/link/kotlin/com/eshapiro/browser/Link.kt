package com.eshapiro.browser

/**
 * What passes between the App and the Browser.  The two are built with this one file.
 *
 * The App opens [ACTIVITY] of [PACKAGE] for a result, with the extras below.  Over
 * the binder [APP] the Browser asks two questions, [ASK] and [GIVE].  It ends with one of the
 * results [BACK], [HELP] and [REQUEST], and the App goes on from it.
 */
object Link {
    const val PACKAGE = "com.eshapiro.browser"
    const val ACTIVITY = "com.eshapiro.browser.BrowserActivity"

    /** Held by an app signed with the Browser's key, and by no other. */
    const val PERMISSION = "com.eshapiro.browser.OPEN"

    /** The address of the first page, a String. */
    const val ADDRESS = "address"

    /**
     * A page of a friend's website has the address [WEBSITE] and its path.  No site of
     * the web has a name that ends in "invalid" (RFC 2606).  The App fetches the page
     * from the friend, and the Browser asks for it by [GIVE].
     */
    const val WEBSITE = "https://friend.invalid/"

    /** The friend's name, a String that may be absent: then the Browser shows no friend's page. */
    const val FRIEND = "friend"

    /** The App's binder. */
    const val APP = "app"

    /** Whether a frame shows no page and a form goes to its own site; the App of a child sets it. */
    const val STRICT = "strict"

    /** What [Look] has: a String, a Bitmap, and two Strings that may be absent. */
    const val NAME = "name"
    const val ICON = "icon"
    const val HELP_SIGN = "help"
    const val ASK_WORD = "ask"

    /** "May the page at this address open?": the address, a String; the answer, an Int, 1 for yes. */
    const val ASK = 1

    /**
     * "What is the page under this path of the friend's website?": the path, a String; the
     * answer, a pipe: the byte 1 and then the page, HTML in UTF-8, or the byte 0 for no page.
     */
    const val GIVE = 2

    /** The person pressed the App's button or the way back, or the Browser ended by itself. */
    const val BACK = 0
    const val HELP = 1

    /** The person asks the App for the page at [ADDRESS] of the result, which the App did not allow. */
    const val REQUEST = 2
}
