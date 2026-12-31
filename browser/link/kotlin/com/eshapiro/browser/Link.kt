package com.eshapiro.browser

/**
 * What passes between the App and the Browser.  The two are built with this one file.
 *
 * The App opens [ACTIVITY] of [PACKAGE] for a result, with the extras below.  Over
 * the binder [APP] the Browser asks one question, [ASK].  It ends with one of the
 * results [BACK], [HELP] and [REQUEST], and the App goes on from it.
 */
object Link {
    const val PACKAGE = "com.eshapiro.browser"
    const val ACTIVITY = "com.eshapiro.browser.BrowserActivity"

    /** Held by an app signed with the Browser's key, and by no other. */
    const val PERMISSION = "com.eshapiro.browser.OPEN"

    /** The address of the first page, a String. */
    const val ADDRESS = "address"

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

    /** The person pressed the App's button or the way back, or the Browser ended by itself. */
    const val BACK = 0
    const val HELP = 1

    /** The person asks the App for the page at [ADDRESS] of the result, which the App did not allow. */
    const val REQUEST = 2
}
