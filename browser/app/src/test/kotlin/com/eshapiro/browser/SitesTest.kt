package com.eshapiro.browser

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class SitesTest {
    private val sites = Sites(listOf("hers.test", "Second.Test."))

    @Test fun aSiteIsADomain() {
        assertEquals("hers.test", Site.of(" Hers.Test. "))
        assertEquals("xn--mnchen-3ya.de", Site.of("münchen.de"))
        for (no in listOf("", "hers", "https://hers.test", "hers.test/a", "hers.test:80", "a b.test", "10.0.0.1",
            "me@hers.test", "*.test", ".test", "hers..test", "-a.test", "hers.test\" x", "hers.test;")) {
            assertNull(no, Site.of(no))
        }
    }

    @Test fun aPageOfHerSites() {
        for (yes in listOf("https://hers.test/", "https://hers.test", "https://hers.test/a?b=https://other.test/#c",
            "https://second.test:8443/x|y", "https://hers.test?x", "https://hers.test./")) {
            assertTrue(yes, sites.allows(yes))
        }
    }

    @Test fun noOtherPage() {
        for (no in listOf("https://other.test/", "https://sub.hers.test/", "https://hers.test.other.test/",
            "https://hers.test@other.test/", "https://hers.test:x@other.test/", "https://other.test/hers.test",
            "https://other.test?https://hers.test/", "https://other.test#hers.test", "https://hers.test\\@other.test/",
            "http://hers.test/", "ftp://hers.test/", "intent://hers.test/#Intent;end", "javascript:1", "data:text/html,x",
            "file:///hers.test", "https:hers.test", "https://", "", "HTTPS://hers.test/", "blob:https://hers.test/1")) {
            assertFalse(no, sites.allows(no))
        }
        assertFalse(Sites.none.allows("https://hers.test/"))
    }

    @Test fun theRuleOfAPage() {
        assertEquals(
            "frame-src https://hers.test:* https://second.test:* data: blob:; " +
                "object-src https://hers.test:* https://second.test:* data: blob:; " +
                "form-action https://hers.test:* https://second.test:*",
            sites.rule(),
        )
        assertEquals("frame-src data: blob:; object-src data: blob:; form-action 'none'", Sites.none.rule())
    }
}
