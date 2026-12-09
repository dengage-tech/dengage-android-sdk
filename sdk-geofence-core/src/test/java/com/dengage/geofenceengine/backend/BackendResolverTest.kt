package com.dengage.geofenceengine.backend

import androidx.test.core.app.ApplicationProvider
import com.dengage.geofenceengine.testing.FakeFactory
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config

/** The four provider cases of the design (Google, Huawei, both, neither) plus the edge cases. */
@Config(manifest = Config.NONE)
@RunWith(RobolectricTestRunner::class)
class BackendResolverTest {

    private val context = ApplicationProvider.getApplicationContext<android.content.Context>()

    private fun resolver(vararg factories: LocationBackendFactory, preferred: String? = null) =
        BackendResolver({ factories.toList() }, { preferred })

    @Test fun `neither module installed gives no backend`() {
        assertNull(resolver().select(context))
    }

    @Test fun `google only runs google`() {
        assertEquals("gms", resolver(FakeFactory("gms")).select(context)?.id)
    }

    @Test fun `huawei only runs huawei`() {
        assertEquals("hms", resolver(FakeFactory("hms")).select(context)?.id)
    }

    @Test fun `both installed and both available picks google without a preference`() {
        assertEquals("gms", resolver(FakeFactory("hms"), FakeFactory("gms")).select(context)?.id)
    }

    @Test fun `both installed and both available follows the push provider preference`() {
        val both = arrayOf(FakeFactory("gms"), FakeFactory("hms"))
        assertEquals("hms", resolver(*both, preferred = "hms").select(context)?.id)
        assertEquals("gms", resolver(*both, preferred = "gms").select(context)?.id)
    }

    @Test fun `google module on a huawei phone without google services falls to huawei`() {
        val r = resolver(FakeFactory("gms", available = false), FakeFactory("hms", available = true))
        assertEquals("hms", r.select(context)?.id)
    }

    @Test fun `huawei module on a google phone without huawei services falls to google`() {
        val r = resolver(FakeFactory("gms", available = true), FakeFactory("hms", available = false), preferred = "hms")
        assertEquals("gms", r.select(context)?.id)
    }

    @Test fun `both installed but neither available gives no backend`() {
        val r = resolver(FakeFactory("gms", available = false), FakeFactory("hms", available = false))
        assertNull(r.select(context))
    }

    @Test fun `a preference for an unavailable provider is ignored`() {
        val r = resolver(FakeFactory("gms"), FakeFactory("hms", available = false), preferred = "hms")
        assertEquals("gms", r.select(context)?.id)
    }

    @Test fun `a factory whose availability check throws is treated as unavailable`() {
        val r = resolver(FakeFactory("gms", failAvailability = true), FakeFactory("hms"))
        assertEquals("hms", r.select(context)?.id)
    }

    @Test fun `a failing preference lookup falls back to google`() {
        val r = BackendResolver({ listOf(FakeFactory("hms"), FakeFactory("gms")) }, { throw IllegalStateException("prefs") })
        assertEquals("gms", r.select(context)?.id)
    }

    @Test fun `find returns an installed backend by id`() {
        val r = resolver(FakeFactory("gms"), FakeFactory("hms"))
        assertEquals("hms", r.find("hms")?.id)
        assertNull(r.find("other"))
    }
}
