package com.dengage.geofenceengine.backend

import androidx.test.core.app.ApplicationProvider
import com.dengage.geofenceengine.RegisteredFenceStore
import com.dengage.geofenceengine.testing.FakeFactory
import com.dengage.sdk.util.ContextHolder
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config

/** Selecting a backend at engine creation, and cleaning up when the device switches provider. */
@Config(manifest = Config.NONE)
@RunWith(RobolectricTestRunner::class)
class GeofenceEngineFactoryTest {

    private val context = ApplicationProvider.getApplicationContext<android.content.Context>()

    @Before fun setup() {
        ContextHolder.context = context
        context.getSharedPreferences(RegisteredFenceStore.PREFS_FILE, 0).edit().clear().commit()
    }

    private fun store() = ActiveBackendStore(context)

    @Test fun `no backend gives no engine and records nothing`() {
        assertNull(GeofenceEngineFactory.create(context, BackendResolver({ emptyList() }, { null })))
        assertNull(store().activeId)
    }

    @Test fun `the selected backend is remembered`() {
        val engine = GeofenceEngineFactory.create(context, BackendResolver({ listOf(FakeFactory("gms")) }, { null }))
        assertNotNull(engine)
        assertEquals("gms", store().activeId)
    }

    @Test fun `switching provider removes the old fences and clears the record`() {
        val gms = FakeFactory("gms")
        GeofenceEngineFactory.create(context, BackendResolver({ listOf(gms) }, { null }))
        RegisteredFenceStore(context).saveFingerprints(mapOf("dengage_1_1" to "x"))

        // both are available now and the push provider is Huawei, so Huawei wins; Google cleans up
        val hms = FakeFactory("hms")
        GeofenceEngineFactory.create(context, BackendResolver({ listOf(gms, hms) }, { "hms" }))

        assertEquals("hms", store().activeId)
        assertTrue("old backend must remove everything", gms.created.last().log.contains("removeAll"))
        assertTrue(RegisteredFenceStore(context).load().isEmpty())
    }

    @Test fun `the same backend twice does not clean up`() {
        val gms = FakeFactory("gms")
        val resolver = BackendResolver({ listOf(gms) }, { null })
        GeofenceEngineFactory.create(context, resolver)
        RegisteredFenceStore(context).saveFingerprints(mapOf("dengage_1_1" to "x"))
        GeofenceEngineFactory.create(context, resolver)
        assertEquals(listOf("dengage_1_1"), RegisteredFenceStore(context).load())
    }
}
