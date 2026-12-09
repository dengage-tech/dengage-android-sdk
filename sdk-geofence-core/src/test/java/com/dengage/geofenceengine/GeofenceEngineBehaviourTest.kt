package com.dengage.geofenceengine

import android.Manifest
import android.content.Context
import android.location.Location
import androidx.test.core.app.ApplicationProvider
import com.dengage.geofenceengine.backend.GeofenceTransitions
import com.dengage.geofenceengine.storage.GeofenceStorage
import com.dengage.geofenceengine.storage.model.Fence
import com.dengage.geofenceengine.testing.FakeBackend
import com.dengage.sdk.data.cache.Prefs
import com.dengage.sdk.domain.configuration.model.GeofenceConfiguration
import com.dengage.sdk.domain.configuration.model.SdkParameters
import com.dengage.sdk.util.ContextHolder
import io.mockk.every
import io.mockk.mockk
import io.mockk.mockkObject
import io.mockk.unmockkAll
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.Shadows.shadowOf
import org.robolectric.annotation.Config

/**
 * The orchestrator driven through a fake backend. These are the provider-independent behaviours
 * both Google and Huawei must share, including the ones that characterise the previous
 * implementation (server switch, persisted stop, silent push).
 */
@Config(manifest = Config.NONE)
@RunWith(RobolectricTestRunner::class)
class GeofenceEngineBehaviourTest {

    private val context: Context = ApplicationProvider.getApplicationContext()
    private val here = Location("test").apply { latitude = 41.0; longitude = 29.0; time = System.currentTimeMillis() }
    private var enabled = true

    private fun fence(id: Int) = Fence(
        geofenceId = id, clusterId = 1, latitude = 41.0 + id * 0.001, longitude = 29.0, radiusM = 150.0,
        title = "f$id", activeNow = true, nextStateChangeAtMillis = null, nextStateChangeTo = null,
        campaigns = emptyList()
    )

    @Before fun setup() {
        ContextHolder.context = context
        context.getSharedPreferences(RegisteredFenceStore.PREFS_FILE, 0).edit().clear().commit()
        io.mockk.mockkConstructor(ActiveWindowScheduler::class)
        every { anyConstructed<ActiveWindowScheduler>().schedule(any()) } returns Unit
        every { anyConstructed<ActiveWindowScheduler>().cancel() } returns Unit
        mockkObject(Prefs)
        every { Prefs.subscription } returns null
        every { Prefs.sdkParameters } answers {
            mockk<SdkParameters>(relaxed = true) { every { geofenceEnabled } returns enabled; every { geofence } returns GeofenceConfiguration() }
        }
        shadowOf(context as android.app.Application).grantPermissions(Manifest.permission.ACCESS_FINE_LOCATION)
        GeofenceStorage(context).apply {
            clearAll()
            fenceRepository.save(listOf(fence(1), fence(2), fence(3)))
            syncMetadataRepository.stoppedAt = null
        }
    }

    @After fun tearDown() = unmockkAll()

    private fun backend(id: String = "gms") = FakeBackend(id).also { it.fresh = here }

    private fun waitUntil(timeoutMs: Long = 5_000, condition: () -> Boolean) {
        val end = System.currentTimeMillis() + timeoutMs
        while (System.currentTimeMillis() < end) {
            if (condition()) return
            Thread.sleep(25)
        }
        throw AssertionError("condition not met within ${timeoutMs}ms")
    }

    private fun stoppedAt() = GeofenceStorage(context).syncMetadataRepository.stoppedAt

    // ---- start ----

    @Test fun `start registers the stored fences in full mode and starts movement updates`() {
        val b = backend()
        GeofenceEngine(context, b).start()
        waitUntil { b.log.any { it.startsWith("add:") } }

        val log = b.log.toList()
        assertTrue("movement not started: $log", log.any { it.startsWith("moveStart:") })
        val removeAllAt = log.indexOf("removeAll")
        val addAt = log.indexOfFirst { it.startsWith("add:") }
        assertTrue("full register must remove first: $log", removeAllAt in 0 until addAt)
        assertEquals(setOf(fence(1).requestId, fence(2).requestId, fence(3).requestId), b.addedBatches.first().toSet())
    }

    @Test fun `movement updates use the distance of the server config and the fixed intervals`() {
        val b = backend()
        GeofenceEngine(context, b).start()
        waitUntil { b.log.any { it.startsWith("moveStart:") } }
        val distance = GeofenceConfiguration().clamped().reevaluationDistanceMeters
        assertEquals("moveStart:$distance:150000:30000", b.log.first { it.startsWith("moveStart:") })
    }

    @Test fun `start without a location permission does nothing`() {
        shadowOf(context as android.app.Application).denyPermissions(Manifest.permission.ACCESS_FINE_LOCATION)
        val b = backend()
        GeofenceEngine(context, b).start()
        Thread.sleep(300)
        assertTrue("no OS call expected: ${b.log}", b.log.isEmpty())
    }

    // ---- server switch geofenceEnabled ----

    @Test fun `server switch off at start stops the engine and persists the stop`() {
        enabled = false
        val b = backend()
        GeofenceEngine(context, b).start()

        assertNotNull("stop decision must be persisted", stoppedAt())
        assertTrue(b.log.contains("removeAll"))
        assertTrue(b.log.contains("moveStop"))
        assertTrue("nothing may be registered: ${b.log}", b.log.none { it.startsWith("add:") || it.startsWith("moveStart:") })
    }

    @Test fun `after the server switch turns on again geofence stays stopped until start is called`() {
        enabled = false
        val engine = GeofenceEngine(context, backend())
        engine.start()
        enabled = true

        val b = backend()
        val later = GeofenceEngine(context, b)
        later.restartIfNotStopped()
        later.forceResync()
        Thread.sleep(300)
        assertTrue("background channels must not restart a stopped engine: ${b.log}", b.log.isEmpty())

        later.start()
        waitUntil { b.log.any { it.startsWith("add:") } }
    }

    // ---- stop is persisted ----

    @Test fun `stop removes everything and is persisted`() {
        val b = backend()
        val engine = GeofenceEngine(context, b)
        engine.start()
        waitUntil { b.log.any { it.startsWith("add:") } }
        b.log.clear()

        engine.stop()
        assertNotNull(stoppedAt())
        assertEquals(listOf("moveStop", "removeAll"), b.log.toList())
    }

    @Test fun `a stopped engine ignores boot, silent push, organic sync and movement`() {
        val b = backend()
        val engine = GeofenceEngine(context, b)
        engine.stop()
        b.log.clear()

        engine.restartIfNotStopped()
        engine.onSilentPush()
        engine.forceResync()
        engine.onAppForeground()
        engine.handleBackendMovement("gms", here)
        Thread.sleep(300)
        assertTrue("stopped engine must stay silent: ${b.log}", b.log.isEmpty())
    }

    @Test fun `start clears the stop decision`() {
        val b = backend()
        val engine = GeofenceEngine(context, b)
        engine.stop()
        assertNotNull(stoppedAt())
        engine.start()
        assertNull(stoppedAt())
        waitUntil { b.log.any { it.startsWith("add:") } }
    }

    @Test fun `silent push on a running engine forces a full resync and is recorded`() {
        val b = backend()
        val engine = GeofenceEngine(context, b)
        engine.start()
        waitUntil { b.log.any { it.startsWith("add:") } }
        b.log.clear()

        engine.onSilentPush()
        waitUntil { b.log.any { it.startsWith("add:") } }
        assertTrue(b.log.contains("removeAll"))
        assertNotNull(engine.lastSilentPushAt())
    }

    // ---- stale backend ----

    @Test fun `a transition from a backend that is not the active one is dropped`() {
        val engine = GeofenceEngine(context, backend("gms"))
        var completed = false
        engine.handleBackendTransition("hms", GeofenceTransitions.ENTER, listOf(fence(1).requestId), here) { completed = true }
        assertTrue("onComplete must still run so the receiver can finish", completed)
        Thread.sleep(300)
        assertTrue(GeofenceStorage(context).triggerHistoryRepository.recent(10).isEmpty())
    }

    @Test fun `a movement update from a backend that is not the active one is dropped`() {
        val b = backend("gms")
        val engine = GeofenceEngine(context, b)
        var completed = false
        engine.handleBackendMovement("hms", here) { completed = true }
        assertTrue(completed)
        Thread.sleep(300)
        assertTrue(b.log.isEmpty())
    }

    @Test fun `a transition from the active backend is processed`() {
        val engine = GeofenceEngine(context, backend("gms"))
        var completed = false
        engine.handleBackendTransition("gms", GeofenceTransitions.ENTER, listOf(fence(1).requestId), here) { completed = true }
        waitUntil { completed }
        waitUntil { GeofenceStorage(context).triggerHistoryRepository.recent(10).isNotEmpty() }
        assertEquals(1, GeofenceStorage(context).triggerHistoryRepository.recent(10).size)
    }

    // ---- location ----

    @Test fun `a failing fresh fix falls back to the last known fix`() {
        val b = backend().also {
            it.freshFailure = IllegalStateException("no fix")
            it.last = here
        }
        GeofenceEngine(context, b).start()
        waitUntil { b.log.any { it.startsWith("add:") } }
        assertTrue(b.log.indexOf("fresh") < b.log.indexOf("last"))
    }

    // ---- parity: the same script on two providers leaves the same trace ----

    private fun script(id: String): List<String> {
        val b = backend(id)
        val engine = GeofenceEngine(context, b)
        engine.start()
        waitUntil { b.log.any { it.startsWith("add:") } }
        engine.onSilentPush()
        waitUntil { b.log.count { it.startsWith("add:") } >= 2 }
        engine.stop()
        waitUntil { b.log.last() == "removeAll" }
        return b.log.toList()
    }

    @Test fun `google and huawei backends receive an identical sequence of calls`() {
        val google = script("gms")
        GeofenceStorage(context).syncMetadataRepository.stoppedAt = null
        context.getSharedPreferences(RegisteredFenceStore.PREFS_FILE, 0).edit().clear().commit()
        val huawei = script("hms")
        assertEquals(google, huawei)
    }

    @Test fun `diagnostics list what was registered`() {
        val b = backend()
        val engine = GeofenceEngine(context, b)
        engine.start()
        waitUntil { engine.monitoredGeofences().size == 3 }
        assertFalse(engine.monitoredGeofences().isEmpty())
        assertEquals(listOf(1, 2, 3), engine.monitoredGeofences().map { it.geofenceId })
    }
}
