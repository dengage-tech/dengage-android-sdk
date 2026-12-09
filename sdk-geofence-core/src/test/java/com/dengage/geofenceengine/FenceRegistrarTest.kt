package com.dengage.geofenceengine

import androidx.test.core.app.ApplicationProvider
import com.dengage.geofenceengine.FenceRegistrar.RegisterMode
import com.dengage.geofenceengine.storage.model.Fence
import com.dengage.geofenceengine.testing.FakeBackend
import com.dengage.sdk.domain.geofence.model.sync.GeofenceTriggerType
import com.dengage.sdk.domain.geofence.model.sync.SyncCampaign
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config

/** The diff, the full re-register and the record: provider independent, so tested with a fake. */
@Config(manifest = Config.NONE)
@RunWith(RobolectricTestRunner::class)
class FenceRegistrarTest {

    private val context = ApplicationProvider.getApplicationContext<android.content.Context>()
    private lateinit var backend: FakeBackend
    private lateinit var registrar: FenceRegistrar

    private fun fence(id: Int, radius: Double = 150.0, dwell: Int? = null, cluster: Int = 1) = Fence(
        geofenceId = id, clusterId = cluster, latitude = 41.0, longitude = 29.0, radiusM = radius,
        title = "f$id", activeNow = true, nextStateChangeAtMillis = null, nextStateChangeTo = null,
        campaigns = if (dwell == null) emptyList() else listOf(
            SyncCampaign(1, "c", triggerType = GeofenceTriggerType.DWELL, dwellMinutes = dwell)
        )
    )

    @Before fun setup() {
        com.dengage.sdk.util.ContextHolder.context = context
        context.getSharedPreferences(RegisteredFenceStore.PREFS_FILE, 0).edit().clear().commit()
        backend = FakeBackend("gms")
        registrar = FenceRegistrar(context, backend)
    }

    @Test fun `first diff adds every fence and records them`() {
        registrar.register(listOf(fence(1), fence(2)), RegisterMode.DIFF)
        assertEquals(listOf("add:${fence(1).requestId},${fence(2).requestId}"), backend.log.toList())
        assertEquals(setOf(fence(1).requestId, fence(2).requestId), registrar.registeredFenceRequestIds().toSet())
    }

    @Test fun `an unchanged set is a no-op`() {
        registrar.register(listOf(fence(1), fence(2)))
        backend.log.clear()
        registrar.register(listOf(fence(1), fence(2)))
        assertTrue(backend.log.isEmpty())
    }

    @Test fun `only the changed and the new fence are added, the removed one is removed`() {
        registrar.register(listOf(fence(1), fence(2), fence(3)))
        backend.log.clear()
        registrar.register(listOf(fence(1), fence(2, radius = 300.0), fence(4)))
        assertEquals(
            listOf("remove:${fence(3).requestId}", "add:${fence(2).requestId},${fence(4).requestId}"),
            backend.log.toList()
        )
    }

    @Test fun `a changed dwell time counts as a change`() {
        registrar.register(listOf(fence(1, dwell = 5)))
        backend.log.clear()
        registrar.register(listOf(fence(1, dwell = 10)))
        assertEquals(listOf("add:${fence(1).requestId}"), backend.log.toList())
    }

    @Test fun `a failed add is not recorded and the next diff retries it`() {
        backend.addResult = Result.failure(IllegalStateException("over limit"))
        registrar.register(listOf(fence(1)))
        assertTrue(registrar.registeredFenceRequestIds().isEmpty())

        backend.addResult = Result.success(Unit)
        backend.log.clear()
        registrar.register(listOf(fence(1)))
        assertEquals(listOf("add:${fence(1).requestId}"), backend.log.toList())
        assertEquals(listOf(fence(1).requestId), registrar.registeredFenceRequestIds())
    }

    @Test fun `a failed add keeps the fences that were already registered`() {
        registrar.register(listOf(fence(1)))
        backend.addResult = Result.failure(IllegalStateException("boom"))
        registrar.register(listOf(fence(1), fence(2)))
        assertEquals(listOf(fence(1).requestId), registrar.registeredFenceRequestIds())
    }

    @Test fun `a failed removal does not stop the add`() {
        registrar.register(listOf(fence(1)))
        backend.removeFencesResult = Result.failure(IllegalStateException("remove failed"))
        backend.log.clear()
        registrar.register(listOf(fence(2)))
        assertEquals(listOf("remove:${fence(1).requestId}", "add:${fence(2).requestId}"), backend.log.toList())
        assertEquals(listOf(fence(2).requestId), registrar.registeredFenceRequestIds())
    }

    @Test fun `full mode removes everything first and then adds the whole set`() {
        registrar.register(listOf(fence(1), fence(2)))
        backend.log.clear()
        registrar.register(listOf(fence(1), fence(2)), RegisterMode.FULL)
        assertEquals(listOf("removeAll", "add:${fence(1).requestId},${fence(2).requestId}"), backend.log.toList())
    }

    @Test fun `full mode with no fences only clears`() {
        registrar.register(listOf(fence(1)))
        backend.log.clear()
        registrar.register(emptyList(), RegisterMode.FULL)
        assertEquals(listOf("removeAll"), backend.log.toList())
        assertTrue(registrar.registeredFenceRequestIds().isEmpty())
    }

    @Test fun `a failed full add leaves an empty record so the next diff re-adds everything`() {
        backend.addResult = Result.failure(IllegalStateException("boom"))
        registrar.register(listOf(fence(1)), RegisterMode.FULL)
        assertTrue(registrar.registeredFenceRequestIds().isEmpty())

        backend.addResult = Result.success(Unit)
        backend.log.clear()
        registrar.register(listOf(fence(1)), RegisterMode.DIFF)
        assertEquals(listOf("add:${fence(1).requestId}"), backend.log.toList())
    }

    @Test fun `fences the provider cannot represent are neither added nor recorded`() {
        backend.supported = { it.radiusM > 0 }
        registrar.register(listOf(fence(1), fence(2, radius = 0.0)))
        assertEquals(listOf("add:${fence(1).requestId}"), backend.log.toList())
        assertEquals(listOf(fence(1).requestId), registrar.registeredFenceRequestIds())
    }

    @Test fun `a registered fence that becomes unrepresentable is removed`() {
        registrar.register(listOf(fence(1)))
        backend.supported = { false }
        backend.log.clear()
        registrar.register(listOf(fence(1)))
        assertEquals(listOf("remove:${fence(1).requestId}"), backend.log.toList())
    }

    @Test fun `removeAll clears the record and calls the backend`() {
        registrar.register(listOf(fence(1)))
        backend.log.clear()
        var done = false
        registrar.removeAll { done = true }
        assertTrue(done)
        assertEquals(listOf("removeAll"), backend.log.toList())
        assertTrue(registrar.registeredFenceRequestIds().isEmpty())
    }

    @Test fun `removeAll still completes when the backend reports a failure`() {
        backend.removeAllResult = Result.failure(IllegalStateException("x"))
        var done = false
        registrar.removeAll { done = true }
        assertTrue(done)
    }

    @Test fun `the record survives a new registrar instance (process restart)`() {
        registrar.register(listOf(fence(1)))
        val restarted = FenceRegistrar(context, FakeBackend("gms"))
        assertEquals(listOf(fence(1).requestId), restarted.registeredFenceRequestIds())
    }
}
