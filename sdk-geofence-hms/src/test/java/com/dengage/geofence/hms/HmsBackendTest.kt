package com.dengage.geofence.hms

import android.content.Context
import androidx.test.core.app.ApplicationProvider
import com.dengage.geofenceengine.backend.LocationBackendFactory
import com.dengage.geofenceengine.storage.model.Fence
import com.dengage.sdk.domain.geofence.model.sync.GeofenceTriggerType
import com.dengage.sdk.domain.geofence.model.sync.SyncCampaign
import com.huawei.hms.api.ConnectionResult
import java.util.ServiceLoader
import org.junit.Assert.*
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config

@Config(manifest = Config.NONE)
@RunWith(RobolectricTestRunner::class)
class HmsBackendTest {
    private val context = ApplicationProvider.getApplicationContext<Context>()

    private fun fence(lat: Double = 41.0, lon: Double = 29.0, radius: Double = 150.0, dwell: Int? = null) = Fence(
        geofenceId = 1, clusterId = 1, latitude = lat, longitude = lon, radiusM = radius,
        title = "f", activeNow = true, nextStateChangeAtMillis = null, nextStateChangeTo = null,
        campaigns = if (dwell == null) emptyList() else listOf(
            SyncCampaign(1, "c", triggerType = GeofenceTriggerType.DWELL, dwellMinutes = dwell))
    )

    @Test fun `service loader finds the factory`() {
        val found = ServiceLoader.load(LocationBackendFactory::class.java, javaClass.classLoader).toList()
        assertTrue(found.any { it is HmsLocationBackendFactory && it.id == "hms" })
    }

    @Test fun `available when services are present, updating or need an update`() {
        listOf(ConnectionResult.SUCCESS, ConnectionResult.SERVICE_UPDATING, ConnectionResult.SERVICE_VERSION_UPDATE_REQUIRED)
            .forEach { assertTrue("code $it", HmsLocationBackendFactory { _ -> it }.isAvailable(context)) }
    }

    @Test fun `not available when missing, disabled or invalid`() {
        listOf(ConnectionResult.SERVICE_MISSING, ConnectionResult.SERVICE_DISABLED, ConnectionResult.SERVICE_INVALID)
            .forEach { assertFalse("code $it", HmsLocationBackendFactory { _ -> it }.isAvailable(context)) }
    }

    @Test fun `a valid fence is built with its request id`() {
        val b = HmsLocationBackend(context)
        assertEquals(fence().requestId, b.buildGeofence(fence())!!.uniqueId)
        assertTrue(b.supports(fence(dwell = 5)))
    }

    @Test fun `out of range coordinates or radius are rejected`() {
        val b = HmsLocationBackend(context)
        assertFalse(b.supports(fence(lat = 200.0)))
        assertFalse(b.supports(fence(lon = 300.0)))
        assertFalse(b.supports(fence(radius = 0.0)))
        assertFalse(b.supports(fence(radius = -5.0)))
    }

    @Test fun `neutral transition codes equal the Huawei constants`() {
        assertEquals(com.huawei.hms.location.Geofence.ENTER_GEOFENCE_CONVERSION, com.dengage.geofenceengine.backend.GeofenceTransitions.ENTER)
        assertEquals(com.huawei.hms.location.Geofence.EXIT_GEOFENCE_CONVERSION, com.dengage.geofenceengine.backend.GeofenceTransitions.EXIT)
        assertEquals(com.huawei.hms.location.Geofence.DWELL_GEOFENCE_CONVERSION, com.dengage.geofenceengine.backend.GeofenceTransitions.DWELL)
    }
}
