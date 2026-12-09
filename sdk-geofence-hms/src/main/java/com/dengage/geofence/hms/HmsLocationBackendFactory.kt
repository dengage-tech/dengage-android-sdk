package com.dengage.geofence.hms

import android.content.Context
import com.dengage.geofenceengine.backend.LocationBackend
import com.dengage.geofenceengine.backend.LocationBackendFactory
import com.huawei.hms.api.ConnectionResult
import com.huawei.hms.api.HuaweiApiAvailability

/**
 * Registered in `META-INF/services` so core finds the Huawei backend without naming it.
 * Mirrors the Google rule: Huawei Mobile Services count as available when present, including
 * while they update.
 */
class HmsLocationBackendFactory @JvmOverloads constructor(
    private val availability: (Context) -> Int = {
        HuaweiApiAvailability.getInstance().isHuaweiMobileServicesAvailable(it)
    }
) : LocationBackendFactory {

    override val id: String = HmsLocationBackend.ID

    override fun isAvailable(context: Context): Boolean = when (availability(context)) {
        ConnectionResult.SUCCESS,
        ConnectionResult.SERVICE_UPDATING,
        ConnectionResult.SERVICE_VERSION_UPDATE_REQUIRED -> true
        else -> false
    }

    override fun create(context: Context): LocationBackend = HmsLocationBackend(context)
}
