package com.dengage.geofence.gms

import android.content.Context
import com.dengage.geofenceengine.backend.LocationBackend
import com.dengage.geofenceengine.backend.LocationBackendFactory
import com.google.android.gms.common.ConnectionResult
import com.google.android.gms.common.GoogleApiAvailability

/**
 * Registered in `META-INF/services` so core finds the Google backend without naming it.
 * Google services count as available when they are present, including while they update:
 * the previous implementation ran on those devices too, so behaviour there does not change.
 */
class GmsLocationBackendFactory @JvmOverloads constructor(
    private val availability: (Context) -> Int = {
        GoogleApiAvailability.getInstance().isGooglePlayServicesAvailable(it)
    }
) : LocationBackendFactory {

    override val id: String = GmsLocationBackend.ID

    override fun isAvailable(context: Context): Boolean = when (availability(context)) {
        ConnectionResult.SUCCESS,
        ConnectionResult.SERVICE_UPDATING,
        ConnectionResult.SERVICE_VERSION_UPDATE_REQUIRED -> true
        else -> false
    }

    override fun create(context: Context): LocationBackend = GmsLocationBackend(context)
}
