package com.dengage.geofenceengine.receiver

import android.content.Context
import androidx.annotation.RestrictTo
import com.dengage.sdk.Dengage
import com.dengage.sdk.data.cache.Prefs
import com.dengage.sdk.util.DengageLogger

/**
 * Entry check shared by every receiver, core's and the backends'. It lives in core so the server
 * switch `geofenceEnabled` behaves the same for every provider.
 */
@RestrictTo(RestrictTo.Scope.LIBRARY_GROUP)
object GeofenceReceiverSupport {

    @JvmStatic
    fun ensureEnabled(context: Context, tag: String): Boolean {
        if (!Dengage.initialized) {
            Dengage.init(context = context, initForGeofence = true)
        }
        val params = Prefs.sdkParameters
        if (params != null && !params.geofenceEnabled) {
            DengageLogger.debug("$tag -> geofence disabled by server config")
            return false
        }
        return true
    }
}
