package com.dengage.geofence.hms

import android.content.BroadcastReceiver
import android.content.Context
import android.content.Intent
import android.location.Location
import com.dengage.geofenceengine.DengageGeofenceEngine
import com.dengage.geofenceengine.GeofenceDebugLogger
import com.dengage.geofenceengine.backend.GeofenceTransitions
import com.dengage.geofenceengine.receiver.GeofenceReceiverSupport
import com.dengage.sdk.util.DengageLogger
import com.huawei.hms.location.GeofenceData
import com.huawei.hms.location.LocationResult

/**
 * OS callbacks of the Huawei backend. The Intent is turned into the same neutral call the Google
 * receiver makes, so core handles both identically:
 * - ACTION_GEOFENCE_EVENT : Huawei geofence conversions → TriggerHandler
 * - ACTION_LOCATION_UPDATE: fused location PendingIntent updates → MovementListener
 */
class HmsGeofenceReceiver : BroadcastReceiver() {

    override fun onReceive(context: Context, intent: Intent) {
        if (!GeofenceReceiverSupport.ensureEnabled(context, "HmsGeofenceReceiver")) return

        when (intent.action) {
            ACTION_GEOFENCE_EVENT -> handleGeofenceEvent(context, intent)
            ACTION_LOCATION_UPDATE -> handleLocationUpdate(context, intent)
            else -> DengageLogger.debug("HmsGeofenceReceiver -> unhandled action ${intent.action}")
        }
    }

    private fun handleGeofenceEvent(context: Context, intent: Intent) {
        val data = GeofenceData.getDataFromIntent(intent) ?: return
        if (data.isFailure) {
            DengageLogger.error("HmsGeofenceReceiver -> geofence error ${data.errorCode}")
            GeofenceDebugLogger.error("Geofence OS transition error", mapOf("errorCode" to data.errorCode.toString()))
            return
        }
        val transition = data.conversion
        if (transition != GeofenceTransitions.ENTER &&
            transition != GeofenceTransitions.EXIT &&
            transition != GeofenceTransitions.DWELL
        ) return

        val requestIds = data.convertingGeofenceList?.mapNotNull { it.uniqueId } ?: emptyList()
        if (requestIds.isEmpty()) return

        DengageLogger.debug("HmsGeofenceReceiver -> transition=$transition fences=$requestIds")
        // goAsync(): keep the process alive until the event-signal POST is done (about 10 s in the
        // background); otherwise the process is frozen and the event is delayed to a Doze window.
        val pendingResult = goAsync()
        DengageGeofenceEngine.getInstance(context)
            .handleBackendTransition(HmsLocationBackend.ID, transition, requestIds, data.convertingLocation) {
                pendingResult.finish()
            }
    }

    private fun handleLocationUpdate(context: Context, intent: Intent) {
        val result = LocationResult.extractResult(intent) ?: return
        val location: Location = result.lastLocation ?: return
        // goAsync(): keep the process alive until heartbeat, sync and flush network work is done.
        val pendingResult = goAsync()
        DengageGeofenceEngine.getInstance(context).handleBackendMovement(HmsLocationBackend.ID, location) {
            pendingResult.finish()
        }
    }

    companion object {
        const val ACTION_GEOFENCE_EVENT = "com.dengage.geofence.hms.ACTION_GEOFENCE_EVENT"
        const val ACTION_LOCATION_UPDATE = "com.dengage.geofence.hms.ACTION_LOCATION_UPDATE"
    }
}
