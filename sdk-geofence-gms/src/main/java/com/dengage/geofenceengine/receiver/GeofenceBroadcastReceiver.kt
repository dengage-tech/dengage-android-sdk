package com.dengage.geofenceengine.receiver

import android.content.BroadcastReceiver
import android.content.Context
import android.content.Intent
import android.location.Location
import com.dengage.geofenceengine.DengageGeofenceEngine
import com.dengage.geofence.gms.GmsLocationBackend
import com.dengage.geofenceengine.GeofenceDebugLogger
import com.dengage.sdk.util.DengageLogger
import com.google.android.gms.location.Geofence
import com.google.android.gms.location.GeofencingEvent
import com.google.android.gms.location.LocationResult

/**
 * Engine v2 OS event handler for the Google backend (doc 21 §6.6).
 * - ACTION_GEOFENCE_EVENT : `GeofencingClient` transitions → TriggerHandler
 * - ACTION_LOCATION_UPDATE: `FusedLocationProvider` PendingIntent updates → MovementListener
 *
 * Boot, provider change and app update are handled once by core's `SystemStateReceiver`. The class
 * name and the action strings are unchanged on purpose: fences an older SDK version registered hold
 * a PendingIntent to exactly this component.
 */
class GeofenceBroadcastReceiver : BroadcastReceiver() {

    override fun onReceive(context: Context, intent: Intent) {
        if (!GeofenceReceiverSupport.ensureEnabled(context, "GeofenceBroadcastReceiver")) return

        when (intent.action) {
            ACTION_GEOFENCE_EVENT -> handleGeofenceEvent(context, intent)
            ACTION_LOCATION_UPDATE -> handleLocationUpdate(context, intent)
            else -> DengageLogger.debug("GeofenceBroadcastReceiver -> unhandled action ${intent.action}")
        }
    }

    private fun handleGeofenceEvent(context: Context, intent: Intent) {
        val event = GeofencingEvent.fromIntent(intent) ?: return
        if (event.hasError()) {
            DengageLogger.error("GeofenceBroadcastReceiver -> geofence error ${event.errorCode}")
            GeofenceDebugLogger.error("Geofence OS transition error", mapOf("errorCode" to event.errorCode.toString()))
            return
        }
        val transition = event.geofenceTransition
        if (transition != Geofence.GEOFENCE_TRANSITION_ENTER &&
            transition != Geofence.GEOFENCE_TRANSITION_EXIT &&
            transition != Geofence.GEOFENCE_TRANSITION_DWELL
        ) return

        val requestIds = event.triggeringGeofences?.mapNotNull { it.requestId } ?: emptyList()
        if (requestIds.isEmpty()) return

        DengageLogger.debug("GeofenceBroadcastReceiver -> transition=$transition fences=$requestIds")
        // goAsync(): event-signal POST'u bitene kadar process'i canlı tut (arka planda ~10 sn).
        // Yoksa onReceive dönünce process dondurulup event-signal Doze'a ertelenir → push saatlerce gecikir.
        val pendingResult = goAsync()
        DengageGeofenceEngine.getInstance(context)
            .handleBackendTransition(GmsLocationBackend.ID, transition, requestIds, event.triggeringLocation) {
                pendingResult.finish()
            }
    }

    private fun handleLocationUpdate(context: Context, intent: Intent) {
        val result = LocationResult.extractResult(intent) ?: return
        val location: Location = result.lastLocation ?: return
        // goAsync(): heartbeat/sync/flush ağ işi bitene kadar process'i canlı tut.
        val pendingResult = goAsync()
        DengageGeofenceEngine.getInstance(context).handleBackendMovement(GmsLocationBackend.ID, location) {
            pendingResult.finish()
        }
    }

    companion object {
        const val ACTION_GEOFENCE_EVENT = "com.dengage.geofenceengine.ACTION_GEOFENCE_EVENT"
        const val ACTION_LOCATION_UPDATE = "com.dengage.geofenceengine.ACTION_LOCATION_UPDATE"
    }
}
