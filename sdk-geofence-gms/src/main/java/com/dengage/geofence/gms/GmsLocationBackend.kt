package com.dengage.geofence.gms

import android.annotation.SuppressLint
import android.app.PendingIntent
import android.content.Context
import android.content.Intent
import android.location.Location
import android.os.Build
import com.dengage.geofence.manager.GeofenceLocationReceiver
import com.dengage.geofenceengine.GeofenceDebugLogger
import com.dengage.geofenceengine.backend.LocationBackend
import com.dengage.geofenceengine.backend.MovementRequest
import com.dengage.geofenceengine.receiver.GeofenceBroadcastReceiver
import com.dengage.geofenceengine.storage.model.Fence
import com.dengage.sdk.domain.geofence.model.sync.GeofenceTriggerType
import com.dengage.sdk.util.DengageLogger
import com.google.android.gms.location.Geofence
import com.google.android.gms.location.GeofencingClient
import com.google.android.gms.location.GeofencingRequest
import com.google.android.gms.location.LocationRequest
import com.google.android.gms.location.LocationServices
import com.google.android.gms.location.Priority
import com.google.android.gms.tasks.CancellationTokenSource
import com.google.android.gms.tasks.Task
import com.google.android.gms.tasks.Tasks
import java.util.concurrent.TimeUnit

/**
 * Google Play Services implementation of [LocationBackend]: the OS-facing half of the former
 * `OsGeofenceRegistrar` and `MovementListener`. Behaviour is unchanged; the diff, the record and
 * every check live in core.
 *
 * `setInitialTrigger(ENTER)` is set on every register: after a long displacement (a flight) a device
 * that is already inside a fence gets an immediate enter event (airport scenario).
 */
@SuppressLint("MissingPermission")
internal class GmsLocationBackend(private val context: Context) : LocationBackend {

    override val id: String = ID

    private val geofencingClient: GeofencingClient = LocationServices.getGeofencingClient(context)
    private val locationClient = LocationServices.getFusedLocationProviderClient(context)

    override fun supports(fence: Fence): Boolean = buildGeofence(fence) != null

    override fun addFences(fences: List<Fence>, onResult: (Result<Unit>) -> Unit) {
        val osFences = fences.mapNotNull { buildGeofence(it) }
        if (osFences.isEmpty()) {
            onResult(Result.success(Unit)); return
        }
        val request = GeofencingRequest.Builder()
            .setInitialTrigger(GeofencingRequest.INITIAL_TRIGGER_ENTER)
            .addGeofences(osFences)
            .build()
        geofencingClient.addGeofences(request, geofencePendingIntent())
            .addOnSuccessListener { onResult(Result.success(Unit)) }
            .addOnFailureListener { onResult(Result.failure(it)) }
    }

    override fun removeFences(requestIds: List<String>, onResult: (Result<Unit>) -> Unit) {
        // DİKKAT: List<String> overload — the PendingIntent overload would remove ALL geofences.
        geofencingClient.removeGeofences(requestIds).addOnCompleteListener { onResult(it.asResult()) }
    }

    override fun removeAll(onResult: (Result<Unit>) -> Unit) {
        // Leftover geofences of the v1 engine were registered with v1's own PendingIntents, so
        // removing ours does not delete them (migration cleanup).
        removeLegacyV1Geofences()
        geofencingClient.removeGeofences(geofencePendingIntent())
            .addOnCompleteListener { onResult(it.asResult()) }
    }

    override fun startMovementUpdates(request: MovementRequest, onResult: (Result<Unit>) -> Unit) {
        val locationRequest = LocationRequest.Builder(
            Priority.PRIORITY_BALANCED_POWER_ACCURACY, request.intervalMillis
        )
            .setMinUpdateDistanceMeters(request.minUpdateDistanceMeters.toFloat())
            .setMinUpdateIntervalMillis(request.fastestIntervalMillis)
            // Disable location batching (doc 22 §2.2): by default FLP may buffer fixes and deliver
            // them in bulk. Here a location update is not just a location, it is what triggers a
            // reeval, so a late one delays top-N register, sync and the containment check as well.
            // Does not beat Doze; only removes batched-delivery latency outside of Doze.
            .setMaxUpdateDelayMillis(0)
            .build()
        locationClient.requestLocationUpdates(locationRequest, locationPendingIntent())
            .addOnSuccessListener { onResult(Result.success(Unit)) }
            .addOnFailureListener { onResult(Result.failure(it)) }
    }

    override fun stopMovementUpdates() {
        locationClient.removeLocationUpdates(locationPendingIntent())
    }

    override fun freshLocation(timeoutMillis: Long): Location? = Tasks.await(
        locationClient.getCurrentLocation(
            Priority.PRIORITY_BALANCED_POWER_ACCURACY,
            CancellationTokenSource().token
        ),
        timeoutMillis, TimeUnit.MILLISECONDS
    )

    override fun lastLocation(timeoutMillis: Long): Location? =
        Tasks.await(locationClient.lastLocation, timeoutMillis, TimeUnit.MILLISECONDS)

    private fun removeLegacyV1Geofences() {
        try {
            geofencingClient.removeGeofences(GeofenceLocationReceiver.getSyncedGeofencesPendingIntent(context))
            geofencingClient.removeGeofences(GeofenceLocationReceiver.getBubbleGeofencePendingIntent(context))
            DengageLogger.debug("GmsLocationBackend -> removed legacy v1 geofences")
        } catch (e: Exception) {
            DengageLogger.error("GmsLocationBackend -> legacy v1 cleanup failed: ${e.message}")
        }
    }

    internal fun buildGeofence(fence: Fence): Geofence? {
        return try {
            var transitions = Geofence.GEOFENCE_TRANSITION_ENTER or Geofence.GEOFENCE_TRANSITION_EXIT
            val dwellMinutes = fence.campaigns
                .filter { it.triggerType == GeofenceTriggerType.DWELL }
                .mapNotNull { it.dwellMinutes }
                .maxOrNull()

            val builder = Geofence.Builder()
                .setRequestId(fence.requestId)
                .setCircularRegion(fence.latitude, fence.longitude, fence.radiusM.toFloat())
                .setExpirationDuration(Geofence.NEVER_EXPIRE)

            if (dwellMinutes != null && dwellMinutes > 0) {
                transitions = transitions or Geofence.GEOFENCE_TRANSITION_DWELL
                builder.setLoiteringDelay(dwellMinutes * 60_000)
            }

            builder.setTransitionTypes(transitions).build()
        } catch (e: Exception) {
            DengageLogger.error("GmsLocationBackend -> build failed for ${fence.requestId}: ${e.message}")
            null
        }
    }

    private fun geofencePendingIntent(): PendingIntent =
        pendingIntent(GeofenceBroadcastReceiver.ACTION_GEOFENCE_EVENT, GEOFENCE_REQUEST_CODE)

    private fun locationPendingIntent(): PendingIntent =
        pendingIntent(GeofenceBroadcastReceiver.ACTION_LOCATION_UPDATE, LOCATION_REQUEST_CODE)

    private fun pendingIntent(action: String, requestCode: Int): PendingIntent {
        val intent = Intent(context, GeofenceBroadcastReceiver::class.java).setAction(action)
        var flags = PendingIntent.FLAG_UPDATE_CURRENT
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.S) {
            flags = flags or PendingIntent.FLAG_MUTABLE
        }
        return PendingIntent.getBroadcast(context, requestCode, intent, flags)
    }

    private fun Task<Void>.asResult(): Result<Unit> =
        if (isSuccessful) Result.success(Unit)
        else Result.failure(exception ?: IllegalStateException("task failed"))

    companion object {
        const val ID = "gms"

        // Same request codes as before: an older SDK version registered with these.
        private const val GEOFENCE_REQUEST_CODE = 0xD6F2
        private const val LOCATION_REQUEST_CODE = 0xD6F3
    }
}
