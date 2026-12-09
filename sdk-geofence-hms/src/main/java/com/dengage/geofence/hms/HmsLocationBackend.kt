package com.dengage.geofence.hms

import android.annotation.SuppressLint
import android.app.PendingIntent
import android.content.Context
import android.content.Intent
import android.location.Location
import android.os.Build
import android.os.Looper
import com.dengage.geofenceengine.backend.LocationBackend
import com.dengage.geofenceengine.backend.MovementRequest
import com.dengage.geofenceengine.storage.model.Fence
import com.dengage.sdk.domain.geofence.model.sync.GeofenceTriggerType
import com.dengage.sdk.util.DengageLogger
import com.huawei.hmf.tasks.Task
import com.huawei.hms.location.Geofence
import com.huawei.hms.location.GeofenceRequest
import com.huawei.hms.location.GeofenceService
import com.huawei.hms.location.LocationCallback
import com.huawei.hms.location.LocationRequest
import com.huawei.hms.location.LocationResult
import com.huawei.hms.location.LocationServices
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.TimeoutException

/**
 * Huawei Location Kit implementation of [LocationBackend]. It mirrors the Google backend call for
 * call: same transitions (enter, exit, dwell), same initial enter trigger, same never-expire fences,
 * same distance-based movement updates without batching. Every check, the diff and the record of
 * what is monitored live in core, so both providers behave the same.
 */
@SuppressLint("MissingPermission")
internal class HmsLocationBackend(private val context: Context) : LocationBackend {

    override val id: String = ID

    private val geofenceService: GeofenceService = LocationServices.getGeofenceService(context)
    private val locationClient = LocationServices.getFusedLocationProviderClient(context)

    override fun supports(fence: Fence): Boolean = buildGeofence(fence) != null

    override fun addFences(fences: List<Fence>, onResult: (Result<Unit>) -> Unit) {
        val osFences = fences.mapNotNull { buildGeofence(it) }
        if (osFences.isEmpty()) {
            onResult(Result.success(Unit)); return
        }
        val request = GeofenceRequest.Builder()
            .setInitConversions(GeofenceRequest.ENTER_INIT_CONVERSION)
            .createGeofenceList(osFences)
            .build()
        geofenceService.createGeofenceList(request, geofencePendingIntent())
            .addOnSuccessListener { onResult(Result.success(Unit)) }
            .addOnFailureListener { onResult(Result.failure(it)) }
    }

    override fun removeFences(requestIds: List<String>, onResult: (Result<Unit>) -> Unit) {
        // List<String> overload: removes only these fences, not every fence of the app.
        geofenceService.deleteGeofenceList(requestIds).addOnCompleteListener { onResult(it.asResult()) }
    }

    override fun removeAll(onResult: (Result<Unit>) -> Unit) {
        geofenceService.deleteGeofenceList(geofencePendingIntent())
            .addOnCompleteListener { onResult(it.asResult()) }
    }

    override fun startMovementUpdates(request: MovementRequest, onResult: (Result<Unit>) -> Unit) {
        val locationRequest = LocationRequest()
            .setPriority(LocationRequest.PRIORITY_BALANCED_POWER_ACCURACY)
            .setInterval(request.intervalMillis)
            .setFastestInterval(request.fastestIntervalMillis)
            .setSmallestDisplacement(request.minUpdateDistanceMeters.toFloat())
            // No batching: a location update is what triggers a reeval, so a late one delays top-N
            // register, sync and the containment check (same reasoning as the Google backend).
            .setMaxWaitTime(0)
        locationClient.requestLocationUpdates(locationRequest, locationPendingIntent())
            .addOnSuccessListener { onResult(Result.success(Unit)) }
            .addOnFailureListener { onResult(Result.failure(it)) }
    }

    override fun stopMovementUpdates() {
        locationClient.removeLocationUpdates(locationPendingIntent())
    }

    override fun freshLocation(timeoutMillis: Long): Location? {
        val latch = CountDownLatch(1)
        var fix: Location? = null
        var failure: Exception? = null
        val callback = object : LocationCallback() {
            override fun onLocationResult(result: LocationResult?) {
                fix = result?.lastLocation
                latch.countDown()
            }
        }
        val request = LocationRequest()
            .setPriority(LocationRequest.PRIORITY_BALANCED_POWER_ACCURACY)
            .setNumUpdates(1)
        locationClient.requestLocationUpdates(request, callback, Looper.getMainLooper())
            .addOnFailureListener {
                failure = it
                latch.countDown()
            }
        try {
            if (!latch.await(timeoutMillis, TimeUnit.MILLISECONDS)) throw TimeoutException("fresh location")
        } finally {
            locationClient.removeLocationUpdates(callback)
        }
        failure?.let { throw it }
        return fix
    }

    override fun lastLocation(timeoutMillis: Long): Location? {
        val latch = CountDownLatch(1)
        var fix: Location? = null
        var failure: Exception? = null
        locationClient.lastLocation
            .addOnSuccessListener {
                fix = it
                latch.countDown()
            }
            .addOnFailureListener {
                failure = it
                latch.countDown()
            }
        if (!latch.await(timeoutMillis, TimeUnit.MILLISECONDS)) throw TimeoutException("last location")
        failure?.let { throw it }
        return fix
    }

    /** Same content as the Google fence: circle, never expires, enter + exit, plus dwell when asked. */
    internal fun buildGeofence(fence: Fence): Geofence? {
        return try {
            var conversions = Geofence.ENTER_GEOFENCE_CONVERSION or Geofence.EXIT_GEOFENCE_CONVERSION
            val dwellMinutes = fence.campaigns
                .filter { it.triggerType == GeofenceTriggerType.DWELL }
                .mapNotNull { it.dwellMinutes }
                .maxOrNull()

            val builder = Geofence.Builder()
                .setUniqueId(fence.requestId)
                .setRoundArea(fence.latitude, fence.longitude, fence.radiusM.toFloat())
                .setValidContinueTime(Geofence.GEOFENCE_NEVER_EXPIRE)

            if (dwellMinutes != null && dwellMinutes > 0) {
                conversions = conversions or Geofence.DWELL_GEOFENCE_CONVERSION
                builder.setDwellDelayTime(dwellMinutes * 60_000)
            }

            builder.setConversions(conversions).build()
        } catch (e: Exception) {
            DengageLogger.error("HmsLocationBackend -> build failed for ${fence.requestId}: ${e.message}")
            null
        }
    }

    private fun geofencePendingIntent(): PendingIntent =
        pendingIntent(HmsGeofenceReceiver.ACTION_GEOFENCE_EVENT, GEOFENCE_REQUEST_CODE)

    private fun locationPendingIntent(): PendingIntent =
        pendingIntent(HmsGeofenceReceiver.ACTION_LOCATION_UPDATE, LOCATION_REQUEST_CODE)

    private fun pendingIntent(action: String, requestCode: Int): PendingIntent {
        val intent = Intent(context, HmsGeofenceReceiver::class.java).setAction(action)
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
        const val ID = "hms"

        private const val GEOFENCE_REQUEST_CODE = 0xD6F4
        private const val LOCATION_REQUEST_CODE = 0xD6F5
    }
}
