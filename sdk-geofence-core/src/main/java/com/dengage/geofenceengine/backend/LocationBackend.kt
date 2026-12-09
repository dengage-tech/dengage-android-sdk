package com.dengage.geofenceengine.backend

import android.content.Context
import android.location.Location
import com.dengage.geofenceengine.storage.model.Fence

/**
 * Neutral transition codes used by the engine. The numeric values are the ones both Google
 * (`Geofence.GEOFENCE_TRANSITION_*`) and Huawei (`Geofence.*_GEOFENCE_CONVERSION`) use, so a
 * backend can forward the provider value unchanged. Each backend module asserts this in a test.
 */
object GeofenceTransitions {
    const val ENTER = 1
    const val EXIT = 2
    const val DWELL = 4
}

/** Parameters of the distance-based movement updates (same values for every provider). */
data class MovementRequest(
    val minUpdateDistanceMeters: Int,
    val intervalMillis: Long,
    val fastestIntervalMillis: Long
)

/**
 * Service entry of a provider module. Found with `ServiceLoader`, so core never names a provider.
 * Implementations need a public no-argument constructor and must stay cheap: they are created
 * only to ask whether the provider can run on this device.
 */
interface LocationBackendFactory {
    /** Stable id stored on the device: "gms" or "hms". */
    val id: String

    /** True when the provider's services can be used on this device right now. */
    fun isAvailable(context: Context): Boolean

    fun create(context: Context): LocationBackend
}

/**
 * The only thing core knows about the operating system's location stack. A backend does plain
 * OS calls and reports the outcome. It owns no decision: the diff of fences, the record of what
 * is monitored, every check and every trigger stay in core and are therefore identical for all
 * providers.
 */
interface LocationBackend {
    val id: String

    /** Upper bound of fences the provider accepts; core never registers more than this. */
    val maxFences: Int get() = Int.MAX_VALUE

    /** False when the provider cannot represent this fence (invalid radius, coordinates, id). */
    fun supports(fence: Fence): Boolean

    fun addFences(fences: List<Fence>, onResult: (Result<Unit>) -> Unit)

    fun removeFences(requestIds: List<String>, onResult: (Result<Unit>) -> Unit)

    /** Removes everything this SDK registered, including leftovers of older SDK versions. */
    fun removeAll(onResult: (Result<Unit>) -> Unit)

    fun startMovementUpdates(request: MovementRequest, onResult: (Result<Unit>) -> Unit)

    fun stopMovementUpdates()

    /** Blocking one-shot fix. Called off the main thread. May throw. */
    fun freshLocation(timeoutMillis: Long): Location?

    /** Blocking last known fix. Called off the main thread. May throw. */
    fun lastLocation(timeoutMillis: Long): Location?
}
