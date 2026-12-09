package com.dengage.geofenceengine

import com.dengage.geofenceengine.backend.LocationBackend
import com.dengage.geofenceengine.backend.MovementRequest
import com.dengage.sdk.util.DengageLogger

/**
 * Movement listener (doc 21 §6.5). Starts and stops the distance-based location updates of the
 * active backend and remembers whether they run. Updates are delivered by the backend's receiver,
 * through a PendingIntent, so delivery works in background and in kill state.
 */
internal class MovementListener(private val backend: LocationBackend) {

    @Volatile
    private var active = false
    private var activeMinDistance = -1

    val isActive: Boolean get() = active

    fun start(minUpdateDistanceMeters: Int, intervalMillis: Long = DEFAULT_INTERVAL_MS) {
        if (active && activeMinDistance == minUpdateDistanceMeters) return
        stop()
        backend.startMovementUpdates(
            MovementRequest(minUpdateDistanceMeters, intervalMillis, FASTEST_INTERVAL_MS)
        ) { result ->
            result.fold(
                onSuccess = {
                    active = true
                    activeMinDistance = minUpdateDistanceMeters
                    DengageLogger.debug("MovementListener -> started (minDistance=${minUpdateDistanceMeters}m)")
                },
                onFailure = {
                    DengageLogger.error("MovementListener -> start failed: ${it.message}")
                }
            )
        }
    }

    fun stop() {
        backend.stopMovementUpdates()
        active = false
        activeMinDistance = -1
        DengageLogger.debug("MovementListener -> stopped")
    }

    companion object {
        const val DEFAULT_INTERVAL_MS = 150_000L
        const val FASTEST_INTERVAL_MS = 30_000L
    }
}
