package com.dengage.geofenceengine.testing

import android.location.Location
import com.dengage.geofenceengine.backend.LocationBackend
import com.dengage.geofenceengine.backend.LocationBackendFactory
import com.dengage.geofenceengine.backend.MovementRequest
import com.dengage.geofenceengine.storage.model.Fence
import android.content.Context
import java.util.concurrent.CopyOnWriteArrayList

/**
 * A provider-free backend that records every call as text. The log never contains the backend id,
 * so two fakes with different ids can be compared line for line (the parity test relies on it).
 */
class FakeBackend(
    override val id: String,
    var supported: (Fence) -> Boolean = { true }
) : LocationBackend {

    val log = CopyOnWriteArrayList<String>()
    val addedBatches = CopyOnWriteArrayList<List<String>>()

    var addResult: Result<Unit> = Result.success(Unit)
    var removeFencesResult: Result<Unit> = Result.success(Unit)
    var removeAllResult: Result<Unit> = Result.success(Unit)
    var movementResult: Result<Unit> = Result.success(Unit)
    var fresh: Location? = null
    var last: Location? = null
    var freshFailure: Exception? = null

    override fun supports(fence: Fence): Boolean = supported(fence)

    override fun addFences(fences: List<Fence>, onResult: (Result<Unit>) -> Unit) {
        val ids = fences.map { it.requestId }
        addedBatches.add(ids)
        log.add("add:${ids.joinToString(",")}")
        onResult(addResult)
    }

    override fun removeFences(requestIds: List<String>, onResult: (Result<Unit>) -> Unit) {
        log.add("remove:${requestIds.joinToString(",")}")
        onResult(removeFencesResult)
    }

    override fun removeAll(onResult: (Result<Unit>) -> Unit) {
        log.add("removeAll")
        onResult(removeAllResult)
    }

    override fun startMovementUpdates(request: MovementRequest, onResult: (Result<Unit>) -> Unit) {
        log.add("moveStart:${request.minUpdateDistanceMeters}:${request.intervalMillis}:${request.fastestIntervalMillis}")
        onResult(movementResult)
    }

    override fun stopMovementUpdates() {
        log.add("moveStop")
    }

    override fun freshLocation(timeoutMillis: Long): Location? {
        log.add("fresh")
        freshFailure?.let { throw it }
        return fresh
    }

    override fun lastLocation(timeoutMillis: Long): Location? {
        log.add("last")
        return last
    }
}

class FakeFactory(
    override val id: String,
    private val available: Boolean = true,
    private val failAvailability: Boolean = false
) : LocationBackendFactory {
    val created = CopyOnWriteArrayList<FakeBackend>()
    override fun isAvailable(context: Context): Boolean {
        if (failAvailability) throw IllegalStateException("availability exploded")
        return available
    }
    override fun create(context: Context): FakeBackend = FakeBackend(id).also { created.add(it) }
}
