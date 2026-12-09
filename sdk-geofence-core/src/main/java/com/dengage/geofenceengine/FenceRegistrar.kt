package com.dengage.geofenceengine

import android.content.Context
import com.dengage.geofenceengine.backend.LocationBackend
import com.dengage.geofenceengine.storage.model.Fence
import com.dengage.sdk.domain.geofence.model.sync.GeofenceTriggerType
import com.dengage.sdk.util.DengageLogger

/**
 * Registers fences with the active [LocationBackend] and keeps the record of what is monitored.
 *
 * This is the provider-independent half of the former `OsGeofenceRegistrar`: the diff, the full
 * re-register, the content fingerprint and the record. The backend only adds, removes and reports
 * success or failure. A fence enters the record only after the backend reported success, so a
 * failed registration is retried by the next diff (self-healing).
 */
internal class FenceRegistrar(
    context: Context,
    private val backend: LocationBackend
) {

    private val store = RegisteredFenceStore(context)

    /**
     * - [DIFF]: only fences that left, arrived or changed are touched. An unchanged fence is kept, so
     *   the OS dwell timer is not reset and no exit is missed while unregistering.
     * - [FULL]: remove all and register everything again. Repair channel (boot, forceResync, silent
     *   push, provider change): the record may have drifted from the OS.
     */
    enum class RegisterMode { DIFF, FULL }

    fun register(fences: List<Fence>, mode: RegisterMode = RegisterMode.DIFF) {
        if (mode == RegisterMode.FULL) {
            fullRegister(fences)
            return
        }

        // requestId -> (fence, content fingerprint), only for fences the provider can represent
        val targetById: Map<String, Pair<Fence, String>> = fences
            .filter { backend.supports(it) }
            .associate { it.requestId to (it to fingerprint(it)) }
        val registered = store.loadFingerprints()

        val toRemove = (registered.keys - targetById.keys).toList()
        // New or changed content: add is enough, the provider replaces the same requestId.
        val toAdd = targetById
            .filter { (requestId, entry) -> registered[requestId] != entry.second }
            .map { it.value.first }

        if (toRemove.isEmpty() && toAdd.isEmpty()) {
            DengageLogger.debug("FenceRegistrar -> diff no-op (${targetById.size} fences unchanged)")
            return
        }
        DengageLogger.debug(
            "FenceRegistrar -> diff: +${toAdd.size} -${toRemove.size} =${targetById.size - toAdd.size}"
        )

        val afterRemove: () -> Unit = afterRemove@{
            val survivors = (registered - toRemove.toSet()).toMutableMap()
            if (toAdd.isEmpty()) {
                store.saveFingerprints(survivors)
                return@afterRemove
            }
            backend.addFences(toAdd) { result ->
                result.fold(
                    onSuccess = {
                        toAdd.forEach { survivors[it.requestId] = targetById.getValue(it.requestId).second }
                        store.saveFingerprints(survivors)
                        DengageLogger.debug("FenceRegistrar -> diff registered ${toAdd.size} fences")
                    },
                    onFailure = { e ->
                        // Added or changed fences stay out of the record, so the next diff retries them.
                        toAdd.forEach { survivors.remove(it.requestId) }
                        store.saveFingerprints(survivors)
                        DengageLogger.error("FenceRegistrar -> diff register failed: ${e.message}")
                        GeofenceDebugLogger.error(
                            "Geofence OS diff register failed",
                            mapOf("error" to (e.message ?: "unknown"), "add" to toAdd.size.toString())
                        )
                    }
                )
            }
        }

        if (toRemove.isEmpty()) {
            afterRemove()
        } else {
            // Continue whether or not the removal succeeded, as the previous implementation did.
            backend.removeFences(toRemove) { afterRemove() }
        }
    }

    private fun fullRegister(fences: List<Fence>) {
        removeAll {
            if (fences.isEmpty()) {
                DengageLogger.debug("FenceRegistrar -> nothing to register")
                return@removeAll
            }
            val entries = fences.filter { backend.supports(it) }
            if (entries.isEmpty()) return@removeAll

            backend.addFences(entries) { result ->
                result.fold(
                    onSuccess = {
                        DengageLogger.debug("FenceRegistrar -> registered ${entries.size} fences")
                        // No provider can list what it monitors, so the record is kept here for the
                        // diff and for diagnostics.
                        store.saveFingerprints(entries.associate { it.requestId to fingerprint(it) })
                    },
                    onFailure = { e ->
                        DengageLogger.error("FenceRegistrar -> register failed: ${e.message}")
                        store.saveFingerprints(emptyMap())
                        GeofenceDebugLogger.error(
                            "Geofence OS register failed",
                            mapOf("error" to (e.message ?: "unknown"), "count" to entries.size.toString())
                        )
                    }
                )
            }
        }
    }

    /** Content fingerprint: geometry plus dwell time. A change means the OS definition is stale. */
    private fun fingerprint(fence: Fence): String {
        val dwellMinutes = fence.campaigns
            .filter { it.triggerType == GeofenceTriggerType.DWELL }
            .mapNotNull { it.dwellMinutes }
            .maxOrNull() ?: 0
        return "${fence.latitude}|${fence.longitude}|${fence.radiusM}|$dwellMinutes"
    }

    /** Request ids of the fences most recently registered successfully (diagnostics). */
    fun registeredFenceRequestIds(): List<String> = store.load()

    fun removeAll(onComplete: () -> Unit = {}) {
        store.saveFingerprints(emptyMap())
        backend.removeAll { onComplete() }
    }
}

/**
 * Persists the request ids and content fingerprints of the fences registered with the OS.
 *
 * No provider offers a query for what it monitors, so the record is kept here: "our last successful
 * register", not "the OS truth". It can drift (reboot, location toggle, services update), which is
 * why the repair channels register in full mode and skip the diff.
 *
 * The preference file and key are unchanged from the former implementation, so an app that updates
 * keeps its record.
 */
internal class RegisteredFenceStore(context: Context) {

    private val prefs by lazy {
        context.applicationContext.getSharedPreferences(PREFS_FILE, Context.MODE_PRIVATE)
    }

    fun saveFingerprints(map: Map<String, String>) {
        prefs.edit()
            .putStringSet(KEY_FINGERPRINTS, map.map { "${it.key}=${it.value}" }.toSet())
            .apply()
    }

    fun loadFingerprints(): Map<String, String> =
        prefs.getStringSet(KEY_FINGERPRINTS, emptySet()).orEmpty()
            .mapNotNull { entry ->
                val idx = entry.indexOf('=')
                if (idx <= 0) null else entry.substring(0, idx) to entry.substring(idx + 1)
            }
            .toMap()

    fun load(): List<String> = loadFingerprints().keys.toList()

    companion object {
        const val PREFS_FILE = "dengage_geofence_engine_prefs"
        const val KEY_FINGERPRINTS = "registered_fence_fingerprints"
    }
}
