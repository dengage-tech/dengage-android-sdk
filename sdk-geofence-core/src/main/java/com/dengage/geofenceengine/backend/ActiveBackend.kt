package com.dengage.geofenceengine.backend

import android.content.Context
import com.dengage.geofenceengine.GeofenceEngine
import com.dengage.geofenceengine.RegisteredFenceStore
import com.dengage.sdk.util.DengageLogger

/** Remembers which backend registered the fences on this device. */
internal class ActiveBackendStore(context: Context) {

    private val prefs by lazy {
        context.applicationContext.getSharedPreferences(RegisteredFenceStore.PREFS_FILE, Context.MODE_PRIVATE)
    }

    var activeId: String?
        get() = prefs.getString(KEY_ACTIVE_BACKEND, null)
        set(value) {
            prefs.edit().putString(KEY_ACTIVE_BACKEND, value).apply()
        }

    companion object {
        private const val KEY_ACTIVE_BACKEND = "active_backend_id"
    }
}

/** Builds the engine around the backend that was selected for this device, if there is one. */
internal object GeofenceEngineFactory {

    fun create(context: Context, resolver: BackendResolver = BackendResolver()): GeofenceEngine? {
        val factory = resolver.select(context) ?: run {
            DengageLogger.debug("GeofenceEngineFactory -> no usable backend, geofence stays off")
            return null
        }
        retirePreviousBackend(context, resolver, factory.id)
        DengageLogger.debug("GeofenceEngineFactory -> backend ${factory.id}")
        return GeofenceEngine(context, factory.create(context))
    }

    /**
     * The device may switch providers (for example the user installs Google services). Fences the
     * old backend registered would stay in the OS and fire twice, so they are removed first and the
     * record that belonged to them is cleared.
     */
    private fun retirePreviousBackend(context: Context, resolver: BackendResolver, activeId: String) {
        val store = ActiveBackendStore(context)
        val previous = store.activeId
        if (previous != null && previous != activeId) {
            DengageLogger.debug("GeofenceEngineFactory -> backend changed $previous -> $activeId, cleaning up")
            try {
                val old = resolver.find(previous)
                if (old != null && old.isAvailable(context)) {
                    old.create(context).removeAll { }
                }
            } catch (t: Throwable) {
                DengageLogger.error("GeofenceEngineFactory -> cleanup of $previous failed: ${t.message}")
            }
            RegisteredFenceStore(context).saveFingerprints(emptyMap())
        }
        if (previous != activeId) store.activeId = activeId
    }
}
