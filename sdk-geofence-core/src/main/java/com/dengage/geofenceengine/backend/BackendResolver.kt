package com.dengage.geofenceengine.backend

import android.content.Context
import com.dengage.sdk.data.cache.Prefs
import com.dengage.sdk.domain.configuration.model.TokenType
import com.dengage.sdk.util.DengageLogger
import java.util.ServiceConfigurationError
import java.util.ServiceLoader

/**
 * Picks the one backend that runs on this device. Exactly one backend is ever active.
 *
 * 1. Backends whose provider is not available on the device are dropped.
 * 2. Nothing left: no backend, the engine stays off.
 * 3. One left: that one.
 * 4. Several left: the provider the app uses for push (subscription token type) wins; without a
 *    preference Google wins.
 */
class BackendResolver @JvmOverloads constructor(
    private val factories: () -> List<LocationBackendFactory> = { loadFactories() },
    private val preferredId: () -> String? = { pushProviderId() }
) {

    fun select(context: Context): LocationBackendFactory? {
        val all = factories()
        if (all.isEmpty()) {
            DengageLogger.debug("BackendResolver -> no geofence backend module on the classpath")
            return null
        }
        val available = all.filter { factory ->
            try {
                factory.isAvailable(context)
            } catch (t: Throwable) {
                DengageLogger.error("BackendResolver -> ${factory.id} availability check failed: ${t.message}")
                false
            }
        }
        if (available.isEmpty()) {
            DengageLogger.debug(
                "BackendResolver -> no available backend (installed: ${all.joinToString { it.id }})"
            )
            return null
        }
        if (available.size == 1) return available.first()

        val preferred = try {
            preferredId()
        } catch (t: Throwable) {
            null
        }
        return available.firstOrNull { it.id == preferred }
            ?: available.firstOrNull { it.id == GMS_ID }
            ?: available.first()
    }

    fun find(id: String): LocationBackendFactory? = factories().firstOrNull { it.id == id }

    companion object {
        const val GMS_ID = "gms"
        const val HMS_ID = "hms"

        fun loadFactories(): List<LocationBackendFactory> {
            val result = ArrayList<LocationBackendFactory>()
            try {
                val iterator = ServiceLoader
                    .load(LocationBackendFactory::class.java, LocationBackendFactory::class.java.classLoader)
                    .iterator()
                // One broken entry (for example a class removed by a shrinker) must not hide the others.
                while (true) {
                    try {
                        if (!iterator.hasNext()) break
                        result.add(iterator.next())
                    } catch (e: ServiceConfigurationError) {
                        DengageLogger.error("BackendResolver -> skipped a backend entry: ${e.message}")
                    }
                }
            } catch (t: Throwable) {
                DengageLogger.error("BackendResolver -> backend lookup failed: ${t.message}")
            }
            return result
        }

        /** The push provider the app already chose, as a backend id (null when unknown). */
        fun pushProviderId(): String? {
            return when (Prefs.subscription?.tokenType) {
                TokenType.HUAWEI.type -> HMS_ID
                TokenType.FIREBASE.type -> GMS_ID
                else -> null
            }
        }
    }
}
