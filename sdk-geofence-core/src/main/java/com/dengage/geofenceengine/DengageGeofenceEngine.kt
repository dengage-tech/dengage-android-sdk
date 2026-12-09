package com.dengage.geofenceengine

import android.app.Activity
import android.content.Context
import android.location.Location
import androidx.annotation.RestrictTo
import com.dengage.geofence.manager.GeofencePermissionsHelper
import com.dengage.geofenceengine.backend.GeofenceEngineFactory
import com.dengage.sdk.Dengage
import com.dengage.sdk.data.cache.Prefs
import com.dengage.sdk.util.ContextHolder
import com.dengage.sdk.util.DengageLogger
import com.google.firebase.messaging.RemoteMessage

/**
 * Geofence Engine v2 public API (doc 21 §6.4).
 *
 * Mevcut `com.dengage.geofence.manager` (v1) ile coexist eder; hangi engine'in aktif olduğu
 * server feature flag / `geofenceEnabled` ile yönetilir. Faz 1'de organik sync kullanılır
 * (push delivery + app lifecycle + movement); disiplinli garanti silent push Faz 2'dedir.
 */
class DengageGeofenceEngine private constructor(context: Context) {

    private val appContext = context.applicationContext

    /**
     * The orchestrator around the backend selected for this device (Google or Huawei). Null when no
     * backend module is installed or none is available: geofence then stays off, nothing crashes.
     */
    private val engine: GeofenceEngine? = GeofenceEngineFactory.create(appContext)

    fun start(integrationKey: String) {
        start()
    }

    fun start() {
        DengageLogger.verbose("DengageGeofenceEngine -> start")
        ensureInitialized()
        val running = engine ?: return noBackend("start")
        running.start()
    }

    fun stop() {
        DengageLogger.verbose("DengageGeofenceEngine -> stop")
        engine?.stop() ?: noBackend("stop")
    }

    /** BOOT_COMPLETED sonrası yeniden başlatma; host `stop` ettiyse engine kapalı kalır. */
    internal fun restartAfterBoot() {
        DengageLogger.verbose("DengageGeofenceEngine -> restart after boot")
        ensureInitialized()
        engine?.restartIfNotStopped() ?: noBackend("restart after boot")
    }

    /** Server'dan sync, hareket bazlı reeval, OS register, event flush (force). */
    fun forceResync() {
        engine?.forceResync() ?: noBackend("force resync")
    }

    /**
     * Push delivery hook (organik sync, contract §5). Herhangi bir push teslim edildiğinde SDK
     * ETag bazlı sync check yapar. `dgs_sync_check` field'ı opsiyonel opt-out hint'idir.
     * @return sync check tetiklendiyse true.
     */
    fun handlePushDelivered(remoteMessage: RemoteMessage): Boolean {
        ensureInitialized()
        return engine?.handlePushDelivered(remoteMessage.data) ?: false
    }

    fun handlePushDelivered(data: Map<String, String>?): Boolean {
        ensureInitialized()
        return engine?.handlePushDelivered(data) ?: false
    }

    /** App foreground olduğunda organik sync tetikler + wake-up cap resume fırsatı. */
    fun onAppForeground() {
        engine?.onAppForeground()
    }

    /**
     * Silent push hook. `sourceType == geofence` olan data-only push geldiğinde fence'leri sunucudan
     * yeniden çeker (force resync) ve son silent-push senkronizasyon zamanını kaydeder.
     * @return işlendi (sourceType=geofence) ise true.
     */
    fun handleSilentPush(data: Map<String, String?>?): Boolean {
        val sourceType = data?.get(KEY_SOURCE_TYPE)
        if (!SOURCE_TYPE_GEOFENCE.equals(sourceType, ignoreCase = true)) {
            return false
        }
        ensureInitialized()
        DengageLogger.debug("DengageGeofenceEngine -> silent push (sourceType=geofence) received")
        engine?.onSilentPush() ?: noBackend("silent push")
        return true
    }

    /** Silent push ile yapılan son resync zamanı (epoch millis) veya henüz yoksa null. */
    fun lastSilentPushSyncAt(): Long? = engine?.lastSilentPushAt()

    /**
     * OS'a en son register edilmiş fence'ler. Depodaki listenin tamamı değil — top-N seçimi
     * sonrası gerçekten register edilmiş olanlar.
     */
    fun monitoredGeofences(): List<MonitoredGeofenceInfo> = engine?.monitoredGeofences().orEmpty()

    /** Son tetiklenen geçişler (en yeniden eskiye). Kampanya eşleşmeyen geçişler de listelenir. */
    @JvmOverloads
    fun recentTriggeredEvents(limit: Int = 50): List<TriggeredEventInfo> =
        engine?.recentTriggeredEvents(limit).orEmpty()

    /**
     * Geofence transition from the OS, delivered by a provider module's receiver. [backendId] says
     * which backend produced it; a callback from a backend that is not the active one is dropped.
     * Not part of the public API: it is public only because the provider modules call it.
     */
    @RestrictTo(RestrictTo.Scope.LIBRARY_GROUP)
    fun handleBackendTransition(
        backendId: String,
        transitionType: Int,
        requestIds: List<String>,
        location: Location?,
        onComplete: () -> Unit = {}
    ) {
        val running = engine
        if (running == null) {
            onComplete(); return
        }
        running.handleBackendTransition(backendId, transitionType, requestIds, location, onComplete)
    }

    /** Location update from the OS, delivered by a provider module's receiver. See above. */
    @RestrictTo(RestrictTo.Scope.LIBRARY_GROUP)
    fun handleBackendMovement(backendId: String, location: Location, onComplete: () -> Unit = {}) {
        val running = engine
        if (running == null) {
            onComplete(); return
        }
        running.handleBackendMovement(backendId, location, onComplete)
    }

    /** Location handed over by the legacy v1 receiver (no backend id, best effort). */
    internal fun handleMovement(location: Location, onComplete: () -> Unit = {}) {
        val running = engine
        if (running == null) {
            onComplete(); return
        }
        running.handleMovement(location, onComplete)
    }

    /** Wake-up cap resume girişimi (worker/push/foreground/geofence kanallarından). */
    internal fun attemptResume() {
        engine?.attemptResume()
    }

    internal fun onActiveWindowBoundary() {
        engine?.onActiveWindowBoundary()
    }

    fun requestLocationPermissions(activity: Activity) {
        GeofencePermissionsHelper.requestLocationPermissions(activity)
    }

    private fun noBackend(what: String) {
        DengageLogger.debug("DengageGeofenceEngine -> $what ignored, no geofence backend is active")
    }

    private fun ensureInitialized() {
        if (!Dengage.initialized) {
            Dengage.init(context = appContext, initForGeofence = true)
        }
    }

    companion object {
        private const val KEY_SOURCE_TYPE = "sourceType"
        private const val SOURCE_TYPE_GEOFENCE = "geofence"

        @Volatile
        private var instance: DengageGeofenceEngine? = null

        @JvmStatic
        fun getInstance(context: Context): DengageGeofenceEngine {
            return instance ?: synchronized(this) {
                instance ?: DengageGeofenceEngine(context).also {
                    instance = it
                    ContextHolder.resetContext(context)
                }
            }
        }

        /** Server config'inde geofence açık mı (SdkParameters.geofenceEnabled). */
        @JvmStatic
        fun isEnabled(): Boolean = Prefs.sdkParameters?.geofenceEnabled ?: true
    }
}
