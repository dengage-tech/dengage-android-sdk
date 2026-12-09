package com.dengage.geofenceengine.receiver

import android.content.BroadcastReceiver
import android.content.Context
import android.content.Intent
import android.location.LocationManager
import com.dengage.geofenceengine.DengageGeofenceEngine
import com.dengage.sdk.util.DengageLogger

/**
 * Device state changes that wipe or invalidate the OS registrations: reboot, location services
 * toggled, app updated. This receiver exists once, in core, so the engine restarts exactly once
 * even when both provider modules are installed. The provider modules only receive the OS's own
 * geofence and location callbacks.
 */
class SystemStateReceiver : BroadcastReceiver() {

    override fun onReceive(context: Context, intent: Intent) {
        if (!GeofenceReceiverSupport.ensureEnabled(context, TAG)) return

        when (intent.action) {
            Intent.ACTION_BOOT_COMPLETED -> handleBoot(context)
            LocationManager.PROVIDERS_CHANGED_ACTION,
            Intent.ACTION_MY_PACKAGE_REPLACED -> handleSystemStateChange(context, intent)
            else -> DengageLogger.debug("$TAG -> unhandled action ${intent.action}")
        }
    }

    private fun handleBoot(context: Context) {
        DengageLogger.debug("$TAG -> boot completed, restarting engine")
        DengageGeofenceEngine.getInstance(context).restartAfterBoot()
    }

    private fun handleSystemStateChange(context: Context, intent: Intent) {
        // Toggling location services or updating the app can delete the OS registrations while the
        // record still says "registered", so a diff would see no change. forceResync is force=true,
        // does a FULL register and realigns the record with the OS (doc 23 İş 1).
        DengageLogger.debug("$TAG -> ${intent.action}, full re-register")
        DengageGeofenceEngine.getInstance(context).forceResync()
    }

    private companion object {
        const val TAG = "SystemStateReceiver"
    }
}
