package com.dengage.sdk.data.cache

import java.util.Locale
import android.content.Context
import android.content.SharedPreferences
import androidx.annotation.VisibleForTesting
import androidx.core.content.edit
import com.dengage.sdk.data.remote.api.NotificationDisplayPriorityConfiguration
import com.dengage.sdk.domain.configuration.model.SdkParameters
import com.dengage.sdk.domain.configuration.model.VisitorInfo
import com.dengage.sdk.domain.event.model.ClientEvent
import com.dengage.sdk.domain.geofence.model.GeofenceHistory
import com.dengage.sdk.domain.inappmessage.model.InAppMessage
import com.dengage.sdk.domain.inboxchannel.model.InboxChannelMessageCache
import com.dengage.sdk.domain.inboxmessage.model.InboxMessage
import com.dengage.sdk.domain.push.model.Message
import com.dengage.sdk.domain.rfm.model.RFMScore
import com.dengage.sdk.domain.subscription.model.Subscription
import com.dengage.sdk.domain.visitcount.model.VisitCountItem
import com.dengage.sdk.util.Constants
import com.dengage.sdk.util.ContextHolder
import com.dengage.sdk.util.GsonHolder

import com.dengage.sdk.domain.inappmessage.model.Cart
import com.dengage.sdk.domain.inappmessage.model.ClientPageInfo
import com.dengage.sdk.domain.inappmessage.model.ShowHistoryEntry
import com.dengage.sdk.util.DengageLogger

object Prefs {

    internal val preferences: SharedPreferences by lazy {
        ContextHolder.context.getSharedPreferences(Constants.PREFS_NAME, Context.MODE_PRIVATE)
    }

    /**
     * Push token and subscription values, encrypted with an Android Keystore key. See
     * [SecureValueStore] for migration of plain text values and key loss.
     */
    private val secureStore: SecureValueStore by lazy {
        SecureValueStore(preferences, KeystoreValueCipher())
    }

    private inline fun <reified T : Any> getSecure(key: PreferenceKey): T? = try {
        secureStore.getString(key.name)?.let { GsonHolder.fromJson<T>(it) }
    } catch (e: Exception) {
        null
    }

    private fun setSecure(key: PreferenceKey, value: Any?) {
        try {
            secureStore.putString(key.name, value?.let { GsonHolder.toJson(it) })
        } catch (e: Exception) {
            DengageLogger.error("Prefs: could not store $key: ${e.javaClass.simpleName}")
        }
    }

    internal var installationId: String?
        get() = preferences.get(PreferenceKey.___DEN_DEVICE_UNIQUE_ID___)
        set(value) = preferences.set(PreferenceKey.___DEN_DEVICE_UNIQUE_ID___, value)

    internal var pushApiBaseUrl: String
        get() = preferences.get(PreferenceKey.PUSH_API_BASE_URL) ?: Constants.PUSH_API_URI
        set(value) = preferences.set(PreferenceKey.PUSH_API_BASE_URL, value)

    internal var eventApiBaseUrl: String
        get() = preferences.get(PreferenceKey.EVENT_API_BASE_URL) ?: Constants.EVENT_API_URI
        set(value) = preferences.set(PreferenceKey.EVENT_API_BASE_URL, value)

    internal var inAppApiBaseUrl: String
        get() = preferences.get(PreferenceKey.IN_APP_API_BASE_URL) ?: Constants.PUSH_API_URI
        set(value) = preferences.set(PreferenceKey.IN_APP_API_BASE_URL, value)

    var sdkParameters: SdkParameters?
        get() = preferences.get(PreferenceKey.SDK_PARAMETERS)
        set(value) = preferences.set(PreferenceKey.SDK_PARAMETERS, value)

    internal var appTrackingTime: Long
        get() = preferences.get(PreferenceKey.APP_TRACKING_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.APP_TRACKING_TIME, value)

    internal var inAppMessages: MutableList<InAppMessage>?
        get() = preferences.get(PreferenceKey.IN_APP_MESSAGES) ?: mutableListOf()
        set(value) = preferences.set(PreferenceKey.IN_APP_MESSAGES, value)

    internal var inAppMessageFetchTime: Long
        get() = preferences.get(PreferenceKey.IN_APP_MESSAGE_FETCH_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.IN_APP_MESSAGE_FETCH_TIME, value)



    internal var realTimeInAppMessageFetchTime: Long
        get() = preferences.get(PreferenceKey.REAL_TIME_IN_APP_MESSAGE_FETCH_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.REAL_TIME_IN_APP_MESSAGE_FETCH_TIME, value)

    internal var inAppMessageShowTime: Long
        get() = preferences.get(PreferenceKey.IN_APP_MESSAGE_SHOW_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.IN_APP_MESSAGE_SHOW_TIME, value)

    internal var notificationChannelName: String
        get() = preferences.get(PreferenceKey.NOTIFICATION_CHANNEL_NAME,
            Constants.NOTIFICATION_CHANNEL_NAME)
            ?: Constants.NOTIFICATION_CHANNEL_NAME
        set(value) = preferences.set(PreferenceKey.NOTIFICATION_CHANNEL_NAME, value)

    var subscription: Subscription?
        get() = getSecure(PreferenceKey.SUBSCRIPTION)
        internal set(value) = setSecure(PreferenceKey.SUBSCRIPTION, value)

    internal var inboxMessageFetchTime: Long
        get() = preferences.get(PreferenceKey.INBOX_MESSAGE_FETCH_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.INBOX_MESSAGE_FETCH_TIME, value)

    internal var appSessionTime: Long
        get() = preferences.get(PreferenceKey.APP_SESSION_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.APP_SESSION_TIME, value)

    // Kayıt yokken boş döner; oturum id üretimi tek noktada, SessionManager'dadır. (Varsayılan
    // olarak UUID üretmek, get(key, default) default'u kalıcılaştırmadığı için her okumada farklı
    // bir id döndürüyordu.)
    internal var appSessionId: String
        get() = preferences.get(PreferenceKey.APP_SESSION_ID, "") ?: ""
        set(value) = preferences.set(PreferenceKey.APP_SESSION_ID, value)

    internal var logVisibility: Boolean
        get() = preferences.get(PreferenceKey.LOG_VISIBILITY, false) ?: false
        set(value) = preferences.set(PreferenceKey.LOG_VISIBILITY, value)

    internal var rfmScores: MutableList<RFMScore>?
        get() = preferences.get(PreferenceKey.RFM_SCORES) ?: mutableListOf()
        set(value) = preferences.set(PreferenceKey.RFM_SCORES, value)

    internal var geofenceApiBaseUrl: String
        get() = preferences.get(PreferenceKey.GEOFENCE_API_BASE_URL) ?: Constants.GEOFENCE_API_URI
        set(value) = preferences.set(PreferenceKey.GEOFENCE_API_BASE_URL, value)

    var geofenceEnabled: Boolean
        get() = preferences.get(PreferenceKey.GEOFENCE_ENABLED, defaultValue = false) ?: false
        set(value) = preferences.set(PreferenceKey.GEOFENCE_ENABLED, value)

    var geofenceHistory: GeofenceHistory
        get() = preferences.get(PreferenceKey.GEOFENCE_HISTORY, defaultValue = GeofenceHistory())
            ?: GeofenceHistory()
        set(value) = preferences.set(PreferenceKey.GEOFENCE_HISTORY, value)

    internal var subscriptionCallTime: Long
        get() = preferences.get(PreferenceKey.SUBSCRIPTION_CALL_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.SUBSCRIPTION_CALL_TIME, value)

    internal var previousSubscription: Subscription?
        get() = getSecure(PreferenceKey.PREVIOUS_SUBSCRIPTION)
        set(value) = setSecure(PreferenceKey.PREVIOUS_SUBSCRIPTION, value)


    internal var firstLaunchTime: Long
        get() = preferences.get(PreferenceKey.FIRST_LAUNCH_TIME, 0L) ?: 0L
        set(value) = preferences.set(PreferenceKey.FIRST_LAUNCH_TIME, value)

    internal var lastSessionStartTime: Long
        get() = preferences.get(PreferenceKey.LAST_SESSION_START_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.LAST_SESSION_START_TIME, value)

    internal var lastSessionDuration: Long
        get() = preferences.get(PreferenceKey.LAST_SESSION_DURATION, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.LAST_SESSION_DURATION, value)

    internal var lastSessionVisitTime: Long
        get() = preferences.get(PreferenceKey.LAST_SESSION_VISIT_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.LAST_SESSION_VISIT_TIME, value)

    internal var visitCountItems: MutableList<VisitCountItem>
        get() = preferences.get(PreferenceKey.VISIT_COUNTS) ?: mutableListOf()
        set(value) = preferences.set(PreferenceKey.VISIT_COUNTS, value)

    internal var visitorInfo: VisitorInfo?
        get() = preferences.get(PreferenceKey.VISITOR_INFO) ?: VisitorInfo()
        set(value) = preferences.set(PreferenceKey.VISITOR_INFO, value)

    internal var inAppDeeplink: String
        get() = preferences.get(PreferenceKey.INAPP_DEEPLINK, "") ?: ""
        set(value) = preferences.set(PreferenceKey.INAPP_DEEPLINK, value)

    internal var lastPushPayload: Message?
        get() = preferences.get(PreferenceKey.LAST_MESSAGE_PUSH_PAYLOAD, null)
        set(value) = preferences.set(PreferenceKey.LAST_MESSAGE_PUSH_PAYLOAD, value)

    internal var restartApplicationAfterPushClick: Boolean?
        get() = preferences.get(PreferenceKey.RESTART_APPLICATION_AFTER_PUSH_CLICK, true)
        set(value) = preferences.set(PreferenceKey.RESTART_APPLICATION_AFTER_PUSH_CLICK, value)

    internal var isDevelopmentStatusDebug: Boolean?
        get() = preferences.get(PreferenceKey.DEVELOPMENT_STATUS, false)
        set(value) = preferences.set(PreferenceKey.DEVELOPMENT_STATUS, value)

    /** Cihaz, panel'den gelen [SdkParameters.debugDeviceIds] listesinde mi. */
    internal val isDebugDevice: Boolean
        get() {
            val deviceId = subscription?.getSafeDeviceId()
            val debugDeviceIds = sdkParameters?.debugDeviceIds
            return !deviceId.isNullOrEmpty() && !debugDeviceIds.isNullOrEmpty() &&
                    debugDeviceIds.contains(deviceId)
        }

    /**
     * Etkin geliştirme modu: `Dengage.setDevelopmentStatus(true)` çağrılmışsa **veya** cihaz
     * panel'deki debugDeviceIds listesindeyse açıktır. Geliştirme modunda in-app fetch ve gösterim
     * aralıkları uygulanmaz, böylece test cihazı kampanyayı beklemeden görür.
     */
    internal val isDevelopmentModeActive: Boolean
        get() = isDevelopmentStatusDebug == true || isDebugDevice

    internal var visitorInfoFetchTime: Long
        get() = preferences.get(PreferenceKey.VISITOR_INFO_FETCH_TIME, 0) ?: 0
        set(value) = preferences.set(PreferenceKey.VISITOR_INFO_FETCH_TIME, value)

    internal var className: String
        get() = preferences.get(PreferenceKey.CLASS_NAME, "") ?: ""
        set(value) = preferences.set(PreferenceKey.CLASS_NAME, value)

    internal var getRealTimeMessagesBaseUrl: String
        get() = preferences.get(PreferenceKey.REAL_TIME_IN_APP_API_BASE_URL)
            ?: Constants.GET_REAL_INAPP_MESSAGES_API_URI
        set(value) = preferences.set(PreferenceKey.REAL_TIME_IN_APP_API_BASE_URL, value)

    internal var disableOpenWebUrl: Boolean?
        get() = preferences.get(PreferenceKey.DISABLE_WEB_OPEN_URL) ?: false
        set (value) = preferences.set(PreferenceKey.DISABLE_WEB_OPEN_URL, value)

    internal var notificationDisplayPriorityConfiguration: Int?
        get() = preferences.get(PreferenceKey.NOTIFICATION_DISPLAY_PRIORITY_CONFIGURATION) ?: NotificationDisplayPriorityConfiguration.SHOW_WITH_DEFAULT_PRIORITY.ordinal
        set (value) = preferences.set(PreferenceKey.NOTIFICATION_DISPLAY_PRIORITY_CONFIGURATION, value)

    internal var language: String?
        get() = preferences.get(PreferenceKey.LANGUAGE) ?: Locale.getDefault().language
        set (value) = preferences.set(PreferenceKey.LANGUAGE, value)

    internal var shownStoryCoverDic: MutableMap<String, MutableList<String>> ?
        get() = preferences.get(PreferenceKey.SHOWN_STORY_COVER_DIC) ?: mutableMapOf()
        set(value) = preferences.set(PreferenceKey.SHOWN_STORY_COVER_DIC, value)

    // Tracks individual story IDs that have been viewed (started) per cover.
    // Cover-level "shown" escalates when every story under the cover is present here.
    internal var shownStoryDic: MutableMap<String, MutableList<String>> ?
        get() = preferences.get(PreferenceKey.SHOWN_STORY_DIC) ?: mutableMapOf()
        set(value) = preferences.set(PreferenceKey.SHOWN_STORY_DIC, value)

    // Index of the last story the user was on when they left the cover.
    // Used to resume the cover at lastViewedIndex + 1 on the next open.
    internal var lastViewedStoryIndexDic: MutableMap<String, Int> ?
        get() = preferences.get(PreferenceKey.LAST_VIEWED_STORY_INDEX_DIC) ?: mutableMapOf()
        set(value) = preferences.set(PreferenceKey.LAST_VIEWED_STORY_INDEX_DIC, value)

    internal var inboxMessages: MutableList<InboxMessage>?
        get() = preferences.get(PreferenceKey.INBOX_MESSAGES) ?: mutableListOf()
        set(value) = preferences.set(PreferenceKey.INBOX_MESSAGES, value)

    internal var inboxChannelMessageCaches: MutableList<InboxChannelMessageCache>?
        get() = preferences.get(PreferenceKey.INBOX_CHANNEL_MESSAGES) ?: mutableListOf()
        set(value) = preferences.set(PreferenceKey.INBOX_CHANNEL_MESSAGES, value)

    internal var inAppDeviceInfo: MutableMap<String, String> ?
        get() = preferences.get(PreferenceKey.IN_APP_DEVICE_INFO) ?: mutableMapOf()
        set(value) = preferences.set(PreferenceKey.IN_APP_DEVICE_INFO, value)

    internal var locationPermission: String?
        get() = preferences.get(PreferenceKey.LOCATION_PERMISSION) ?: ""
        set (value) = preferences.set(PreferenceKey.LOCATION_PERMISSION, value)

    internal var token: String
        get() = try {
            secureStore.getString(PreferenceKey.TOKEN.name) ?: ""
        } catch (e: Exception) {
            ""
        }
        set(value) {
            try {
                secureStore.putString(PreferenceKey.TOKEN.name, value.ifEmpty { null })
            } catch (e: Exception) {
                DengageLogger.error("Prefs: could not store TOKEN: ${e.javaClass.simpleName}")
            }
        }

    internal var clientEvents: MutableMap<String, MutableList<ClientEvent>>
        get() = preferences.get(PreferenceKey.CLIENT_EVENTS) ?: mutableMapOf()
        set(value) = preferences.set(PreferenceKey.CLIENT_EVENTS, value)

    internal var clientCart: Cart?
        get() = preferences.get(PreferenceKey.CLIENT_CART)
        set(value) = preferences.set(PreferenceKey.CLIENT_CART, value)

    internal var clientPageInfo: ClientPageInfo?
        get() = preferences.get(PreferenceKey.CLIENT_PAGE_INFO) ?: ClientPageInfo()
        set(value) = preferences.set(PreferenceKey.CLIENT_PAGE_INFO, value)

    internal var clientEventsLastCleanupTime: Long
        get() = preferences.get(PreferenceKey.CLIENT_EVENTS_LAST_CLEANUP_TIME, 0L) ?: 0L
        set(value) = preferences.set(PreferenceKey.CLIENT_EVENTS_LAST_CLEANUP_TIME, value)

    internal var lastSuccessfulInAppMessageFetchTime: Long
        get() = preferences.get(PreferenceKey.LAST_SUCCESSFUL_IN_APP_MESSAGE_FETCH_TIME, 0L) ?: 0L
        set(value) = preferences.set(PreferenceKey.LAST_SUCCESSFUL_IN_APP_MESSAGE_FETCH_TIME, value)

    internal var lastSuccessfulRealTimeInAppMessageFetchTime: Long
        get() = preferences.get(PreferenceKey.LAST_SUCCESSFUL_REAL_TIME_IN_APP_MESSAGE_FETCH_TIME, 0L) ?: 0L
        set(value) = preferences.set(PreferenceKey.LAST_SUCCESSFUL_REAL_TIME_IN_APP_MESSAGE_FETCH_TIME, value)

    internal var inAppMessageShowHistory: MutableMap<String, ShowHistoryEntry>
        get() = preferences.get(PreferenceKey.IN_APP_MESSAGE_SHOW_HISTORY) ?: mutableMapOf()
        set(value) = preferences.set(PreferenceKey.IN_APP_MESSAGE_SHOW_HISTORY, value)

    internal var sentOpenEventMessageDetails: MutableList<String>
        get() = preferences.get(PreferenceKey.SENT_OPEN_EVENT_MESSAGE_DETAILS) ?: mutableListOf()
        set(value) = preferences.set(PreferenceKey.SENT_OPEN_EVENT_MESSAGE_DETAILS, value)


    internal var userTrackingPermission: Boolean
        get() = preferences.get(PreferenceKey.USER_TRACKING_PERMISSION, true) ?: true
        set(value) = preferences.set(PreferenceKey.USER_TRACKING_PERMISSION, value)

    private const val TWO_WEEKS_IN_MILLIS = 14 * 24 * 60 * 60 * 1000L

    fun updateInAppMessageShowCount(messageId: String, showCount: Long) {
        val history = inAppMessageShowHistory
        history[messageId] = ShowHistoryEntry(showCount, System.currentTimeMillis())
        inAppMessageShowHistory = history
    }

    fun cleanupExpiredShowHistory() {
        val history = inAppMessageShowHistory
        val currentTime = System.currentTimeMillis()
        val expiredKeys = history.filter { currentTime - it.value.timestamp > TWO_WEEKS_IN_MILLIS }.keys
        expiredKeys.forEach { history.remove(it) }
        if (expiredKeys.isNotEmpty()) {
            inAppMessageShowHistory = history
            DengageLogger.debug("Cleaned up ${expiredKeys.size} expired show history entries")
        }
    }

    fun clear() {
        preferences.edit { clear() }
        secureStore.clearCache()
    }

    /** Makes the next secure read decrypt from disk, as in a fresh process. */
    @VisibleForTesting
    internal fun clearSecureCacheForTest() {
        secureStore.clearCache()
    }
}