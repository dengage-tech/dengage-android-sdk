# Changelog

## [Unreleased]

### New Features

- Add geofence support for Huawei devices through the new `sdk-geofence-hms` module (Huawei Location Kit). Fence registration, diff, stop/start, silent push resync and the `geofenceEnabled` server switch run in shared code, so Huawei behaves the same as Google
- Split the geofence module: `sdk-geofence-core` (shared engine, no Google or Huawei code), `sdk-geofence-gms` and `sdk-geofence-hms`. `sdk-geofence` stays as before and now pulls in core and gms, so existing apps keep the same dependency line and only change the version
- When both provider modules are installed the SDK picks one per device: Huawei if the push token is a Huawei one, otherwise Google. If the device switches provider, the old provider's fences are removed. If neither is available, geofence stays off instead of failing

### Changes

- Boot, location provider change and app update are handled by one `SystemStateReceiver` in core instead of `GeofenceBroadcastReceiver`. The class name, action strings and request codes of `GeofenceBroadcastReceiver` are unchanged, so fences registered by an earlier version keep working
- `OsGeofenceRegistrar` and `RegisteredFenceIdsStore` are removed. They were internal to the geofence engine

- Report push dismiss events: swiping away or clearing a push sends `POST /api/mobile/dismiss` (or `/api/transactional/mobile/dismiss` for transactional pushes) with the same parameters and routing as the open event, for text, rich and carousel pushes with or without action buttons, from both `NotificationReceiver` and the internal receiver
- Add `Dengage.sendDismissEvent(buttonId, itemId, message)` (and `DengageManager.sendDismissEvent`) next to `sendOpenEvent`
- Skip a dismiss for a message that was already opened, and send each dismiss at most once per message
- Carousel pushes report dismiss through the delete intent the app sets in `onCarouselRender` (`getDeleteIntent` + `getDeletePendingIntent`, as in the sample app)

## [6.0.106] - 2026-11-11

### New Features

- Support incremental badge numbers: when a push has `isIncrementalBadge` set (1/0 or true/false), the notification's `number` is set so that the launcher badge becomes the current badge + 1, matching the iOS SDK. Android has no app-wide badge value, so launchers that show a count add up the `number` of the app's active notifications
- `badgeCount` N now sets the launcher badge to N instead of adding N on top of the other active notifications: the new notification's `number` is N minus what the app's other active notifications already add up to (at least 1). Below Android 6.0 (API 23) active notifications cannot be read, so `badgeCount` is used as is

### Bug Fixes

- Prevent duplicate geofence heartbeats: concurrent heartbeat triggers (movement + reevaluation, back-to-back location broadcasts, start + first location fix) could all read the old `lastHeartbeatAt` and send a heartbeat in the same second. The heartbeat slot is now reserved atomically before the network call and released on an HTTP error or exception, so the next trigger retries without waiting a full interval
- Limit forced heartbeats (start, `forceResync`, silent push, `PROVIDERS_CHANGED`) to one per 15 minutes; previously they skipped throttling entirely, so clustered or repeated forced triggers multiplied the heartbeat volume

## [6.0.105] - 2026-10-16

### New Features

- Show pushes that contain `notificationIcon` as conversation notifications: the `notificationIcon` image is used as the sender's avatar and the title (or the app name when the title is empty) as the sender's name, and on Android 11 and later the notification is listed in the "Conversations" section of the notification shade. The SDK publishes a long-lived shortcut per `notificationIcon`, so pushes with the same `notificationIcon` share one conversation. No integration code is needed
- Show the `mediaUrl` image in conversation notifications on Android 9 and later, shared with the system UI through the SDK's own `FileProvider`, and show `subTitle` in bold before the message since the conversation template does not show the sub text

## [6.0.104] - 2026-10-06

### Bug Fixes

- `Dengage.removeInAppMessageDisplay()` now releases the in-app lock when it cancels a message that is still waiting for its display delay; previously the cancelled message never reset `isInAppMessageShowing` (nothing is shown, so nothing is clicked or dismissed) and every following `setNavigation` was skipped until the app process restarted. A message that is already on screen is not affected

## [6.0.103] - 2026-09-23

### Bug Fixes

- Persist `DengageGeofence.stopGeofence()` so geofence stays stopped until `DengageGeofence.startGeofence()` is called again; previously the stop decision was kept only in memory and ignored by background paths
- Ignore geofence silent pushes, `forceResync`, organic sync, active window work, location updates and geofence transitions while geofence is stopped, so they no longer re-register fences or send heartbeats
- Keep geofence stopped after device reboot (`BOOT_COMPLETED`) and app updates (`MY_PACKAGE_REPLACED`); boot now restarts the engine only if it was not stopped
- Do not register fences from an in-flight sync or location lookup when `stopGeofence()` is called while it is running

## [6.0.102] - 2026-09-16

### New Features

- Introduce Inbox Channel: fetch messages via `Dengage.getInboxChannelMessages(limit, dengageCallback)` and report impression/open/click/delete interactions in bulk via `Dengage.sendInboxChannelEvents(events)`, backed by the new `/api/inbox` endpoints
- Cache Inbox Channel read/deleted state locally so it survives across fetches, is merged onto freshly fetched messages, and is pruned after 7 days

## [6.0.101] - 2026-09-10

### Bug Fixes

- Stop merging `ACCESS_BACKGROUND_LOCATION` from `sdk-geofence` so host apps are not forced into Play Store background-location review; apps that need killed-state geofencing can still declare the permission themselves

## [6.0.100] - 2026-09-04

### Bug Fixes

- Stop duplicate push notifications on companion apps that mirror notifications to a watch (e.g. Huawei Health): register the internal `NRTrampoline` receiver at most once per process instead of adding a new instance on every call
- Skip subscribing the internal receiver to `PUSH_RECEIVE_EVENT` when the host app declares its own manifest receiver for it, so each push is rendered exactly once; the implicit click/dismiss actions are still always handled
- De-duplicate `notify()` calls by notification id so a push is never posted twice even if more than one receiver handled the same broadcast

## [6.0.99] - 2026-08-06

### Bug Fixes

- Do not call `finish()` immediately after `showRatingDialog` in `InAppMessageActivity`; defer closing the in-app so Play In-App Review can hand off to the underlying activity

## [6.0.98] - 2026-08-03

### New Features

- Suppress in-app requests while the app is in the background: silent push, geofence and live-update wake-ups no longer fetch in-app messages, refresh SDK parameters or burn the fetch interval while nobody is on screen
- Track foreground state from the SDK's own activity lifecycle callbacks instead of process importance, which reports "foreground" while a high-priority FCM message is being handled with no activity on screen
- Always fetch in-app messages when the app comes to the foreground, regardless of the fetch interval, with a small floor to absorb accidental background / foreground churn
- Replace the fixed hourly fetch timer with an adaptive per-channel gate that backs off on empty responses and returns to the account interval as soon as a message arrives, capped at 15 minutes
- Fetch SDK parameters once per process when the first activity is shown, instead of during `Dengage.init`
- Skip the fetch interval and the minimum time between messages in development mode, which now also covers devices listed in `debugDeviceIds`, so test devices see campaigns immediately
- Add `SessionManager.currentSessionId` for read-only session access that never rotates the session

### Bug Fixes

- Open the session when an activity is started rather than in `Dengage.init`, so a silent push waking the process no longer starts a session and inflates `dn.visit_count`
- Slide the session expiry on user activity instead of only setting it when a new session starts, so an active user is no longer rotated to a new session every 30 minutes
- Stop rule evaluation and debug logging from rotating the session as a side effect of reading the session id
- Fix `Prefs.appSessionId` returning a freshly generated UUID on every read when no session was stored, since the default value was never persisted
- Prevent duplicate in-app requests when a second trigger arrives while a request is still in flight
- Reschedule the next fetch after a failed request instead of leaving the window consumed


## [6.0.97] - 2026-07-29

### Bug Fixes

- Use the app's push small icon for offline geofence notifications instead of a generic system icon

## [6.0.96] - 2026-07-24

### New Features

- Introduce Geofence Engine v2 (`com.dengage.geofenceengine`): server-synced geofences with ETag revalidation, nearest-N monitoring, and enter / exit / dwell reporting through `POST /event-signal` v2
- Keep `DengageGeofence` as the public entry point; `startGeofence` / `stopGeofence` / `requestLocationPermissions` now drive the new engine
- Handle geofence silent push (`sourceType=geofence`) automatically in `FcmMessagingService` via `GeofenceSilentPushDispatcher`, with a reflection bridge so the core SDK works without the geofence module
- Emit synthetic transitions when the OS callback is late or missing, so a dropped exit no longer leaves a fence permanently stuck
- Repair missed exits on other fences when an OS transition wakes the engine, without firing campaigns for them
- Gate synthetic transitions on fix confidence: both horizontal accuracy and fix age feed the decision margin, and fixes older than 15 minutes are ignored
- Send `occurredAt` from the location fix time instead of processing time, and report `accuracyM`, `syntheticTransition` and `token` in event-signal requests
- Cache campaign content for offline triggers and fire it as a local notification, queueing the event until connectivity returns
- Add remote tuning through `SdkParameters.geofence` (top-N, re-evaluation distance, adaptive threshold, wake-up cap, heartbeat interval, offline queue size), clamped to safe ranges on read
- Disable FusedLocationProvider batching so location updates arrive without delay

### Bug Fixes

- Keep the process alive with `goAsync()` while geofence events are being sent, fixing push notifications arriving hours after the trigger
- Deduplicate OS transitions so a single physical crossing no longer produces multiple events
- Persist the wake-up cap pause so it survives process restarts instead of silently re-enabling location updates
- Re-register geofences after a location-provider toggle or app update, which can clear OS-side registrations
- Send `occurredAt` and `ingestedAt` as UTC ISO-8601 with a `Z` suffix, matching the iOS SDK
- Fix `LocalNotificationFirer` for empty deep links

### Documentation

- Document Geofence Engine v2 integration, permissions, silent push and radius/accuracy guidance


## [6.0.95] - 2026-06-30

### New Features

- Add `hideIfNotFound` support to `Dengage.showStoriesList` and `Dengage.showInAppInline` to automatically hide placements when no matching campaign is found
- Sync cancelled in-app campaigns via the `getCancelledSendIds` API and remove them from the local cache after each in-app fetch
- Hide status bar in fullscreen inapp

### Bug Fixes

- Clear `StoriesListView` content (title and story list) when the targeted story campaign is unavailable
- Hide App Story and In-App Inline containers when `hideIfNotFound` is `true` and property id / targeting does not match

### Improvements

- Replace the deprecated `ExpiredInAppMessageRequest` flow with `getCancelledSendIds` for more reliable in-app message cache cleanup

## [6.0.93] - 2026-06-22

### New Features

- Implement getCancelledSendIds

## [6.0.94] - 2026-06-22

### New Features

- Add `hideIfNotFound` support for App Story via `Dengage.showStoriesList`
- Clear embedded `StoriesListView` content when no matching story campaign is found

### Bug Fixes

- Hide the story placement when `hideIfNotFound` is `true` and property id / targeting does not match


## [6.0.92] - 2026-06-03

### New Features

- Implement Live Updates for ongoing-activity notifications (delivery tracking, live scores, etc.)
- Route `live_notification` FCM data messages through `DengageLiveUpdateManager` with START / UPDATE / END lifecycle validation
- Register per-activity-type notification handlers via `DengageLiveUpdateManager.register`
- Manage the full notification lifecycle inside the SDK (channel creation, posting, cancellation, and `dismissalDate` auto-dismissal); handlers only implement `buildNotification`
- Add new features to App Story

### Documentation

- Add Live Updates section to readme


## [6.0.91] - 2026-05-09

### New Features

- Implement GeofenceInterceptor
- Include system push authorization status in subscription permission

## [6.0.90] - 2026-03-31

### Bug Fixes

- Hide story CTA button when isEnabled is false

## [6.0.89] - 2026-03-27

### New Features

- Add user-controlled event tracking permission
- Add absoluteEndDate control for COUNTDOWN_TO_WIN inapp notifications
- Enable edge-to-edge in InAppMessageActivity

### Bug Fixes

- Hide inline element when in-app not found


## [6.0.88] - 2026-02-20

### Bug Fixes

- Prevent duplicate push open events using messageDetails deduplication
- Fix HttpRequestHandler response body
- Remove notifications enabled check in subscription request


## [6.0.87] - 2026-01-22

### New Features
- Implement `subscriptionEnabled` switch in SdkParameters
- Implement `eventsEnabled` switch in SdkParameters
- Implement `geofenceEnabled` switch in SdkParameters
- Implement `copyToClipboard` functionality in In-App Messages
- Implement DengageBridge for in-app messages
- Implement campaign variables for DengageBridge
- Add API URLs to HttpRequestHandler in DengageBridge

### Bug Fixes
- Fix duplicate in-app message display and multiple coupon assignments on consecutive `setNavigation` calls
- Remove RuntimeException in `setDomain` in ConfigurationManager

### Improvements
- Persist in-app message showCount across API responses with auto-cleanup
- Improve geofence event handling and logging

### Documentation
- Update geofence section in readme
