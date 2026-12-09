# The React Native and Flutter wrappers load the public facade by name.
-keep class com.dengage.geofence.DengageGeofence { *; }
-keep class com.dengage.geofence.GeofenceInterceptor { *; }
# Provider modules register through ServiceLoader; keep the service contract and every implementation.
-keep interface com.dengage.geofenceengine.backend.LocationBackendFactory
-keep class * implements com.dengage.geofenceengine.backend.LocationBackendFactory { <init>(); }
