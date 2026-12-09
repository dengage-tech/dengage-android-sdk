# Found by ServiceLoader (META-INF/services); the class and its public no-arg constructor must survive shrinking.
-keep class com.dengage.geofence.gms.GmsLocationBackendFactory { <init>(); }
# The OS holds PendingIntents to this receiver; its class name must not change.
-keep class com.dengage.geofenceengine.receiver.GeofenceBroadcastReceiver
