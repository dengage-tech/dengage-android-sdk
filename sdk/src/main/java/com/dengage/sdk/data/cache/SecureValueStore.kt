package com.dengage.sdk.data.cache

import android.content.SharedPreferences
import com.dengage.sdk.util.DengageLogger
import java.util.concurrent.ConcurrentHashMap

/**
 * Stores string values encrypted in [preferences].
 *
 * A value for `KEY` is stored as `enc:v1:<cipher text>` under `KEY_ENC`. `KEY` itself is where
 * SDK versions before encryption kept the plain text value, and it is always removed when a
 * value is written:
 * - An app that goes back to an older SDK finds `KEY` missing and starts clean (the token is
 *   fetched again), instead of reading cipher text as a token or a subscription.
 * - A plain text `KEY` is therefore always newer than `KEY_ENC` (written by an older SDK after
 *   this one, or before it ever ran): it wins, is returned, and is moved to `KEY_ENC` on read.
 *
 * Each value is decrypted once per process and then served from memory; only writes go to the
 * [cipher]. A value that cannot be decrypted (key lost, data restored on another device) reads
 * as missing and stays on disk until the next write replaces it. A value that cannot be
 * encrypted is kept in memory only and never written as plain text.
 *
 * Values are never logged.
 */
internal class SecureValueStore(
    private val preferences: SharedPreferences,
    private val cipher: ValueCipher,
) {

    private class Entry(val value: String?)

    private val cache = ConcurrentHashMap<String, Entry>()
    private val lock = Any()

    fun getString(key: String): String? {
        cache[key]?.let { return it.value }
        synchronized(lock) {
            cache[key]?.let { return it.value }
            val value = load(key)
            cache[key] = Entry(value)
            return value
        }
    }

    fun putString(key: String, value: String?) {
        synchronized(lock) {
            cache[key] = Entry(value)
            persist(key, value)
        }
    }

    /** Forgets decrypted values, e.g. after the preferences file was cleared. */
    fun clearCache() {
        synchronized(lock) { cache.clear() }
    }

    private fun load(key: String): String? {
        readString(key)?.let { legacyPlainText ->
            persist(key, legacyPlainText)
            return legacyPlainText
        }

        val stored = readString(encryptedKey(key)) ?: return null
        if (!stored.startsWith(PREFIX)) return null

        return withRetry(key, "decrypt") {
            cipher.decrypt(stored.substring(PREFIX.length), key)
        }
    }

    private fun persist(key: String, value: String?) {
        val editor = preferences.edit()
        editor.remove(key)
        val encrypted = value?.let { withRetry(key, "encrypt") { cipher.encrypt(it, key) } }
        if (encrypted == null) {
            editor.remove(encryptedKey(key))
        } else {
            editor.putString(encryptedKey(key), PREFIX + encrypted)
        }
        editor.apply()
    }

    private fun readString(key: String): String? = try {
        preferences.getString(key, null)
    } catch (e: ClassCastException) {
        null
    }

    /** Runs [block] up to twice, reloading the key in between; null when both attempts fail. */
    private inline fun withRetry(key: String, operation: String, block: () -> String): String? {
        repeat(MAX_ATTEMPTS) { attempt ->
            try {
                return block()
            } catch (e: Exception) {
                DengageLogger.warning(
                    "SecureValueStore: $operation failed for $key " +
                        "(attempt ${attempt + 1}): ${e.javaClass.simpleName}"
                )
                cipher.reset()
            }
        }
        return null
    }

    internal companion object {
        const val PREFIX = "enc:v1:"
        const val ENCRYPTED_KEY_SUFFIX = "_ENC"
        private const val MAX_ATTEMPTS = 2

        fun encryptedKey(key: String) = key + ENCRYPTED_KEY_SUFFIX
    }
}
