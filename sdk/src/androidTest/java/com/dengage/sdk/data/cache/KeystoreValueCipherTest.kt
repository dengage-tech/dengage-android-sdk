package com.dengage.sdk.data.cache

import android.util.Log
import java.security.KeyStore
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNotEquals
import org.junit.Assert.fail
import org.junit.Test

class KeystoreValueCipherTest {

    private val cipher = KeystoreValueCipher(TEST_ALIAS)

    @After
    fun tearDown() {
        KeyStore.getInstance("AndroidKeyStore").apply { load(null) }.deleteEntry(TEST_ALIAS)
    }

    @Test
    fun roundTrip() {
        val encrypted = cipher.encrypt(SUBSCRIPTION_JSON, "SUBSCRIPTION")

        assertFalse(encrypted.contains("APA91b"))
        assertEquals(SUBSCRIPTION_JSON, cipher.decrypt(encrypted, "SUBSCRIPTION"))
    }

    @Test
    fun sameValueEncryptsDifferentlyEachTime() {
        assertNotEquals(cipher.encrypt("token", "TOKEN"), cipher.encrypt("token", "TOKEN"))
    }

    @Test
    fun valueDoesNotDecryptUnderAnotherKeyName() {
        val encrypted = cipher.encrypt("token", "TOKEN")

        assertFails { cipher.decrypt(encrypted, "SUBSCRIPTION") }
    }

    @Test
    fun tamperedValueDoesNotDecrypt() {
        val encrypted = cipher.encrypt("token", "TOKEN")
        val tampered = encrypted.dropLast(4) + if (encrypted.endsWith("AAAA")) "BBBB" else "AAAA"

        assertFails { cipher.decrypt(tampered, "TOKEN") }
    }

    @Test
    fun valueDoesNotDecryptAfterKeyIsLost() {
        val encrypted = cipher.encrypt("token", "TOKEN")
        KeyStore.getInstance("AndroidKeyStore").apply { load(null) }.deleteEntry(TEST_ALIAS)

        assertFails { KeystoreValueCipher(TEST_ALIAS).decrypt(encrypted, "TOKEN") }
    }

    /**
     * Not a pass/fail test: logs the cost of Keystore operations on the device it runs on.
     * Read the numbers with `adb logcat -s DengageSecureBench`.
     */
    @Test
    fun measureKeystoreCost() {
        val keyGenMs = timeMs { KeystoreValueCipher(TEST_ALIAS).encrypt("warmup", "TOKEN") }

        val encryptMs = List(RUNS) { timeMs { cipher.encrypt(SUBSCRIPTION_JSON, "SUBSCRIPTION") } }
        val encrypted = cipher.encrypt(SUBSCRIPTION_JSON, "SUBSCRIPTION")
        val decryptMs = List(RUNS) { timeMs { cipher.decrypt(encrypted, "SUBSCRIPTION") } }

        Log.i(
            BENCH_TAG,
            "payload=${SUBSCRIPTION_JSON.length}B cipherText=${encrypted.length}B " +
                "firstUse(keyGen+encrypt)=${"%.2f".format(keyGenMs)}ms " +
                "encrypt ${stats(encryptMs)} decrypt ${stats(decryptMs)}"
        )
    }

    private fun assertFails(block: () -> Unit) {
        try {
            block()
        } catch (e: Exception) {
            return
        }
        fail("Expected decryption to fail")
    }

    internal companion object {
        const val TEST_ALIAS = "dengage_prefs_key_test"
        const val BENCH_TAG = "DengageSecureBench"
        private const val RUNS = 50

        val SUBSCRIPTION_JSON = """{"integrationKey":"abcdefghijklmnopqrstuvwxyz0123456789abcdefghijklmnopqrstuvwxyz",""" +
            """"token":"dQw4w9WgXcQ:APA91bHPRgkF3JUikC4ENAHEeMrd41Zxv3hVZjC9KtT8OvPVGJ-hQMRKRrZuJAEcl7B338qju59zJMjw2DELjzEvxwYv7hH5Ynpc1ODQ0aT4U4OFEeco8ohsN5PjL1iC2dNtk2BAokeMCg2ZXKqpc8FXKmhX94kIxQ",""" +
            """"appVersion":"6.4.1","sdkVersion":"6.0.107","udid":"8a1f6c2e-3b4d-4e5f-9a6b-7c8d9e0f1a2b",""" +
            """"advertisingId":"","carrierId":"28601","contactKey":"user-1234567","permission":true,""" +
            """"trackingPermission":true,"tokenType":"A","testGroup":"","country":"TR","language":"tr",""" +
            """"timezone":"Europe/Istanbul","partner_device_id":"","locationPermission":"none"}"""

        fun timeMs(block: () -> Unit): Double {
            val start = System.nanoTime()
            block()
            return (System.nanoTime() - start) / 1_000_000.0
        }

        fun stats(values: List<Double>): String {
            val sorted = values.sorted()
            fun p(q: Double) = sorted[((sorted.size - 1) * q).toInt()]
            return "median=${"%.2f".format(p(0.5))}ms p90=${"%.2f".format(p(0.9))}ms max=${"%.2f".format(sorted.last())}ms"
        }
    }
}
