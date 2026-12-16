package com.dengage.sdk.data.cache

import android.content.Context
import android.content.SharedPreferences
import android.util.Base64
import androidx.test.core.app.ApplicationProvider
import com.dengage.sdk.util.ContextHolder
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config

@Config(manifest = Config.NONE, sdk = [33])
@RunWith(RobolectricTestRunner::class)
class SecureValueStoreTest {

    /** Reversible stand-in for the Keystore cipher, which Robolectric does not provide. */
    private class FakeCipher : ValueCipher {
        var encryptCalls = 0
        var decryptCalls = 0
        var resetCalls = 0
        var failEncrypt = false
        var failDecrypt = false

        override fun encrypt(plainText: String, associatedData: String): String {
            encryptCalls++
            if (failEncrypt) throw java.security.KeyStoreException("encrypt failed")
            val bytes = "$associatedData|$plainText".toByteArray().reversedArray()
            return Base64.encodeToString(bytes, Base64.NO_WRAP)
        }

        override fun decrypt(cipherText: String, associatedData: String): String {
            decryptCalls++
            if (failDecrypt) throw javax.crypto.AEADBadTagException("decrypt failed")
            val text = String(Base64.decode(cipherText, Base64.NO_WRAP).reversedArray())
            val prefix = "$associatedData|"
            if (!text.startsWith(prefix)) throw javax.crypto.AEADBadTagException("wrong key")
            return text.removePrefix(prefix)
        }

        override fun reset() {
            resetCalls++
        }
    }

    private lateinit var prefs: SharedPreferences
    private lateinit var cipher: FakeCipher
    private lateinit var store: SecureValueStore

    @Before
    fun setup() {
        val context = ApplicationProvider.getApplicationContext<Context>()
        ContextHolder.context = context
        prefs = context.getSharedPreferences("secure_value_store_test", Context.MODE_PRIVATE)
        prefs.edit().clear().commit()
        cipher = FakeCipher()
        store = SecureValueStore(prefs, cipher)
    }

    @Test
    fun `stored value is prefixed cipher text under the _ENC key, never plain text`() {
        store.putString(KEY, TOKEN)

        val raw = prefs.getString(ENC_KEY, null)!!
        assertTrue(raw.startsWith(SecureValueStore.PREFIX))
        assertFalse(raw.contains(TOKEN))
        assertFalse(prefs.contains(KEY))
        assertEquals(TOKEN, store.getString(KEY))
    }

    @Test
    fun `value survives a new store instance`() {
        store.putString(KEY, TOKEN)

        assertEquals(TOKEN, SecureValueStore(prefs, cipher).getString(KEY))
    }

    @Test
    fun `plain text value from an older SDK is moved to the _ENC key`() {
        prefs.edit().putString(KEY, TOKEN).commit()

        assertEquals(TOKEN, store.getString(KEY))
        assertFalse(prefs.contains(KEY))
        assertTrue(prefs.getString(ENC_KEY, null)!!.startsWith(SecureValueStore.PREFIX))
        assertEquals(TOKEN, SecureValueStore(prefs, cipher).getString(KEY))
    }

    @Test
    fun `an older SDK reading the file finds no value under the plain key`() {
        prefs.edit().putString(KEY, TOKEN).commit()
        store.getString(KEY)
        store.putString(OTHER_KEY, "{\"token\":\"$TOKEN\"}")

        assertFalse(prefs.contains(KEY))
        assertFalse(prefs.contains(OTHER_KEY))
    }

    @Test
    fun `plain text written by an older SDK after a downgrade wins over the stale _ENC value`() {
        store.putString(KEY, "token-before-downgrade")
        // The app went back to an older SDK, which wrote a newer plain text value.
        prefs.edit().putString(KEY, TOKEN).commit()

        val upgradedAgain = SecureValueStore(prefs, cipher)

        assertEquals(TOKEN, upgradedAgain.getString(KEY))
        assertFalse(prefs.contains(KEY))
        assertEquals(TOKEN, SecureValueStore(prefs, cipher).getString(KEY))
    }

    @Test
    fun `value is decrypted once and then served from memory`() {
        store.putString(KEY, TOKEN)
        val reader = SecureValueStore(prefs, cipher)

        repeat(50) { assertEquals(TOKEN, reader.getString(KEY)) }
        assertEquals(1, cipher.decryptCalls)
    }

    @Test
    fun `missing value is cached as missing`() {
        repeat(5) { assertNull(store.getString(KEY)) }
        assertEquals(0, cipher.decryptCalls)
    }

    @Test
    fun `undecryptable value reads as missing and stays on disk until replaced`() {
        store.putString(KEY, TOKEN)
        val raw = prefs.getString(ENC_KEY, null)
        cipher.failDecrypt = true

        assertNull(SecureValueStore(prefs, cipher).getString(KEY))
        assertEquals(2, cipher.decryptCalls)
        assertEquals(2, cipher.resetCalls)
        assertEquals(raw, prefs.getString(ENC_KEY, null))
    }

    @Test
    fun `value cannot be read under another key`() {
        store.putString(KEY, TOKEN)
        prefs.edit().putString(OTHER_ENC_KEY, prefs.getString(ENC_KEY, null)).commit()

        assertNull(store.getString(OTHER_KEY))
    }

    @Test
    fun `_ENC value without the prefix reads as missing`() {
        prefs.edit().putString(ENC_KEY, TOKEN).commit()

        assertNull(store.getString(KEY))
        assertEquals(0, cipher.decryptCalls)
    }

    @Test
    fun `when encryption fails the value is kept in memory only, never as plain text`() {
        store.putString(KEY, "old-value")
        cipher.failEncrypt = true

        store.putString(KEY, TOKEN)

        assertEquals(TOKEN, store.getString(KEY))
        assertFalse(prefs.contains(KEY))
        assertFalse(prefs.contains(ENC_KEY))
        assertNull(SecureValueStore(prefs, cipher).getString(KEY))
    }

    @Test
    fun `when migration cannot encrypt, the plain text value is removed from disk`() {
        prefs.edit().putString(KEY, TOKEN).commit()
        cipher.failEncrypt = true

        assertEquals(TOKEN, store.getString(KEY))
        assertFalse(prefs.contains(KEY))
        assertFalse(prefs.contains(ENC_KEY))
    }

    @Test
    fun `null removes the value`() {
        store.putString(KEY, TOKEN)

        store.putString(KEY, null)

        assertNull(store.getString(KEY))
        assertFalse(prefs.contains(KEY))
        assertFalse(prefs.contains(ENC_KEY))
    }

    @Test
    fun `clearCache reads the value from disk again`() {
        store.putString(KEY, TOKEN)
        prefs.edit().clear().commit()
        assertEquals(TOKEN, store.getString(KEY))

        store.clearCache()

        assertNull(store.getString(KEY))
    }

    @Test
    fun `non string value under the key reads as missing`() {
        prefs.edit().putInt(KEY, 5).putInt(ENC_KEY, 5).commit()

        assertNull(store.getString(KEY))
    }

    private companion object {
        const val KEY = "TOKEN"
        const val OTHER_KEY = "SUBSCRIPTION"
        const val ENC_KEY = "TOKEN_ENC"
        const val OTHER_ENC_KEY = "SUBSCRIPTION_ENC"
        const val TOKEN = "fcm-token-abc123:APA91bExampleTokenValue"
    }
}
