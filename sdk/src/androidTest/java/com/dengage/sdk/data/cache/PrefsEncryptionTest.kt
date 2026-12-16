package com.dengage.sdk.data.cache

import android.content.Context
import android.util.Log
import androidx.test.platform.app.InstrumentationRegistry
import com.dengage.sdk.data.cache.KeystoreValueCipherTest.Companion.BENCH_TAG
import com.dengage.sdk.data.cache.KeystoreValueCipherTest.Companion.timeMs
import com.dengage.sdk.domain.subscription.model.Subscription
import com.dengage.sdk.util.Constants
import com.dengage.sdk.util.ContextHolder
import java.io.File
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test

/** Checks what actually lands in `___DEN_DEVICE_UNIQUE_ID___.xml` on a real Keystore. */
class PrefsEncryptionTest {

    private lateinit var context: Context

    @Before
    fun setup() {
        context = InstrumentationRegistry.getInstrumentation().targetContext
        ContextHolder.context = context
        Prefs.clear()
    }

    @After
    fun tearDown() {
        Prefs.clear()
    }

    @Test
    fun tokenAndSubscriptionAreNotStoredAsPlainText() {
        Prefs.token = TOKEN
        Prefs.subscription = subscription()
        Prefs.previousSubscription = subscription()
        Prefs.preferences.edit().commit() // flush pending apply() writes to disk

        val file = prefsFile().readText()
        assertFalse(file.contains(TOKEN))
        assertFalse(file.contains(CONTACT_KEY))
        for (key in SECURE_KEYS) {
            val encrypted = Prefs.preferences.getString(SecureValueStore.encryptedKey(key), null)
            assertTrue(key, encrypted!!.startsWith(SecureValueStore.PREFIX))
            // An older SDK reads the plain key: it must find nothing rather than cipher text.
            assertFalse(key, Prefs.preferences.contains(key))
        }

        Prefs.clearSecureCacheForTest()
        assertEquals(TOKEN, Prefs.token)
        assertEquals(TOKEN, Prefs.subscription?.token)
        assertEquals(CONTACT_KEY, Prefs.previousSubscription?.contactKey)
    }

    @Test
    fun plainTextValuesFromOlderSdkAreMigrated() {
        val json = com.dengage.sdk.util.GsonHolder.toJson(subscription())
        Prefs.preferences.edit()
            .putString("TOKEN", TOKEN)
            .putString("SUBSCRIPTION", json)
            .commit()
        Prefs.clearSecureCacheForTest()

        assertEquals(TOKEN, Prefs.token)
        assertEquals(CONTACT_KEY, Prefs.subscription?.contactKey)

        Prefs.preferences.edit().commit()
        assertFalse(prefsFile().readText().contains(TOKEN))
        assertFalse(Prefs.preferences.contains("TOKEN"))
        assertFalse(Prefs.preferences.contains("SUBSCRIPTION"))
        assertTrue(Prefs.preferences.contains("TOKEN_ENC"))
        assertTrue(Prefs.preferences.contains("SUBSCRIPTION_ENC"))
    }

    @Test
    fun plainTextFromOlderSdkAfterDowngradeWinsOverStaleEncryptedValue() {
        Prefs.subscription = subscription()
        // The app went back to an older SDK, which rebuilt the subscription in plain text.
        val newer = subscription().copy(contactKey = "contact-after-downgrade")
        Prefs.preferences.edit()
            .putString("SUBSCRIPTION", com.dengage.sdk.util.GsonHolder.toJson(newer))
            .commit()
        Prefs.clearSecureCacheForTest()

        assertEquals("contact-after-downgrade", Prefs.subscription?.contactKey)
        assertFalse(Prefs.preferences.contains("SUBSCRIPTION"))
    }

    @Test
    fun emptyTokenRemovesTheEntry() {
        Prefs.token = TOKEN
        Prefs.token = ""

        assertEquals("", Prefs.token)
        assertFalse(Prefs.preferences.contains("TOKEN"))
        assertFalse(Prefs.preferences.contains("TOKEN_ENC"))
    }

    @Test
    fun measureSubscriptionReadCost() {
        Prefs.subscription = subscription()
        Prefs.clearSecureCacheForTest()

        val firstRead = timeMs { Prefs.subscription }
        val cachedReads = List(200) { timeMs { Prefs.subscription } }.sorted()

        Log.i(
            BENCH_TAG,
            "Prefs.subscription firstRead(decrypt)=${"%.2f".format(firstRead)}ms " +
                "cachedRead median=${"%.3f".format(cachedReads[cachedReads.size / 2])}ms"
        )
    }

    private fun prefsFile() =
        File(context.applicationInfo.dataDir, "shared_prefs/${Constants.PREFS_NAME}.xml")

    private fun subscription() = Subscription(
        integrationKey = "integration-key",
        token = TOKEN,
        deviceId = "8a1f6c2e-3b4d-4e5f-9a6b-7c8d9e0f1a2b",
        contactKey = CONTACT_KEY,
    )

    private companion object {
        const val TOKEN = "dQw4w9WgXcQ:APA91bHPRgkF3JUikC4ENAHEeMrd41Zxv3hVZjC9KtT8OvPVG"
        const val CONTACT_KEY = "contact-key-98765"
        val SECURE_KEYS = listOf("TOKEN", "SUBSCRIPTION", "PREVIOUS_SUBSCRIPTION")
    }
}
