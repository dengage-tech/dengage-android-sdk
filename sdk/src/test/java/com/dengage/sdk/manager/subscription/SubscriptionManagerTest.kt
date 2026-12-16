package com.dengage.sdk.manager.subscription

import androidx.test.platform.app.InstrumentationRegistry
import com.dengage.sdk.data.cache.Prefs
import com.dengage.sdk.data.remote.api.DeviceConfigurationPreference
import com.dengage.sdk.util.ContextHolder
import org.junit.After
import org.junit.Assert
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.RobolectricTestRunner
import org.robolectric.annotation.Config

@Config(manifest = Config.NONE)
@RunWith(RobolectricTestRunner::class)
class SubscriptionManagerTest {

    private lateinit var manager: SubscriptionManager

    @Before
    fun setup() {
        ContextHolder.context = InstrumentationRegistry.getInstrumentation().context
        Prefs.subscription = null
        manager = SubscriptionManager()
        manager.buildSubscription("key", null, "device", DeviceConfigurationPreference.Google, "X", null)
    }

    @After
    fun tearDown() {
        Prefs.subscription = null
    }

    @Test
    fun `init contactKey is stored`() {
        Assert.assertEquals("X", Prefs.subscription?.contactKey)
    }

    @Test
    fun `logout is not overwritten by init contactKey`() {
        manager.setContactKey(null)
        manager.setLanguage("zz")

        Assert.assertEquals("", Prefs.subscription?.contactKey)
    }

    @Test
    fun `user switch is not overwritten by init contactKey`() {
        manager.setContactKey("Y")
        manager.setLanguage("zz")

        Assert.assertEquals("Y", Prefs.subscription?.contactKey)
    }

    // A new process: a new manager over the same stored prefs.
    private fun restart(initKey: String?) {
        manager = SubscriptionManager()
        manager.buildSubscription("key", null, "device", DeviceConfigurationPreference.Google, initKey, null)
    }

    private fun stored() = Prefs.subscription?.contactKey

    private fun callEveryOtherSetter() {
        manager.setToken("token")
        manager.setDeviceId("device2")
        manager.setCountry("TR")
        manager.setUserPermission(false)
        manager.setFirebaseIntegrationKey("fb2")
        manager.setHuaweiIntegrationKey("hms2")
        manager.setPartnerDeviceId("partner")
        manager.setLanguage("zz")
        manager.setLocationPermission("ALWAYS")
        manager.saveSubscription(Prefs.subscription!!)
    }

    @Test
    fun `no other setter brings the init key back after logout`() {
        manager.setContactKey(null)
        callEveryOtherSetter()
        Assert.assertEquals("", stored())
    }

    @Test
    fun `no other setter brings the init key back after user switch`() {
        manager.setContactKey("Y")
        callEveryOtherSetter()
        Assert.assertEquals("Y", stored())
    }

    @Test
    fun `fresh install without init key has no contactKey`() {
        Prefs.subscription = null
        restart(null)
        callEveryOtherSetter()
        Assert.assertEquals("", stored())
    }

    @Test
    fun `restart without init key keeps the last user`() {
        manager.setContactKey("Y")
        restart(null)
        Assert.assertEquals("Y", stored())
    }

    @Test
    fun `restart without init key stays logged out`() {
        manager.setContactKey(null)
        restart(null)
        Assert.assertEquals("", stored())
    }

    @Test
    fun `restart with a new init key replaces the stored user`() {
        restart("Z")
        Assert.assertEquals("Z", stored())
    }

    @Test
    fun `restart with a stale init key binds it again`() {
        manager.setContactKey(null)
        restart("X")
        Assert.assertEquals("X", stored())
    }

    @Test
    fun `repeated login logout and switch always keeps the last value`() {
        listOf("Y", null, "X", "Z", null, "Y").forEach {
            manager.setContactKey(it)
            callEveryOtherSetter()
            Assert.assertEquals(it ?: "", stored())
        }
    }

    @Test
    fun `setContactKey reports a change only when the key differs`() {
        Assert.assertFalse(manager.setContactKey("X"))
        Assert.assertTrue(manager.setContactKey("Y"))
        Assert.assertFalse(manager.setContactKey("Y"))
    }
}
