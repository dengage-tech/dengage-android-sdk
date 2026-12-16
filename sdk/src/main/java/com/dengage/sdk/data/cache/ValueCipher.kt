package com.dengage.sdk.data.cache

/**
 * Encrypts and decrypts single preference values.
 *
 * [associatedData] is authenticated but not encrypted: [SecureValueStore] passes the preference
 * key name, so a value copied under another key fails to decrypt.
 */
internal interface ValueCipher {

    fun encrypt(plainText: String, associatedData: String): String

    fun decrypt(cipherText: String, associatedData: String): String

    /** Drops any cached key handle, so the next call loads the key again. */
    fun reset() {}
}
