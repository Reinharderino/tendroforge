/*
 * Frontera con libargon2 y OpenSSL. Ningún algoritmo criptográfico está escrito aquí: solo se llama
 * a implementaciones auditadas.
 */
#include <argon2.h>
#include <openssl/crypto.h>
#include <openssl/evp.h>
#include <stddef.h>
#include <sys/random.h>

enum { SALT_BYTES = 16, HASH_BYTES = 32 };

/* getentropy entrega como máximo 256 bytes por llamada. Devuelve 1 si lo logró. */
int tendroforge_entropy(unsigned char *bytes, int length)
{
    for (int done = 0; done < length;) {
        int chunk = length - done > 256 ? 256 : length - done;
        if (getentropy(bytes + done, (size_t)chunk) != 0) return 0;
        done += chunk;
    }
    return 1;
}

/* Escribe el hash codificado ($argon2id$v=19$m=...) en `encoded`. Devuelve 1 si lo logró. */
int tendroforge_argon2_hash(const char *password, int password_length, int passes, int memory_kib,
                            int lanes, char *encoded, int encoded_size)
{
    unsigned char salt[SALT_BYTES];
    if (!tendroforge_entropy(salt, SALT_BYTES)) return 0;
    return argon2id_hash_encoded((uint32_t)passes, (uint32_t)memory_kib, (uint32_t)lanes, password,
                                 (size_t)password_length, salt, SALT_BYTES, HASH_BYTES, encoded,
                                 (size_t)encoded_size) == ARGON2_OK;
}

/* 1 si coincide. Un hash malformado no coincide con nada. La comparación es en tiempo constante. */
int tendroforge_argon2_verify(const char *encoded, const char *password, int password_length)
{
    return argon2id_verify(encoded, password, (size_t)password_length) == ARGON2_OK;
}

int tendroforge_sha256(const void *data, int length, unsigned char *digest)
{
    unsigned int size = 0;
    return EVP_Digest(data, (size_t)length, digest, &size, EVP_sha256(), NULL) == 1 && size == 32;
}

/* Tiempo constante: no revela cuántos bytes coinciden. */
int tendroforge_secure_equals(const void *a, const void *b, int length)
{
    return CRYPTO_memcmp(a, b, (size_t)length) == 0;
}
