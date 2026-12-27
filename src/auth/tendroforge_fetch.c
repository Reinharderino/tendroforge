/*
 * Cliente HTTP mínimo sobre libcurl, para hablar con proveedores OIDC. Verificación TLS siempre
 * activa (la de libcurl por defecto), sin seguir redirecciones, con tiempo y tamaño de respuesta acotados.
 */
#include <curl/curl.h>
#include <stdlib.h>
#include <string.h>

enum { MAX_RESPONSE_BYTES = 1048576, TIMEOUT_S = 10 };

struct buffer { char *data; size_t length; int too_large; };

static size_t collect(char *chunk, size_t size, size_t count, void *context)
{
    struct buffer *buffer = context;
    size_t bytes = size * count;
    if (buffer->length + bytes > MAX_RESPONSE_BYTES) { buffer->too_large = 1; return 0; }
    char *grown = realloc(buffer->data, buffer->length + bytes + 1);
    if (grown == NULL) return 0;
    memcpy(grown + buffer->length, chunk, bytes);
    buffer->data = grown;
    buffer->length += bytes;
    buffer->data[buffer->length] = '\0';
    return bytes;
}

/* GET si `form` es NULL; si no, POST application/x-www-form-urlencoded. Devuelve el código HTTP, o 0 si
 * no hubo respuesta (`*body` queda con el mensaje de error de libcurl). `*body` se libera con free. */
long tendroforge_http_fetch(const char *url, const char *form, char **body, int *body_length)
{
    static int initialized;
    if (!initialized) { curl_global_init(CURL_GLOBAL_DEFAULT); initialized = 1; }

    struct buffer buffer = {0};
    char error[CURL_ERROR_SIZE] = "";
    long status = 0;
    CURL *curl = curl_easy_init();
    if (curl == NULL) { *body = strdup("libcurl no inicializó"); *body_length = (int)strlen(*body); return 0; }

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_PROTOCOLS_STR, "https,http"); /* Fortran limita http a localhost */
    curl_easy_setopt(curl, CURLOPT_FOLLOWLOCATION, 0L);
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, (long)TIMEOUT_S);
    curl_easy_setopt(curl, CURLOPT_NOSIGNAL, 1L);
    curl_easy_setopt(curl, CURLOPT_ERRORBUFFER, error);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, collect);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &buffer);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "tendroforge");
    if (form != NULL) curl_easy_setopt(curl, CURLOPT_POSTFIELDS, form);
    struct curl_slist *headers = curl_slist_append(NULL, "Accept: application/json");
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);

    CURLcode result = curl_easy_perform(curl);
    if (result == CURLE_OK) {
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &status);
    } else {
        free(buffer.data);
        buffer.data = strdup(buffer.too_large ? "respuesta demasiado grande" : (error[0] ? error : curl_easy_strerror(result)));
        buffer.length = buffer.data ? strlen(buffer.data) : 0;
    }
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    if (buffer.data == NULL) { buffer.data = calloc(1, 1); buffer.length = 0; }
    *body = buffer.data;
    *body_length = (int)buffer.length;
    return status;
}

long tendroforge_fetch_get(const char *url, char **body, int *body_length)
{
    return tendroforge_http_fetch(url, NULL, body, body_length);
}
