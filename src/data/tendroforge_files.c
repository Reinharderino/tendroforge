/*
 * Fortran no tiene forma estándar de listar un directorio: esto devuelve los .sql de uno.
 */
#include <dirent.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>

/* Nombres separados por "\n", en cualquier orden (Fortran los ordena por versión). Devuelve "" si el
 * directorio no existe: una app sin migraciones no necesita crearlo. NULL ante cualquier otro error.
 * El resultado se libera con free. */
char *tendroforge_list_sql(const char *directory)
{
    DIR *handle = opendir(directory);
    if (handle == NULL) return errno == ENOENT ? calloc(1, 1) : NULL;
    size_t used = 0, capacity = 256;
    char *names = malloc(capacity);
    struct dirent *entry;
    while (names != NULL && (entry = readdir(handle)) != NULL) {
        size_t length = strlen(entry->d_name);
        if (length < 5 || strcmp(entry->d_name + length - 4, ".sql") != 0) continue;
        if (used + length + 2 > capacity) {
            while (used + length + 2 > capacity) capacity *= 2;
            char *grown = realloc(names, capacity);
            if (grown == NULL) { free(names); names = NULL; break; }
            names = grown;
        }
        memcpy(names + used, entry->d_name, length);
        used += length;
        names[used++] = '\n';
    }
    closedir(handle);
    if (names != NULL) names[used] = '\0';
    return names;
}

/* Nombres de los archivos regulares de un directorio, sin los ocultos, separados por "\n". "" si el
 * directorio no existe, NULL ante cualquier otro error. Se libera con free. */
char *tendroforge_list_dir(const char *directory)
{
    DIR *handle = opendir(directory);
    if (handle == NULL) return errno == ENOENT ? calloc(1, 1) : NULL;
    size_t used = 0, capacity = 256;
    char *names = malloc(capacity);
    struct dirent *entry;
    while (names != NULL && (entry = readdir(handle)) != NULL) {
        if (entry->d_name[0] == '.') continue;
        if (entry->d_type != DT_REG && entry->d_type != DT_UNKNOWN) continue;
        size_t length = strlen(entry->d_name);
        while (used + length + 2 > capacity) {
            capacity *= 2;
            char *grown = realloc(names, capacity);
            if (grown == NULL) { free(names); names = NULL; break; }
            names = grown;
        }
        if (names == NULL) break;
        memcpy(names + used, entry->d_name, length);
        used += length;
        names[used++] = '\n';
    }
    closedir(handle);
    if (names != NULL) names[used] = '\0';
    return names;
}
