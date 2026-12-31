/*
 * Fortran no tiene forma estándar de listar directorios: esto busca los .f90f bajo una ruta, y también los .f90 si
 * se pide: forge los mira para comprobar los tipos sellados.
 * Salta build/ y los directorios ocultos (.git, por ejemplo).
 */
#include <dirent.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <errno.h>

struct list { char **paths; size_t count, capacity; int plain; };

static int add(struct list *list, const char *path)
{
    if (list->count == list->capacity) {
        size_t capacity = list->capacity ? 2 * list->capacity : 16;
        char **grown = realloc(list->paths, capacity * sizeof *grown);
        if (grown == NULL) return 0;
        list->paths = grown;
        list->capacity = capacity;
    }
    list->paths[list->count] = strdup(path);
    return list->paths[list->count++] != NULL;
}

static int ends_with(const char *text, const char *suffix)
{
    size_t length = strlen(text), suffix_length = strlen(suffix);
    return length >= suffix_length && strcmp(text + length - suffix_length, suffix) == 0;
}

static int wanted(const struct list *list, const char *path)
{
    return ends_with(path, ".f90f") || (list->plain && ends_with(path, ".f90"));
}

static int walk(struct list *list, const char *directory)
{
    DIR *handle = opendir(directory);
    if (handle == NULL) return 1; /* sin permiso o inexistente: no hay fuentes que listar */
    struct dirent *entry;
    int ok = 1;
    while (ok && (entry = readdir(handle)) != NULL) {
        if (entry->d_name[0] == '.' || strcmp(entry->d_name, "build") == 0) continue;
        size_t length = strlen(directory) + strlen(entry->d_name) + 2;
        char *path = malloc(length);
        if (path == NULL) { ok = 0; break; }
        strcpy(path, directory);
        if (!ends_with(directory, "/")) strcat(path, "/");
        strcat(path, entry->d_name);
        struct stat info;
        if (stat(path, &info) == 0) {
            if (S_ISDIR(info.st_mode)) ok = walk(list, path);
            else if (S_ISREG(info.st_mode) && wanted(list, path)) ok = add(list, path);
        }
        free(path);
    }
    closedir(handle);
    return ok;
}

static int compare(const void *a, const void *b) { return strcmp(*(char *const *)a, *(char *const *)b); }

/* Rutas ordenadas, separadas por "\n". Libera el resultado con forge_free. NULL si no hubo memoria. */
char *forge_find_sources(const char *root, int plain)
{
    struct list list = {.plain = plain};
    struct stat info;
    int ok = 1;
    if (stat(root, &info) == 0 && S_ISREG(info.st_mode)) ok = wanted(&list, root) ? add(&list, root) : 1;
    else ok = walk(&list, root);
    if (ok && list.count > 0) qsort(list.paths, list.count, sizeof *list.paths, compare);

    size_t total = 1;
    for (size_t i = 0; i < list.count; i++) total += strlen(list.paths[i]) + 1;
    char *joined = ok ? malloc(total) : NULL;
    if (joined != NULL) {
        joined[0] = '\0';
        for (size_t i = 0; i < list.count; i++) { strcat(joined, list.paths[i]); strcat(joined, "\n"); }
    }
    for (size_t i = 0; i < list.count; i++) free(list.paths[i]);
    free(list.paths);
    return joined;
}

void forge_free(void *memory) { free(memory); }

/* 0 si creó el directorio, 1 si ya existía, -1 si falló. */
int forge_make_directory(const char *path)
{
    if (mkdir(path, 0755) == 0) return 0;
    return errno == EEXIST ? 1 : -1;
}
