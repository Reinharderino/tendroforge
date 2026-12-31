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
#include <signal.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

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

/* ---- forge dev: vigilar archivos y mantener corriendo la app ---- */

static int watched(const char *path)
{
    return ends_with(path, ".f90f") || ends_with(path, ".f90") || ends_with(path, ".sql") || ends_with(path, ".toml") ||
           ends_with(path, "schema.snapshot");
}

/* Mezcla conmutativa: no depende del orden en que readdir entrega los archivos. */
static unsigned long long mix(const char *path, const struct stat *info)
{
    unsigned long long h = 1469598103934665603ULL;
    for (const char *c = path; *c != '\0'; c++) h = (h ^ (unsigned char)*c) * 1099511628211ULL;
    h = (h ^ (unsigned long long)info->st_mtim.tv_sec) * 1099511628211ULL;
    h = (h ^ (unsigned long long)info->st_mtim.tv_nsec) * 1099511628211ULL;
    h = (h ^ (unsigned long long)info->st_size) * 1099511628211ULL;
    return h;
}

static unsigned long long fingerprint_of(const char *directory)
{
    DIR *handle = opendir(directory);
    if (handle == NULL) return 0;
    struct dirent *entry;
    unsigned long long total = 0;
    while ((entry = readdir(handle)) != NULL) {
        if (entry->d_name[0] == '.' || strcmp(entry->d_name, "build") == 0) continue;
        size_t length = strlen(directory) + strlen(entry->d_name) + 2;
        char *path = malloc(length);
        if (path == NULL) continue;
        strcpy(path, directory);
        if (!ends_with(directory, "/")) strcat(path, "/");
        strcat(path, entry->d_name);
        struct stat info;
        if (stat(path, &info) == 0) {
            if (S_ISDIR(info.st_mode)) total += fingerprint_of(path);
            else if (S_ISREG(info.st_mode) && watched(path)) total += mix(path, &info);
        }
        free(path);
    }
    closedir(handle);
    return total;
}

/* Una huella de los archivos que importan: cambia cuando alguno se crea, se edita o se borra. */
long long forge_fingerprint(const char *root) { return (long long)fingerprint_of(root); }

static volatile sig_atomic_t interrupted = 0;
static void on_interrupt(int signal_number) { (void)signal_number; interrupted = 1; }

void forge_trap_interrupt(void)
{
    struct sigaction action = {0};
    action.sa_handler = on_interrupt;
    sigaction(SIGINT, &action, NULL);
    sigaction(SIGTERM, &action, NULL);
}

int forge_interrupted(void) { return interrupted; }

void forge_sleep_ms(int milliseconds)
{
    struct timespec pause = {milliseconds / 1000, (long)(milliseconds % 1000) * 1000000L};
    nanosleep(&pause, NULL);
}

/* Lanza `program` con `directory` como directorio de trabajo. Devuelve el pid, o -1. */
int forge_spawn(const char *directory, const char *program)
{
    pid_t pid = fork();
    if (pid != 0) return (int)pid;
    if (chdir(directory) != 0) _exit(127);
    execl(program, program, (char *)NULL);
    _exit(127);
}

/* ¿Sigue corriendo? Si ya terminó lo recoge y deja su código en `status`. */
int forge_alive(int pid, int *status)
{
    int raw = 0;
    pid_t done = waitpid((pid_t)pid, &raw, WNOHANG);
    if (done == 0) return 1;
    *status = done < 0 ? -1 : (WIFEXITED(raw) ? WEXITSTATUS(raw) : 128 + WTERMSIG(raw));
    return 0;
}

/* SIGTERM, hasta `grace_ms` para que cierre solo, y SIGKILL si no lo hizo. */
void forge_stop(int pid, int grace_ms)
{
    int status;
    kill((pid_t)pid, SIGTERM);
    for (int waited = 0; waited < grace_ms; waited += 50) {
        if (!forge_alive(pid, &status)) return;
        forge_sleep_ms(50);
    }
    kill((pid_t)pid, SIGKILL);
    waitpid((pid_t)pid, &status, 0);
}
