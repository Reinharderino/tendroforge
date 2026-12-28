/*
 * Frontera con POSIX para las pruebas de punta a punta: procesos, señales y sockets. Sin lógica de
 * pruebas: todo lo demás está en Fortran.
 */
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <poll.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

/* Lanza `path` con el entorno del padre más `env` ("CLAVE=valor\n..."). La salida estándar y la de
 * errores van a un pipe no bloqueante que queda en *output. Devuelve el pid, o -1. */
int e2e_spawn(const char *path, const char *env, int *output)
{
    int pipe_fds[2];
    if (pipe(pipe_fds) != 0) return -1;
    pid_t pid = fork();
    if (pid < 0) return -1;
    if (pid == 0) {
        char *copy = strdup(env);
        for (char *line = strtok(copy, "\n"); line != NULL; line = strtok(NULL, "\n")) {
            char *equals = strchr(line, '=');
            if (equals == NULL) continue;
            *equals = '\0';
            setenv(line, equals + 1, 1);
        }
        dup2(pipe_fds[1], 1);
        dup2(pipe_fds[1], 2);
        close(pipe_fds[0]);
        close(pipe_fds[1]);
        execl(path, path, (char *)NULL);
        _exit(127);
    }
    close(pipe_fds[1]);
    fcntl(pipe_fds[0], F_SETFL, fcntl(pipe_fds[0], F_GETFL) | O_NONBLOCK);
    *output = pipe_fds[0];
    return (int)pid;
}

/* Lo que haya en el pipe ahora, sin esperar. Devuelve los bytes leídos (0 si no hay nada). */
int e2e_read(int fd, char *buffer, int capacity)
{
    ssize_t count = read(fd, buffer, (size_t)capacity);
    return count > 0 ? (int)count : 0;
}

/* -1 si sigue vivo; si terminó, su código de salida, o 128 + la señal que lo mató. */
int e2e_try_wait(int pid)
{
    int status;
    pid_t done = waitpid((pid_t)pid, &status, WNOHANG);
    if (done == 0) return -1;
    if (done < 0) return -2;
    return WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status);
}

int e2e_signal(int pid, int which)
{
    static const int numbers[] = {SIGTERM, SIGKILL, SIGSTOP, SIGCONT};
    if (which < 0 || which > 3) return -1;
    return kill((pid_t)pid, numbers[which]);
}

void e2e_close(int fd) { close(fd); }

int e2e_free_port(void)
{
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    struct sockaddr_in address = {.sin_family = AF_INET, .sin_addr.s_addr = htonl(INADDR_LOOPBACK)};
    socklen_t length = sizeof address;
    if (fd < 0 || bind(fd, (struct sockaddr *)&address, sizeof address) != 0 ||
        getsockname(fd, (struct sockaddr *)&address, &length) != 0) {
        if (fd >= 0) close(fd);
        return -1;
    }
    close(fd);
    return ntohs(address.sin_port);
}

/* Conecta a 127.0.0.1:port. Devuelve el descriptor, o -1 si nadie escucha. */
int e2e_connect(int port)
{
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    struct sockaddr_in address = {.sin_family = AF_INET, .sin_port = htons((uint16_t)port),
                                  .sin_addr.s_addr = htonl(INADDR_LOOPBACK)};
    if (fd < 0) return -1;
    if (connect(fd, (struct sockaddr *)&address, sizeof address) != 0) { close(fd); return -1; }
    return fd;
}

int e2e_send(int fd, const char *data, int length)
{
    int sent = 0;
    while (sent < length) {
        ssize_t count = send(fd, data + sent, (size_t)(length - sent), MSG_NOSIGNAL);
        if (count <= 0) return -1;
        sent += (int)count;
    }
    return sent;
}

/* Espera hasta timeout_ms. Devuelve los bytes leídos, 0 si el otro lado cerró, -1 si venció el plazo o
 * hubo un error (una conexión reiniciada cuenta como cierre). */
int e2e_recv(int fd, char *buffer, int capacity, int timeout_ms)
{
    struct pollfd waiting = {.fd = fd, .events = POLLIN};
    int ready = poll(&waiting, 1, timeout_ms);
    if (ready <= 0) return -1;
    ssize_t count = recv(fd, buffer, (size_t)capacity, 0);
    if (count < 0) return errno == ECONNRESET ? 0 : -1;
    return (int)count;
}

void e2e_shutdown_write(int fd) { shutdown(fd, SHUT_WR); }

void e2e_sleep_ms(int milliseconds)
{
    struct timespec pause = {.tv_sec = milliseconds / 1000, .tv_nsec = (milliseconds % 1000) * 1000000L};
    nanosleep(&pause, NULL);
}

long long e2e_now_ms(void)
{
    struct timespec now;
    clock_gettime(CLOCK_MONOTONIC, &now);
    return (long long)now.tv_sec * 1000 + now.tv_nsec / 1000000;
}

long long e2e_epoch(void) { return (long long)time(NULL); }
