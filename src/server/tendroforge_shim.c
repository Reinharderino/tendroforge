/*
 * Frontera entre libmicrohttpd y Fortran.
 *
 * Existe porque MHD_start_daemon es variádica y Fortran no puede llamarla de forma portable.
 * Aquí solo hay transporte y procesos: el socket compartido, los workers, señales, acumular el
 * cuerpo con límite y enviar la respuesta. Cada proceso tiene un solo hilo: nada necesita bloqueos.
 */
#define _GNU_SOURCE /* sched_getaffinity */
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <microhttpd.h>
#include <netinet/in.h>
#include <sched.h>
#include <signal.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/random.h>
#include <sys/socket.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#ifdef __linux__
#include <sys/prctl.h>
#define TENDROFORGE_POLL_MODE MHD_USE_EPOLL
#else
#define TENDROFORGE_POLL_MODE MHD_NO_FLAG
#endif

struct header { const char *name; const char *value; };

/* Una petición en curso. Las cadenas de `headers` pertenecen a MHD y viven lo que la petición. */
struct exchange {
    struct MHD_Connection *connection;
    struct MHD_Response *response;
    const char *method;
    char *target;
    char *body;
    size_t body_length;
    size_t body_capacity;
    struct header *headers;
    int header_count;
    bool started;
    bool too_large;
    char client_ip[INET6_ADDRSTRLEN];
};

/* Implementada en Fortran (tendroforge_server.f90). */
void tendroforge_dispatch(struct exchange *exchange);

static struct MHD_Daemon *server;
static size_t max_body;
static int in_flight;
static volatile sig_atomic_t stop_requested;

static void on_signal(int signal_number) { (void)signal_number; stop_requested = 1; }

/* MHD decodificaría aquí la URL; se desactiva porque Fortran la valida y decodifica. */
static size_t keep_escaped(void *cls, struct MHD_Connection *connection, char *text)
{
    (void)cls; (void)connection;
    return strlen(text);
}

static void *on_target(void *cls, const char *target, struct MHD_Connection *connection)
{
    (void)cls;
    struct exchange *exchange = calloc(1, sizeof *exchange);
    if (exchange == NULL) return NULL;
    exchange->target = strdup(target);
    if (exchange->target == NULL) { free(exchange); return NULL; }
    exchange->connection = connection;
    in_flight++;
    return exchange;
}

static void on_completed(void *cls, struct MHD_Connection *connection, void **context,
                         enum MHD_RequestTerminationCode reason)
{
    (void)cls; (void)connection; (void)reason;
    struct exchange *exchange = *context;
    if (exchange == NULL) return;
    if (exchange->response != NULL) MHD_destroy_response(exchange->response);
    free(exchange->headers);
    free(exchange->body);
    free(exchange->target);
    free(exchange);
    *context = NULL;
    in_flight--;
}

static enum MHD_Result append_body(struct exchange *exchange, const char *data, size_t size)
{
    if (exchange->too_large) return MHD_YES; /* se descarta; al final se responde 413 */
    if (size > max_body - exchange->body_length) {
        exchange->too_large = true;
        return MHD_YES;
    }
    if (exchange->body_length + size > exchange->body_capacity) {
        size_t capacity = 2 * (exchange->body_length + size);
        if (capacity > max_body) capacity = max_body;
        char *grown = realloc(exchange->body, capacity);
        if (grown == NULL) return MHD_NO;
        exchange->body = grown;
        exchange->body_capacity = capacity;
    }
    memcpy(exchange->body + exchange->body_length, data, size);
    exchange->body_length += size;
    return MHD_YES;
}

static enum MHD_Result collect_header(void *cls, enum MHD_ValueKind kind, const char *name,
                                      const char *value)
{
    (void)kind;
    struct exchange *exchange = cls;
    exchange->headers[exchange->header_count].name = name;
    exchange->headers[exchange->header_count].value = value != NULL ? value : "";
    exchange->header_count++;
    return MHD_YES;
}

/* Fortran responde llamando a tendroforge_reply_*; si no lo logra, se cierra la conexión. */
static void read_client_ip(struct exchange *exchange)
{
    const union MHD_ConnectionInfo *info =
        MHD_get_connection_info(exchange->connection, MHD_CONNECTION_INFO_CLIENT_ADDRESS);
    exchange->client_ip[0] = '\0';
    if (info == NULL || info->client_addr == NULL) return;
    const struct sockaddr *address = info->client_addr;
    if (address->sa_family == AF_INET) {
        inet_ntop(AF_INET, &((const struct sockaddr_in *)address)->sin_addr, exchange->client_ip,
                  sizeof exchange->client_ip);
    } else if (address->sa_family == AF_INET6) {
        inet_ntop(AF_INET6, &((const struct sockaddr_in6 *)address)->sin6_addr, exchange->client_ip,
                  sizeof exchange->client_ip);
    }
}

static enum MHD_Result dispatch(struct exchange *exchange)
{
    read_client_ip(exchange);
    int total = MHD_get_connection_values(exchange->connection, MHD_HEADER_KIND, NULL, NULL);
    if (total > 0) {
        exchange->headers = calloc((size_t)total, sizeof *exchange->headers);
        if (exchange->headers == NULL) return MHD_NO;
        MHD_get_connection_values(exchange->connection, MHD_HEADER_KIND, collect_header, exchange);
    }
    tendroforge_dispatch(exchange);
    return exchange->response != NULL ? MHD_YES : MHD_NO;
}

static bool declares_too_much(struct MHD_Connection *connection)
{
    const char *length = MHD_lookup_connection_value(connection, MHD_HEADER_KIND, "Content-Length");
    return length != NULL && strtoull(length, NULL, 10) > max_body;
}

static enum MHD_Result on_request(void *cls, struct MHD_Connection *connection, const char *url,
                                  const char *method, const char *version, const char *data,
                                  size_t *data_size, void **context)
{
    (void)cls; (void)url; (void)version;
    struct exchange *exchange = *context;
    if (exchange == NULL) return MHD_NO;
    if (!exchange->started) {
        exchange->started = true;
        exchange->method = method;
        if (!declares_too_much(connection)) return MHD_YES;
        exchange->too_large = true; /* se rechaza sin recibir el cuerpo */
        return dispatch(exchange);
    }
    if (*data_size > 0) {
        enum MHD_Result result = append_body(exchange, data, *data_size);
        *data_size = 0;
        return result;
    }
    if (exchange->response != NULL) return MHD_YES;
    return dispatch(exchange);
}

/* ---- Procesos: el maestro abre el puerto y mantiene vivos a los workers ---- */

void tendroforge_trap_signals(void)
{
    struct sigaction action = {.sa_handler = on_signal};
    sigemptyset(&action.sa_mask);
    sigaction(SIGTERM, &action, NULL);
    sigaction(SIGINT, &action, NULL);
    signal(SIGPIPE, SIG_IGN);
}

/* Abre el socket que comparten los workers: el kernel reparte las conexiones entre los que
 * esperan, y si uno muere las que están en cola no se pierden. Devuelve el descriptor, o -errno. */
int tendroforge_listen(const char *host, int port)
{
    struct sockaddr_in ipv4 = {.sin_family = AF_INET, .sin_port = htons((uint16_t)port)};
    struct sockaddr_in6 ipv6 = {.sin6_family = AF_INET6, .sin6_port = htons((uint16_t)port)};
    const struct sockaddr *address;
    socklen_t length;
    int on = 1, off = 0;

    if (inet_pton(AF_INET, host, &ipv4.sin_addr) == 1) {
        address = (const struct sockaddr *)&ipv4;
        length = sizeof ipv4;
    } else if (inet_pton(AF_INET6, host, &ipv6.sin6_addr) == 1) {
        address = (const struct sockaddr *)&ipv6;
        length = sizeof ipv6;
    } else {
        return -EINVAL;
    }

    int listener = socket(address->sa_family, SOCK_STREAM, 0);
    if (listener < 0) return -errno;
    setsockopt(listener, SOL_SOCKET, SO_REUSEADDR, &on, sizeof on);
    if (address->sa_family == AF_INET6) {
        setsockopt(listener, IPPROTO_IPV6, IPV6_V6ONLY, &off, sizeof off); /* "::" atiende también IPv4 */
    }
    /* No bloqueante: varios workers despiertan con la misma conexión y solo uno la acepta. */
    if (fcntl(listener, F_SETFL, fcntl(listener, F_GETFL) | O_NONBLOCK) != 0 ||
        bind(listener, address, length) != 0 || listen(listener, SOMAXCONN) != 0) {
        int code = errno;
        close(listener);
        return -code;
    }
    return listener;
}

/* Devuelve 0 en el worker, su pid en el maestro, o -errno. */
int tendroforge_spawn_worker(void)
{
    pid_t parent = getpid();
    pid_t pid = fork();
    if (pid < 0) return -errno;
#ifdef __linux__
    if (pid == 0) {
        /* Si el maestro muere de golpe, el worker se apaga en vez de quedar huérfano. */
        prctl(PR_SET_PDEATHSIG, SIGTERM);
        if (getppid() != parent) stop_requested = 1;
    }
#else
    (void)parent;
#endif
    return (int)pid;
}

/* Recoge un worker terminado sin esperar. Devuelve su pid, o 0 si no hay ninguno; en `status`
 * deja el código de salida, o 128 + la señal que lo mató, como hace la shell. */
int tendroforge_reap_worker(int *status)
{
    int raw;
    pid_t pid = waitpid(-1, &raw, WNOHANG);
    if (pid <= 0) return 0;
    *status = WIFEXITED(raw) ? WEXITSTATUS(raw) : 128 + WTERMSIG(raw);
    return (int)pid;
}

void tendroforge_stop_worker(int pid, int force) { kill((pid_t)pid, force ? SIGKILL : SIGTERM); }

void tendroforge_close_socket(int socket) { close(socket); }

/* CPUs que este proceso puede usar. Respeta cpusets, pero no las cuotas de cgroups. */
int tendroforge_cpu_count(void)
{
#ifdef __linux__
    cpu_set_t set;
    if (sched_getaffinity(0, sizeof set, &set) == 0) return CPU_COUNT(&set);
#endif
    long online = sysconf(_SC_NPROCESSORS_ONLN);
    return online > 0 ? (int)online : 1;
}

void tendroforge_sleep_ms(int milliseconds)
{
    struct timespec pause = {.tv_sec = milliseconds / 1000, .tv_nsec = (milliseconds % 1000) * 1000000L};
    nanosleep(&pause, NULL); /* una señal la corta antes: así el maestro reacciona al instante */
}

int tendroforge_process_id(void) { return (int)getpid(); }

/* ---- Servidor HTTP de cada worker ---- */

/* Devuelve 0, o un errno. */
int tendroforge_server_start(int listener, int max_body_bytes, int max_connections, int idle_timeout_s)
{
    max_body = (size_t)max_body_bytes;
    errno = 0;
    server = MHD_start_daemon(TENDROFORGE_POLL_MODE, 0, NULL, NULL, on_request, NULL,
                              MHD_OPTION_LISTEN_SOCKET, (MHD_socket)listener,
                              MHD_OPTION_CONNECTION_LIMIT, (unsigned int)max_connections,
                              MHD_OPTION_CONNECTION_TIMEOUT, (unsigned int)idle_timeout_s,
                              MHD_OPTION_URI_LOG_CALLBACK, on_target, NULL,
                              MHD_OPTION_UNESCAPE_CALLBACK, keep_escaped, NULL,
                              MHD_OPTION_NOTIFY_COMPLETED, on_completed, NULL,
                              MHD_OPTION_END);
    if (server != NULL) return 0;
    return errno != 0 ? errno : EIO;
}

/* Espera y atiende actividad durante `timeout_ms` como máximo. Devuelve 0 si el servidor falló. */
int tendroforge_server_poll(int timeout_ms) { return MHD_run_wait(server, timeout_ms) == MHD_YES; }

int tendroforge_server_stop_requested(void) { return stop_requested; }

int tendroforge_server_in_flight(void) { return in_flight; }

/* Deja de aceptar conexiones; las abiertas siguen atendiéndose con tendroforge_server_poll.
 * Cierra solo la copia de este worker: el puerto se cierra cuando todos cerraron la suya. */
void tendroforge_server_close_listener(void)
{
    MHD_socket listener = MHD_quiesce_daemon(server);
    if (listener != MHD_INVALID_SOCKET) close(listener);
}

void tendroforge_server_stop(void) { MHD_stop_daemon(server); server = NULL; }

/* ---- Lectura de la petición ---- */

const char *tendroforge_request_method(const struct exchange *exchange) { return exchange->method; }
const char *tendroforge_request_target(const struct exchange *exchange) { return exchange->target; }
const char *tendroforge_request_body(const struct exchange *exchange) { return exchange->body; }
int tendroforge_request_body_length(const struct exchange *exchange) { return (int)exchange->body_length; }
int tendroforge_request_too_large(const struct exchange *exchange) { return exchange->too_large; }
int tendroforge_request_header_count(const struct exchange *exchange) { return exchange->header_count; }
const char *tendroforge_request_client_ip(const struct exchange *exchange) { return exchange->client_ip; }
const char *tendroforge_request_header_name(const struct exchange *exchange, int i) { return exchange->headers[i].name; }
const char *tendroforge_request_header_value(const struct exchange *exchange, int i) { return exchange->headers[i].value; }

/* ---- Envío de la respuesta: open, header*, send. Devuelven 1 si todo fue bien. ---- */

int tendroforge_reply_open(struct exchange *exchange, const char *body, int length)
{
    if (exchange->response != NULL) MHD_destroy_response(exchange->response);
    exchange->response = MHD_create_response_from_buffer((size_t)length, (void *)body,
                                                         MHD_RESPMEM_MUST_COPY);
    return exchange->response != NULL;
}

/* MHD rechaza nombres o valores con saltos de línea, lo que impide inyectar cabeceras. */
int tendroforge_reply_header(struct exchange *exchange, const char *name, const char *value)
{
    return MHD_add_response_header(exchange->response, name, value) == MHD_YES;
}

int tendroforge_reply_send(struct exchange *exchange, int status)
{
    if (stop_requested) MHD_add_response_header(exchange->response, "Connection", "close");
    return MHD_queue_response(exchange->connection, (unsigned int)status, exchange->response) == MHD_YES;
}

/* ---- Utilidades del sistema ---- */

/* Escribe "2026-01-31T12:00:00.000Z" (24 caracteres + nulo). */
void tendroforge_utc_now(char *text)
{
    struct timespec now;
    struct tm parts;
    char seconds[21];
    clock_gettime(CLOCK_REALTIME, &now);
    gmtime_r(&now.tv_sec, &parts);
    strftime(seconds, sizeof seconds, "%Y-%m-%dT%H:%M:%S", &parts);
    snprintf(text, 25, "%s.%03dZ", seconds, (int)(now.tv_nsec / 1000000));
}

/* Rellena `bytes` con aleatoriedad del sistema. Devuelve 1 si lo logró. */
int tendroforge_random_bytes(unsigned char *bytes, int length)
{
    return getentropy(bytes, (size_t)length) == 0;
}
