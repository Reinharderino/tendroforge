/*
 * Frontera entre libpq y Fortran.
 *
 * Fortran no maneja bien arreglos de punteros a cadenas, que es lo que piden PQconnectdbParams y
 * PQexecParams; aquí se arman. El resto de la API de libpq se llama directamente desde Fortran.
 */
/* Debian y Ubuntu lo instalan en postgresql/; Arch, Fedora y Alpine, en la raíz. */
#if __has_include(<libpq-fe.h>)
#include <libpq-fe.h>
#else
#include <postgresql/libpq-fe.h>
#endif
#include <stdio.h>
#include <stdlib.h>

/* libpq escribe los NOTICE del servidor ("ya existe, se omite") como texto en stderr. Romperían los logs
 * JSON, y no le dicen nada a quien opera el servicio: se descartan. Los errores llegan por otra vía. */
static void ignore_notice(void *context, const char *message) { (void)context; (void)message; }

/* Las claves que se dan antes de `dbname` son valores por defecto: la URL puede cambiarlas. */
PGconn *tendroforge_pg_connect(const char *url, int connect_timeout_s)
{
    char timeout[12];
    snprintf(timeout, sizeof timeout, "%d", connect_timeout_s);
    const char *keys[] = {"application_name", "connect_timeout", "dbname", NULL};
    const char *values[] = {"tendroforge", timeout, url, NULL};
    PGconn *connection = PQconnectdbParams(keys, values, 1);
    if (connection != NULL) PQsetNoticeProcessor(connection, ignore_notice, NULL);
    return connection;
}

int tendroforge_pg_is_ok(const PGconn *connection) { return PQstatus(connection) == CONNECTION_OK; }

/* Parámetros en formato texto: `values` los trae seguidos, cada uno terminado en nulo, y `offsets`
 * dice dónde empieza cada uno. Un `nulls[i]` distinto de cero envía NULL. */
PGresult *tendroforge_pg_exec(PGconn *connection, const char *sql, int count, const char *values,
                              const int *offsets, const int *nulls)
{
    const char **params = NULL;
    if (count > 0) {
        params = malloc((size_t)count * sizeof *params);
        if (params == NULL) return NULL;
        for (int i = 0; i < count; i++) params[i] = nulls[i] ? NULL : values + offsets[i];
    }
    PGresult *result = PQexecParams(connection, sql, count, NULL, params, NULL, NULL, 0);
    free(params);
    return result;
}

int tendroforge_pg_succeeded(const PGresult *result)
{
    ExecStatusType status = PQresultStatus(result);
    return status == PGRES_COMMAND_OK || status == PGRES_TUPLES_OK;
}

/* SQLSTATE de cinco caracteres, o "" si el error no vino del servidor (conexión caída, por ejemplo). */
const char *tendroforge_pg_sqlstate(const PGresult *result)
{
    const char *state = result != NULL ? PQresultErrorField(result, PG_DIAG_SQLSTATE) : NULL;
    return state != NULL ? state : "";
}

/* 0: sin transacción; 1: dentro de una; 2: dentro de una que falló y solo admite ROLLBACK. */
int tendroforge_pg_transaction_state(const PGconn *connection)
{
    switch (PQtransactionStatus(connection)) {
    case PQTRANS_IDLE:
    case PQTRANS_UNKNOWN: /* conexión rota: no queda transacción que revertir */
        return 0;
    case PQTRANS_INERROR: return 2;
    default: return 1;
    }
}
