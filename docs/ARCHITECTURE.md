# Arquitectura

## Mapa

| Ruta | Responsabilidad |
|---|---|
| `src/core/` | Errores, texto, JSON, configuración y logs. No conoce HTTP |
| `src/http/` | Petición, respuesta, URLs, rutas, middleware, CORS y sondas. No conoce sockets |
| `src/server/` | Servidor embebido y procesos. `tendroforge_shim.c` es la frontera con libmicrohttpd y POSIX |
| `src/data/` | PostgreSQL y query builder. `tendroforge_pg.c` es la frontera con libpq |
| `src/auth/` | Usuarios, sesiones, permisos y OIDC. Fronteras en C: `tendroforge_crypto.c` (libargon2, OpenSSL) y `tendroforge_fetch.c` (libcurl) |
| `src/tendroforge.f90` | API pública: lo que una app obtiene con `use tendroforge` |
| `examples/hola/` | Monolito modular de ejemplo; será la plantilla de `new app` |
| `test/`, `scripts/` | Pruebas unitarias, de punta a punta y `check.sh` |
| `tools/forge/` | CLI `forge`: `transpile` convierte `.f90f` en `.f90`. Paquete fpm aparte, sin dependencias |
| `deploy/` | Kubernetes y ECS |

Dependencias: `server -> http -> core` y `data -> http -> core`, nunca al revés; `data` solo toca `http`
para registrar su middleware y su sonda. Las apps solo usan `tendroforge`, salvo el dominio,
que solo usa `tendroforge_error`.

## Procesos

```
maestro  abre el puerto, lanza N workers, reemplaza a los que mueren, reenvía SIGTERM
  ├─ worker 1  libmicrohttpd + la app, un hilo
  └─ worker N
```

Los workers comparten el socket de escucha: el kernel entrega cada conexión a uno que esté libre. Un
worker que muere antes de 1 s espera 1 s antes de volver, para no entrar en un bucle de `fork`. En
Linux, si el maestro muere de golpe los workers reciben SIGTERM (`PR_SET_PDEATHSIG`). Al apagar, el
maestro cierra su copia del socket, pide a cada worker que termine y lo mata si no lo hace dentro de
`SHUTDOWN_GRACE_S` + 5 s.

## Base de datos

- Una conexión por worker, abierta en la primera consulta: nunca en el maestro, porque tras el `fork`
  la compartirían varios procesos. Al conectar se fija `statement_timeout`.
- Resultados copiados a Fortran y `PQclear` en el acto: ningún puntero de libpq sale del módulo.
- Si la conexión se corta, la consulta en curso falla con `db.unavailable` y la siguiente reconecta. No
  se reintenta sola: la sentencia pudo haberse aplicado antes del corte.
- Los parámetros se arman con `sql_params_t` y no con `[...]`: gfortran 13 y 14 pierden memoria con
  los constructores de arreglos de tipos con componentes allocatable. Medido con valgrind; afecta a
  todo el código del framework, no solo a la base.

## JSON

`tendroforge_json` es un parser de descenso recursivo con la profundidad limitada a 64, para que la
recursión no se pueda desbordar con entrada hostil. El árbol se guarda en arreglos de enteros (tipo,
primer hijo, hermano siguiente) y en un único texto con las cadenas ya decodificadas, que nunca ocupa
más que el JSON original. Las claves duplicadas se detectan al cerrar cada objeto ordenando sus claves
(merge sort, n log n): compararlas todas contra todas sería cuadrático, y 1 MB alcanza para unas 170 mil
claves. El acceso es con JSON Pointer.

## Sesiones

`use_sessions` registra un middleware que, en cada petición, busca la sesión por el SHA-256 del token
de la cookie con una sola consulta (sesión vigente, usuario habilitado y permisos de sus roles) y fija
`request%user_id`, `request%csrf_token` y `request%permissions`. `last_seen_at` se actualiza como mucho
una vez por minuto, para no escribir en cada petición. Después aplica CSRF y `Origin` a los métodos que
escriben. Cada ruta puede declarar `permission=`; el router lo comprueba después del middleware y antes
del handler (401 sin sesión, 403 sin permiso). Sin `use_sessions` nadie tiene sesión, así que una ruta
protegida falla cerrada. `request%client_ip` sale del socket, o de `FORWARDED_IP_HEADER` si hay un proxy de confianza.

## OIDC

`tendroforge_oidc` registra dos rutas por proveedor. El login guarda en `tf_oidc_states` el SHA-256 del
`state`, el `nonce`, el `code_verifier` de PKCE y el `return_to`, y redirige. El retorno consume el
`state` con un `DELETE ... RETURNING` (un solo uso), canjea el código en el token endpoint con libcurl
(solo https, salvo localhost para pruebas; sin seguir redirecciones; 10 s y 1 MB como máximo), valida los
claims del ID token y abre la sesión con `start_session`, la misma que usa el login con contraseña. El
discovery se hace una vez por worker, la primera vez que se necesita.

## Migraciones

`run_migrations` vive en un submódulo de `tendroforge_database` (`tendroforge_migrations.f90`): así
`use_database` puede llamarla sin dependencia circular. El maestro conecta, toma un advisory lock,
aplica lo pendiente y cierra la conexión antes del `fork`, para que ningún worker la herede. El
SHA-256 de cada archivo lo calcula PostgreSQL. Los scripts se envían con `PQexec` (protocolo simple),
que admite varias sentencias por archivo; nunca llevan parámetros.

Hay dos fuentes con el mismo motor: las migraciones del framework (`tendroforge_schema`, SQL embebido
en el binario, registradas en `tendroforge_framework_migrations`) y las de la app (archivos, registradas
en `tendroforge_migrations`). Primero van las del framework, porque la app puede referenciar sus tablas.
Las tablas del framework llevan el prefijo `tf_`.

El submódulo solo usa la API pública del módulo: gfortran da enlace interno a los procedimientos
privados de un módulo, y un submódulo no puede enlazar con ellos.

## Query builder

`tendroforge_query` arma SQL con objetos: una tabla extiende `table_t` con sus columnas como componentes,
y los operadores sobrecargados (`p%precio > minimo`) producen condiciones que llevan su propio fragmento
SQL y sus valores. Cada valor queda como marca hasta el final, cuando se numeran `$1`, `$2`... en orden
de aparición, que es el orden de los parámetros. Así una condición compuesta conserva la numeración.
`forge transpile` traduce la sintaxis `p => ...` de los `.f90f` a estas llamadas. Solo reescribe las
sentencias `x = from(...)...`; el resto del archivo pasa intacto. Dentro de una lambda, `p%columna` pasa
a ser `tabla%columna`, y usar el parámetro para otra cosa es un error. El `.f90` generado se commitea y
la CI comprueba que esté al día.

## Una petición

1. libmicrohttpd recibe en un worker; el shim acumula el cuerpo hasta `MAX_BODY_BYTES`.
2. `tendroforge_dispatch` crea `request_t` y le asigna un id (propio, o el de `X-Request-Id` si es seguro).
3. `app%handle` valida la URL, recorre el middleware y llama al handler de la ruta.
4. Se envía la respuesta y se escribe una línea JSON en stdout, sin query string.

## Un módulo de negocio

```
src/greetings/
  greetings_domain.f90   reglas; sin HTTP ni base de datos
  greetings_http.f90     traduce HTTP <-> dominio; publica register_greetings(app)
```

`app/main.f90` es el único que conoce todos los módulos. Un módulo no importa el interior de otro.

## Decisiones

- **Shim en C.** `MHD_start_daemon` es variádica y no se puede llamar desde Fortran de forma portable.
- **Prefork, un hilo por proceso.** Evita problemas de concurrencia en el runtime de Fortran y aísla
  los fallos: un worker que cae no se lleva las peticiones de los demás. Cuesta un proceso, ~1 MB y,
  desde la etapa 2, una conexión a PostgreSQL por worker.
- **Errores como valores.** `error_t` asignado significa fallo. Los errores de programación (rutas
  duplicadas, índices fuera de rango) abortan el proceso.
- **Comprobación de arreglos en producción.** Se prefiere reiniciar a leer memoria ajena.
- **Imagen Ubuntu 24.04.** Misma versión de compilador y librerías que la CI.
- **Sin criptografía escrita a mano.** Argon2id lo calcula libargon2, y SHA-256 y la comparación en
  tiempo constante, OpenSSL. El framework solo arma las llamadas y codifica en base64url.
- **OIDC propio en vez de liboauth2.** Authorization Code con PKCE son unas 400 líneas sobre libcurl y
  nuestro parser JSON; liboauth2 traía cjose, jansson y un diseño pensado para módulos de servidores web.
  El ID token no se verifica por firma porque llega directo del token endpoint por TLS verificado, como
  admite OIDC Core 3.1.3.7.
- **Secretos cifrados en la base.** AES-256-GCM (OpenSSL) con una clave maestra (`APP_SECRET_KEY`) que
  nunca toca la base, nonce aleatorio por cifrado y el contexto como AAD (`oidc:<nombre>`), para que un
  secreto copiado a otra fila no se descifre. El formato lleva versión (`v1:`) para poder rotar la clave.
- **Valgrind en la CI.** gfortran 13 y 14 pierden memoria con constructores de arreglos de tipos con
  componentes allocatable; las pruebas corren bajo valgrind para que cualquier fuga, conocida o de un
  compilador nuevo, rompa la CI y no llegue a producción.
- **Lambdas transpiladas, no interpretadas.** Un intérprete en runtime leería la lambda como texto y
  volvería a abrir la puerta a concatenar input. `forge transpile` la convierte en Fortran antes de
  compilar: los valores capturados son variables que el compilador comprueba.
- **Generados commiteados.** Los `.f90` que salen de un `.f90f` van al repo, para que fpm, el editor y
  Docker no dependan de la CLI. La CI falla si alguno quedó desfasado.

## Límites conocidos

- Un handler lento ocupa a su worker: con N workers, N peticiones lentas a la vez bloquean el resto,
  incluidas las sondas. Las consultas tienen tiempo máximo; el código Fortran del handler, no.
- Los logs de varios procesos comparten stdout. Una línea de más de 4 KiB podría mezclarse con otra.
- JSON: se lee a un árbol completo (no en streaming); el tamaño lo acota `MAX_BODY_BYTES`. Para
  escribir, `json_string` y concatenación.
- Sin archivos estáticos, compresión ni subida de archivos.
- La política CORS es una por proceso: el middleware no recibe contexto. Basta mientras cada proceso
  sirva una sola app.
- `POST /` del ejemplo no tiene protección CSRF; llega con auth y sesiones.
- Query builder: una tabla por consulta (sin JOIN) y hasta 16 columnas en `select`. Para más, SQL con
  `db_query` y `sql_params_t`.
- En un `.f90f`, `from` está reservado: `a = from(b)` siempre se traduce como consulta.

## Etapas

1. **Hecha:** base, HTTP y contenedor.
2. **Hecha:** prefork, PostgreSQL (consultas parametrizadas, transacciones, timeouts), migraciones al
   arrancar, query builder, `forge transpile` y lectura de JSON.
3. **Hecha:** usuarios (Argon2id), sesiones en PostgreSQL, CSRF, permisos en las rutas, roles y login
   con OIDC.
4. Un CRUD completo a mano, como referencia para el generador.
5. Generador: `new app` y `scaffold <tabla>` a partir del catálogo de PostgreSQL. Incluye contratos
   protobuf: de cada entidad sale un `.proto`, y de él los tipos Fortran con codificación binaria y
   proto3-JSON, servidos como Connect unario sobre HTTP/1.1. gRPC queda fuera porque exige HTTP/2, y
   libmicrohttpd no lo tiene.
   - Requisito: al cambiar una entidad de dominio, un comando regenera su `.proto` y el código
     derivado, y la CI falla si alguno quedó desfasado. Es trabajo de build, no un middleware: cambiar
     el contrato en caliente rompería a los clientes sin aviso.
   - Compatibilidad: los cambios que rompen el wire format (renumerar o reutilizar campos) se detectan
     antes de integrar, por ejemplo con `buf breaking`.
