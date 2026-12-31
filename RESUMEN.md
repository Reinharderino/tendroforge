# Resumen del proyecto

Estado al 31-12-2026.

## Objetivo

Un framework web en Fortran, con una experiencia parecida a la de .NET, para generar **monolitos
modulares** que se despliegan como contenedor en Kubernetes o ECS. Debe incluir:

- Sistema base con usuarios, roles, permisos y sesiones, con login local y OAuth.
- Scaffolding desde la base de datos: leer las tablas y generar entidades de dominio, API, frontend y tests.

## Estado

| Etapa | Estado |
|---|---|
| 1. Base, servidor HTTP y contenedor | Hecha |
| 2. PostgreSQL: consultas parametrizadas, transacciones, migraciones, varios procesos | Hecha |
| 3. Sistema base: usuarios, roles, permisos, sesiones, CSRF, OAuth | Hecha |
| 4. Administración del sistema base (usuarios, roles, permisos, vencimientos, auditoría, clientes de API, OIDC) | Hecha: catálogo, vencimientos, auditoría, clientes de API, proveedores OIDC en la base, documentación de la API (`/_tf/api`) y panel `/admin` |
| 5. Generador desde la base | En curso. Hecho: `forge schema`, `forge build` con bloques `entity` (API JSON y páginas HTML), handlers, JSON, base de datos y contratos en `.f90f`, y glosario. Hecho también: `forge new app`, `forge dev`, `host_t`, `modules` y un `.proto` por `entity` con números de campo estables. Hecho también: el servidor Connect (`List`, `Get`, `Create`, `Update` y `Delete`, binario y proto3-JSON) |

## Qué funciona hoy

- Rutas con parámetros, middleware, formularios y errores en `application/problem+json`.
- `OPTIONS` automático: 204 con `Allow` por ruta, y `OPTIONS *` para el servidor. Pasa por el middleware.
- CORS opcional para frontends en otro origen (React, Vue...): orígenes exactos, credenciales y
  preflight, configurado con `CORS_*`.
- Configuración por variables de entorno (`PORT`, `WORKERS`, `CORS_*`...), logs JSON y sondas de salud.
- Apagado ordenado al recibir SIGTERM.
- Varios procesos (prefork): un worker lento o caído no detiene a los demás, y el maestro lo reemplaza.
- PostgreSQL: consultas parametrizadas, transacciones, `statement_timeout`, reconexión y `/health/ready`
  que comprueba la base.
- Migraciones SQL versionadas, aplicadas al arrancar con advisory lock: dos réplicas no migran a la
  vez, una migración rota o editada impide arrancar y nada queda a medias.
- Query builder con operadores (`p%precio > minimo .and. p%nombre == busqueda`): los valores son
  parámetros por construcción.
- Consultas con lambdas en archivos `.f90f` (`from(t)%where(p => p%precio > x)%take(20)`), que
  `forge build` convierte en llamadas al builder. La CI comprueba que los generados estén al día.
- Handlers cortos: `handler`, `try call` y `pedido = request%json()` sobre tipos `type, json`, y objetos al
  vuelo con `response%json(id=1, nombre=n)`; un error responde solo y termina el
  handler.
- Lo mismo para la base (`productos = db%query(sql, a, b)`, `db%one`, `db%value`, `db%run`), los formularios (`request%form()`) y los
  parámetros con tipo (`request%int('id')`).
- Contratos que se comprueban al traducir, como en TypeScript: `type, interface`, `implements(a_t, b_t)`, `sealed` en tipos y
  procedimientos, y `match`, que exige cubrir todos los casos.
- CRUD desde la base: un bloque `entity` de unas 15 líneas en un `.f90f` genera la API JSON de una tabla
  (permisos, filtros, búsqueda, páginas, validación, auditoría) y, con `pages`, su interfaz HTML sin JavaScript, con reglas propias en un submódulo aparte.
- Lectura de JSON estricta (RFC 8259) con JSON Pointer: rechaza claves duplicadas, UTF-8 inválido y
  anidamiento de más de 64 niveles. `request%read_json` exige `application/json`.
- Usuarios con Argon2id, login con límite de intentos y tiempos iguales, sesiones en PostgreSQL
  (cookie `__Host-`, solo el hash en la base, rotación en cada login) y CSRF con token y `Origin`.
- Permisos declarados en la ruta (`permission='productos.ver'`, 401/403 antes del handler) y roles.
- Login con OIDC (Google, Microsoft Entra, Keycloak...): Authorization Code con PKCE, `state` de un solo
  uso y `nonce`; vincula por email solo si el proveedor lo verificó.
- App de ejemplo en `examples/hola`, con un módulo separado en dominio y HTTP; responde HTML, formularios
  y JSON (`POST /api/hello`).

## Qué se comprobó

- 887 comprobaciones del framework, 579 de `forge` (344 son del glosario y la wiki), las pruebas del catálogo y del saludo de ejemplo y
  las de punta a punta: todas pasan. Las unitarias y las del ejemplo, bajo valgrind.
- Sin fugas de memoria ni errores con valgrind en 160 peticiones, siguiendo al maestro y a 2 workers
  con la base activa.
- Unas 32.000 peticiones por segundo con un "hola mundo" en el entorno de desarrollo, no en srv1
  (también antes del cambio de nombre).
- El contenedor corre sin root, con disco de solo lectura y sin privilegios.
- La CI de GitHub Actions pasa en `main`: PostgreSQL 16 como servicio, pruebas bajo valgrind (falla
  ante cualquier fuga), `forge build --check`, e2e y construcción de la imagen.
- En srv1 (https://forge.tendrolapio.cl, 1 CPU, 2 workers, corre `main` sin base de datos): reemplaza un worker matado con `kill -9`
  sin cortar el servicio, `docker stop` termina en 0,4 s con código 0 y el contenedor usa 1,4 MiB.

## Qué falta comprobar

- Despliegue real en Kubernetes y ECS, y arquitectura ARM.

## Decisiones tomadas

| Tema | Decisión |
|---|---|
| Nombre | TendroForge, de Tendrolapio (dominio propio tendrolapio.cl) |
| Servidor | Embebido, con libmicrohttpd; el TLS lo termina el balanceador |
| Primera base de datos | PostgreSQL |
| Despliegue | Una imagen por monolito, para Kubernetes o ECS |
| Concurrencia | Prefork: un maestro y N workers de un hilo |
| Trabajos en segundo plano | Cola en PostgreSQL (`tf_jobs`, `SKIP LOCKED`), procesos dedicados supervisados por el maestro, al menos una vez, reintentos con backoff exponencial, `dead` visible en `/admin/jobs`; sin broker externo |
| Migraciones | SQL versionado, aplicado al arrancar con un advisory lock |
| JSON | Parser propio, estricto y con límites; acceso con JSON Pointer |
| Contraseñas | Argon2id (libargon2) con los parámetros de OWASP |
| Sesiones | En PostgreSQL, token opaco en cookie `__Host-`; la base guarda solo su SHA-256 |
| Permisos | RBAC; declarados en la ruta (`permission=`) |
| OAuth | OIDC propio (Authorization Code + PKCE) sobre libcurl, en vez de liboauth2 |
| Arranque | `host_t` configura los servicios por fase (`service_t`: `phase` + `configure`), no por el orden del `main`; `modules` en un `.f90f` hace que `forge build` escriba `wire_modules(host)` con cada `register_x(app)` y cada servicio de `src/` |
| Carpetas | Por rol: `core`, `http` (sin sockets), `server`, `data`, `crud` (lo que usa el código generado), `services` (cors, sondas, assets, docs), `auth`, `admin`, `host` |
| Variables de entorno | Sin prefijo (`PORT`, `WORKERS`, `DATABASE_URL`...); `BIND_ADDRESS` en vez de `HOST` |
| Parámetros SQL | Builder `sql_params_t`, no arreglos `[...]`: gfortran pierde memoria con ellos |
| Consultas | Query builder con operadores; lambdas `p => ...` en `.f90f` traducidas al compilar, no interpretadas en runtime, para no volver a meter texto |
| CLI `forge` | En Fortran, en `tools/forge`; los `.f90` generados se commitean y la CI comprueba que estén al día |
| Fuente de verdad | La base: migraciones SQL, leídas a un `schema.snapshot` commiteado |
| Glosario | [docs/GLOSARIO.md](docs/GLOSARIO.md) define el lenguaje; las pruebas exigen que esté completo y que sus ejemplos se traduzcan |
| Contratos | Como TypeScript: `forge` los comprueba mirando todo el proyecto y no dejan rastro en ejecución. `sealed` cierra a su módulo; un tipo cumple varias interfaces, y la primera es su padre |
| Fuzz | Entradas generadas y mutadas contra JSON, percent-encoding, formularios, cookies, base64url y el transpilador; corta y fija en `check.sh`, larga con ASAN/UBSAN (`scripts/fuzz.sh`, workflow nocturno). NaN e infinito: la entrada los rechaza, la salida escribe `null` |
| Wiki | Se edita en `docs/wiki` y `.github/workflows/wiki.yml` la publica en GitHub al subir a `main`; las pruebas traducen sus ejemplos |
| Generación | `.f90f` = Fortran con extensiones, transpilado al compilar; lo generado no se edita y se extiende con submódulos |
| Protobuf | `forge build` escribe un `.proto` por `entity` desde el snapshot, con números de campo estables guardados en él (`field N`, y `reserved` para lo borrado); el servidor los sirve como Connect unario sobre HTTP/1.1 (binario y proto3-JSON), con las escrituras traducidas a un cuerpo REST para compartir validación, ganchos y auditoría |
| Lenguaje | Todo Fortran: framework, `forge` y pruebas. Solo C de frontera en shims mínimos; sin JS ni Python |
| Documentación de la API | Generada por el framework (`/_tf/api`), sin OpenAPI ni herramientas externas |
| Licencia | MIT; las fuentes de `assets/`, OFL |
| Landing | La sirve el binario del ejemplo (`examples/hola/src/landing`), sin JavaScript: la red de hifas es un SVG que Fortran escribe al arrancar y crece con CSS, el estado se calcula en cada petición y la demo es un formulario. nginx solo hace de proxy |

El frontend generado es HTML del servidor sin JavaScript, como `/admin`. La propuesta inicial de
sumar htmx sigue sin validar: hoy no se usa.

## Límite principal

Cada worker HTTP atiende una petición a la vez: con N workers, N peticiones lentas bloquean el resto. Las
consultas a PostgreSQL tienen tiempo máximo (`DATABASE_STATEMENT_TIMEOUT_MS`); el código del handler,
no. Lo lento va a un trabajo en segundo plano (cola en PostgreSQL, procesos aparte): ver el README.

gfortran 13 y 14 pierden memoria con constructores de arreglos (`[a, b]`) de tipos con componentes
allocatable. El framework los evita y valgrind en la CI detecta cualquier fuga nueva; el código de las
apps también debe evitarlos.

## Dónde seguir

- [README.md](README.md): cómo ejecutarlo, configurarlo y desplegarlo.
- [docs/wiki](docs/wiki/Home.md): guías paso a paso; empieza por [Primeros pasos](docs/wiki/Primeros-pasos.md).
- [docs/GLOSARIO.md](docs/GLOSARIO.md): cada palabra del lenguaje `.f90f`, con ejemplos.
- [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md): estructura del código, razones técnicas y límites.
