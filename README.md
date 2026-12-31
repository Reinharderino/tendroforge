# TendroForge

Framework web para construir monolitos modulares en Fortran y desplegarlos como un contenedor.

Demo en vivo y estado del proyecto: <https://forge.tendrolapio.cl>.

```fortran
program main
  use tendroforge
  implicit none
  type(host_t), target :: host

  call host%defaults()  ! configuración, base, sesiones, sondas, panel... según las variables de entorno
  call host%app%get('/hola/{nombre}', saludar)
  call host%run()
contains
  subroutine saludar(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call response%json('{"mensaje":'//json_string('Hola, '//request%param('nombre'))//'}')
  end subroutine saludar
end program main
```

Para hacer tu primera app paso a paso: [Primeros pasos](docs/wiki/Primeros-pasos.md).

Para una app nueva desde cero: compila `forge` una vez (`cd tools/forge && fpm install`) y, en el directorio donde quieras la app, `forge new app tienda --path <ruta a tendroforge>` (sin `--path` usa la dependencia de GitHub). Crea `tienda/` con el host, una ruta y su prueba; sigue con `cd tienda && forge build . && fpm test`. Los comandos están en el [glosario](docs/GLOSARIO.md#comandos).

Mientras trabajas, `forge dev` (desde el directorio de la app, o `forge dev <ruta>`) traduce, compila y reinicia la app cada vez que guardas un archivo; si el cambio no compila, sigue sirviendo la versión anterior y muestra el error. Vigila `.f90f`, `.f90`, `.sql`, `.toml` y `schema.snapshot`; una tabla nueva sigue necesitando `forge schema`.


## Arranque

`host_t` es la raíz de composición de la app, como `WebApplication.CreateBuilder()` en .NET:

```fortran
program main
  use tendroforge, only: host_t
  use app_modules, only: wire_modules
  implicit none
  type(host_t), target :: host

  call host%defaults()      ! los servicios del framework, según las variables de entorno
  call wire_modules(host)   ! los de tu app: lo escribe forge build
  call host%run()           ! configura por fase, sirve hasta SIGTERM; si algo falla, lo registra y sale con 1
end program main
```

**Servicios del framework.** `host%defaults()` agrega CORS, base de datos y migraciones, sesiones, OIDC, clientes de API,
assets, sondas, panel `/admin`, documentación `/_tf/api` y la sincronización de permisos. Cada uno actúa solo si su
variable de entorno lo pide (sin `DATABASE_URL` no hay base, sin `CORS_ORIGINS` no hay CORS), y todos corren **por fase**,
no por el orden del `main`: CORS primero, la base antes del `fork`, la documentación y los permisos al final, cuando ya
están todas las rutas. La tabla de fases está en [Arquitectura](docs/ARCHITECTURE.md#arranque).

**Los módulos de tu app.** Un archivo `src/app.f90f` con una línea, `modules app_modules`, hace que `forge build` escriba
`wire_modules(host)`: registra cada `register_x(app)` de `src/` (incluido el de cada `entity`) y agrega cada servicio
propio. Un módulo nuevo no obliga a tocar el `main`, y si olvidas el `modules`, la CI avisa por el generado desfasado.

**Un servicio propio** extiende `service_t`, declara su fase e implementa `configure`; `forge build` lo encuentra si está
bajo `src/`, y si viene de otro paquete se agrega a mano con `host%use(mi_servicio_t())`:

```fortran
type, extends(service_t) :: metricas_t
contains
  procedure :: phase => metricas_phase           ! p. ej. PHASE_ROUTES
  procedure :: configure => metricas_configure   ! registra rutas o middleware en `app`
end type metricas_t
```

Las secciones siguientes nombran `use_sessions`, `use_database`, `use_cors`... Son las funciones que el host llama por ti;
úsalas directamente solo si prefieres componer el arranque a mano (por ejemplo, un programa auxiliar sin `host_t`).

## Probar

Con Docker, en cualquier sistema:

```sh
docker build -t hola .
docker run --rm -p 8080:8080 hola
```

Abre <http://localhost:8080> o <http://localhost:8080/api/hello/Ana>.

Sin Docker, en Ubuntu 24.04:

```sh
sudo apt install gfortran libmicrohttpd-dev libpq-dev libargon2-dev libssl-dev libcurl4-openssl-dev valgrind curl
# fpm se compila desde su fuente Fortran única (lo mismo hacen el Dockerfile y la CI)
curl -fsSL -o /tmp/fpm.F90 https://github.com/fortran-lang/fpm/releases/download/v0.14.0/fpm-0.14.0.F90
gfortran -O1 -fopenmp /tmp/fpm.F90 -o /tmp/fpm && sudo install /tmp/fpm /usr/local/bin/fpm
cd examples/hola && fpm run
```

`scripts/check.sh` ejecuta todo lo que corre la CI: pruebas unitarias bajo valgrind, las del transpilador,
`forge schema --check`, `forge build --check` y las de punta a punta contra el binario real (`tools/e2e`, también en Fortran:
lanza el binario, le habla por HTTP y por sockets crudos, le manda señales y usa un proveedor OIDC falso
hecho con el propio framework). Necesita un PostgreSQL
desechable en `DATABASE_URL`; si falta, el script dice cómo levantarlo.

gfortran 13 y 14 pierden memoria con constructores de arreglos (`[a, b]`) de tipos con componentes
allocatable, como `string_t`. El framework los evita y el código de una app también debería hacerlo:
valgrind en `check.sh` lo detecta.

## Configuración

| Variable | Defecto | Uso |
|---|---|---|
| `BIND_ADDRESS` | `0.0.0.0` | Dirección IPv4 o IPv6. `127.0.0.1` para desarrollo local, `::` para IPv4 + IPv6 |
| `PORT` | `8080` | Puerto |
| `MAX_BODY_BYTES` | `1048576` | Cuerpo máximo; por encima responde 413 |
| `WORKERS` | CPUs disponibles | Procesos que atienden peticiones. Fíjalo en contenedores con cuota de CPU: la cuota no reduce las CPUs visibles |
| `MAX_CONNECTIONS` | `1000` | Conexiones simultáneas, por worker |
| `JOB_WORKERS` | auto | Procesos de trabajos en segundo plano. Sin valor: uno si hay base de datos y la app registró trabajos; `0` los apaga |
| `JOB_POLL_MS` | `1000` | Cada cuánto mira la cola un worker sin trabajo |
| `JOB_TIMEOUT_S` | `300` | Plazo de un trabajo: pasado, se da por perdido y otro worker lo retoma |
| `JOB_BACKOFF_S` | `10` | Espera antes del primer reintento; se duplica en cada intento, hasta una hora |
| `JOB_KEEP_DAYS` | `7` | Los trabajos terminados se borran pasado este tiempo |
| `IDLE_TIMEOUT_S` | `30` | Cierra conexiones sin actividad |
| `SHUTDOWN_GRACE_S` | `20` | Tiempo para terminar peticiones al recibir SIGTERM |
| `CORS_ORIGINS` | vacío (apagado) | Orígenes exactos separados por comas, como `https://app.example.com,http://localhost:5173`, o `*` |
| `CORS_CREDENTIALS` | `false` | `true` permite cookies y `Authorization` desde esos orígenes. No se combina con `*` |
| `CORS_HEADERS` | `Content-Type, Authorization, X-Request-Id` | Cabeceras que el frontend puede enviar |
| `CORS_MAX_AGE_S` | `600` | Segundos que el navegador recuerda un preflight |
| `DATABASE_URL` | vacío (sin base) | `postgresql://usuario@host:5432/base`. Las variables `PG*` de libpq completan lo que falte |
| `DATABASE_CONNECT_TIMEOUT_S` | `2` | Espera máxima al conectar; menor que el timeout de las sondas |
| `DATABASE_STATEMENT_TIMEOUT_MS` | `5000` | Corta las consultas más largas (`0`: sin límite) |
| `DATABASE_MIGRATE` | `true` | Aplica las migraciones pendientes al arrancar |
| `MIGRATIONS_DIR` | `migrations` | Directorio de las migraciones; en la imagen, `/app/migrations` |
| `SESSION_IDLE_TIMEOUT_S` | `3600` | Una sesión sin uso vence a la hora |
| `SESSION_MAX_AGE_S` | `43200` | Ninguna sesión dura más de 12 horas |
| `PUBLIC_URL` | vacío | URL pública de la app (`https://app.example.com`), para el retorno de OIDC |
| `OIDC_PROVIDERS` | vacío | Proveedores de login OIDC, como `google,entra` |
| `OIDC_<NOMBRE>_ISSUER`, `_CLIENT_ID`, `_CLIENT_SECRET` | | Por proveedor. El secreto, desde un Secret |
| `OIDC_SIGNUP` | `false` | `true` crea cuentas nuevas al entrar con OIDC; si no, solo entran cuentas existentes |
| `APP_SECRET_KEY` | vacío | 32 bytes en base64 (`openssl rand -base64 32`), desde un Secret. Cifra los secretos guardados en la base |
| `ASSETS_DIR` | `assets` | Fuentes y tema del framework, servidos en `/_tf/assets`; en la imagen, `/app/assets` |
| `ADMIN_EMAIL` | vacío | Al arrancar, esa cuenta recibe el rol `admin` (queda auditado) |
| `FORWARDED_IP_HEADER` | vacío | Detrás de un proxy, la cabecera con la IP real (`X-Real-IP`). El proxy debe sobrescribirla siempre |

Un valor inválido impide arrancar. Los nombres no llevan prefijo, igual que las variables estándar de
libpq (`PGHOST`, `PGPASSWORD`...). La contraseña conviene darla en `PGPASSWORD` desde un secreto, no
en la URL.

### Handlers y JSON

En un archivo `.f90f`:

```fortran
type, json :: item_t
  character(len=:), allocatable :: nombre
  integer :: cantidad = 1
end type item_t

type, json :: pedido_t
  character(len=:), allocatable :: cliente
  character(len=:), allocatable, optional :: nota     ! puede faltar
  type(item_t), allocatable :: items(:)
end type pedido_t

...

handler crear
  type(pedido_t) :: pedido

  pedido = request%json()             ! si viene mal, responde 415, 400 o 422 y termina
  try call guardar(pedido)            ! si falla, responde el error y termina
  call response%json(pedido, 201)
end handler crear
```

Para una respuesta corta no hace falta un tipo: los argumentos con nombre arman el objeto, y el último, sin nombre, es el estado.

```fortran
call response%json(id=pedido%id, estado='creado', cliente=json(nombre=n, activo=.true.), 201)
```

`forge build` escribe la conversión de cada campo y la revisión de cada error. Los mensajes dicen el lugar: `Falta el campo
"/items/1/nombre"`. También hay `json_parse(texto, pedido, error)` y `to_json(pedido)`. Todas las reglas están en el
[glosario](docs/GLOSARIO.md#json).

Un formulario HTML se lee igual: `cliente = request%form()`.

Para leer campos sueltos sin declarar un tipo, `request%read_json(doc)` con `type(json_t) :: doc`, y JSON Pointer (RFC 6901):

```fortran
try call request%read_json(doc)
try call doc%get_int('/items/0/cantidad', cantidad)
```

En la ruta, `~1` es `/` y `~0` es `~`. También están `get_text`, `get_int64`, `get_real`, `get_logical`, `has`, `is_null`, `count` y
`type_of`. El parser es estricto: rechaza comas finales, comentarios, `NaN`, ceros a la izquierda, contenido después del
documento, UTF-8 inválido, `\u0000` y claves duplicadas, y no anida más de 64 niveles.

### Usuarios y sesiones

```fortran
call use_sessions(app, config)   ! el host lo llama en su fase de identidad, después de la base

call create_user(email, password, user_id, error)   ! auth.invalid_email, auth.weak_password, auth.email_taken
call login(request, response, email, password, error) ! auth.invalid_credentials, auth.throttled
call logout(request, response)
call revoke_sessions(user_id, error)                  ! tras cambiar la contraseña, por ejemplo

current_user_id(request)   ! 0 si es anónimo
has_permission(request, 'productos.editar')
csrf_token(request)        ! para el campo _csrf de los formularios o la cabecera X-CSRF-Token
```

Permisos en la ruta: el router responde 401 sin sesión y 403 sin el permiso, antes del handler.

```fortran
call app%get('/productos', listar, permission='productos.ver')
call app%delete('/productos/{id}', borrar, permission='productos.borrar')
call app%get('/perfil', perfil, permission=AUTHENTICATED)   ! basta con haber iniciado sesión

call define_role('editor', error)                    ! idempotentes: sirven para sembrar al arrancar
call grant_permission('editor', 'productos.borrar', error)
call assign_role(user_id, 'editor', error)           ! vale desde la siguiente petición
```

Para reglas finas (solo el dueño, por ejemplo), el handler combina `has_permission` con sus datos.

`assign_role(user_id, 'editor', error, expires_at='2027-01-31T18:00:00Z')` asigna un rol con vencimiento:
al llegar la fecha, el permiso desaparece solo. `use_admin`, la última fase del arranque,
registra en `tf_permissions` los permisos que declaran las rutas, mantiene el rol `admin` con todos los
`admin.*` y se lo asigna a `ADMIN_EMAIL`.

Documentación de la API, generada desde las rutas: cada ruta puede declarar una descripción y ejemplos
JSON, que se validan al arrancar (un ejemplo inválido detiene el programa).

```fortran
call app%post('/api/hello', create_greeting, summary='Saluda a partir de un JSON.', &
              request_example='{"name": "Ana"}', response_example='{"message": "Hola, Ana"}')
call use_api_docs(app)   ! fase de documentación, con todas las rutas ya registradas: GET /_tf/api con el permiso admin.api
```

Panel de administración en `/admin`, en HTML sin JavaScript y con el tema del framework: usuarios
(crear, deshabilitar, cerrar sesiones, roles con vencimiento, identidades vinculadas), roles y
permisos, clientes de API (el secreto se ve una sola vez), proveedores OIDC (hace falta
`APP_SECRET_KEY`) y la auditoría con filtros. Cada sección pide su permiso (`admin.users`,
`admin.roles`, `admin.clients`, `admin.oidc`, `admin.audit`, y `admin.panel` para el índice) y
`use_admin` se los da todos al rol `admin`; cada cambio queda auditado.

```fortran
call use_admin_panel(app, config)   ! solo con base de datos
```

Clientes de API (integraciones sin usuario humano), con OAuth2 client credentials:

```fortran
call use_api_clients(app, config)                    ! registra POST /oauth/token
call create_api_client('erp-nocturno', client_id, secret, id, error)   ! el secreto se ve solo aquí
call assign_client_role(id, 'lector-inventario', error, expires_at='2027-06-30T00:00:00Z')
```

```sh
curl -u "$CLIENT_ID:$SECRET" -d grant_type=client_credentials https://app.example.com/oauth/token
curl -H "Authorization: Bearer $TOKEN" https://app.example.com/inventario
```

El token dura una hora y se guarda hasheado. Los permisos vienen de los roles del cliente, y las rutas
con `permission=` los comprueban igual que con los usuarios. Las peticiones con Bearer no pasan por
CSRF ni por el chequeo de `Origin`, porque no viajan con cookies. `rotate_client_secret` y
`disable_api_client` revocan sus tokens al instante.

Auditoría: `audit(request, 'pedidos.anulado', 'pedido', to_text(id), '{"motivo":"..."}')` agrega una fila
a `tf_audit_log` con el actor, la IP y el request id. El framework ya audita logins correctos, fallidos y
bloqueados, logouts, cambios de contraseña y logins OIDC.

- Contraseñas con Argon2id (parámetros de OWASP), de al menos 12 caracteres. Si cambian los parámetros,
  el hash se rehace en el siguiente login.
- La sesión es un token de 256 bits en la cookie `__Host-tf_session` (HttpOnly, Secure, SameSite=Lax);
  la base guarda solo su SHA-256. Vence por inactividad y por edad, cambia en cada login y se invalida al
  instante con logout, `revoke_sessions` o deshabilitando al usuario.
- En POST, PUT, PATCH y DELETE con sesión se exige el token CSRF; y siempre se rechaza un `Origin` de otro
  sitio que no esté en `CORS_ORIGINS`.
- El login responde igual, y en el mismo tiempo, exista o no la cuenta. 5 fallos por email o 20 por IP
  en 15 minutos la bloquean 15 minutos; el bloqueo por email aplica aunque la cuenta no exista.

### Login con Google, Microsoft Entra u otro proveedor OIDC

```fortran
call use_oidc(app, config)   ! registra /auth/oidc/{proveedor}/login y .../callback
```

```sh
PUBLIC_URL=https://app.example.com
OIDC_PROVIDERS=google
OIDC_GOOGLE_ISSUER=https://accounts.google.com
OIDC_GOOGLE_CLIENT_ID=...
OIDC_GOOGLE_CLIENT_SECRET=...      # desde un Secret
```

En el proveedor, registra como URL de retorno `https://app.example.com/auth/oidc/google/callback`. Un
enlace a `/auth/oidc/google/login?return_to=/panel` inicia el login y, al volver, abre la sesión y
redirige a `/panel` (solo se aceptan rutas de la propia app).

- Authorization Code con PKCE S256, `state` de un solo uso que vence a los 10 minutos, y `nonce`.
- El ID token llega directo del proveedor por TLS verificado (OIDC Core 3.1.3.7); se comprueban `iss`,
  `aud`, `azp`, `exp`, `iat` y `nonce`.
- Una identidad nueva se vincula a una cuenta existente con el mismo email solo si el proveedor indica
  `email_verified: true`. Con `OIDC_SIGNUP=false`, quien no tenga cuenta recibe 403.

Los proveedores también se pueden guardar en la base, sin tocar el despliegue:
`save_oidc_provider('keycloak', issuer, client_id, client_secret, .true., error)`. El secreto se cifra con
AES-256-GCM y `APP_SECRET_KEY`, atado al nombre del proveedor: copiado a otra fila no se descifra. Los
del entorno tienen prioridad y sus nombres quedan reservados.

### Frontend en otro origen (React, Vue...)

CORS es la primera fase del arranque, antes que cualquier otro middleware, para que también cubra las respuestas que estos
corten (un 401, por ejemplo). `host%defaults()` lo activa cuando defines `CORS_ORIGINS`:

```fortran
call use_cors(app, config)
```

Con un origen no permitido, el servidor responde igual pero sin cabeceras CORS, y es el navegador el
que bloquea la respuesta. Nunca incluyas `null` en la lista: lo envían iframes aislados y archivos
locales, y abriría la API a cualquiera que los use.

### PostgreSQL

```fortran
call use_database(app, config, error)   ! solo actúa si DATABASE_URL está definida; el host lo llama antes del fork

handler buscar
  type(producto_t) :: producto                         ! un type, json
  type(producto_t), allocatable :: parecidos(:)
  integer(int64) :: id

  id = request%int('id')                               ! de la ruta o la query string
  producto = db%one('select * from productos where id = $1', id)          ! si no existe, 404
  parecidos = db%query('select * from productos where categoria_id = $1 and id <> $2 limit 5', &
                       producto%categoriaId, id)
  call response%json(producto=producto, parecidos=parecidos)
end handler buscar
```

- `db%query` llena listas, `db%one` un objeto, `db%value` un valor suelto y `db%run` ejecuta. Los valores van como argumentos y
  viajan como parámetros, nunca concatenados en el SQL ([glosario](docs/GLOSARIO.md#base-de-datos)). En un `.f90` corriente,
  `db_query` con `sql_params_t`.
- Para consultas de una tabla, prefiere el query builder: no deja texto donde concatenar.

```fortran
type, extends(table_t) :: productos_t       ! `forge build` lo genera para cada entidad
  type(column_t) :: id, nombre, precio
end type productos_t

call q%from(p)
call q%select(p%nombre, p%precio)
call q%where(p%precio > minimo .and. ilike(p%nombre, '%'//busqueda//'%'))
call q%order_by(p%precio, descending=.true.)
call q%limit(20)
call db_fetch(q, result, error)

call cambios%set(p%precio, 1200.0_real64)
call db_update(p, cambios, p%id == id, error)   ! la condición es obligatoria
```

Operadores: `==`, `/=`, `<`, `<=`, `>`, `>=`, `.and.`, `.or.`, `.not.`, y `is_null`, `is_not_null`, `like`
e `ilike`. Los nombres de tablas y columnas se validan al definirlos y siempre se citan. Por ahora, una
tabla por consulta y hasta 16 columnas en `select`.

- Transacciones con `db_begin`, `db_commit` y `db_rollback`. Si un handler deja una abierta, se revierte
  al terminar la petición y queda en el log. Si algo falló dentro, `db_commit` devuelve `db.rolled_back`.
- Una columna puede llamarse `name`, pero no `init` ni `column`, que son de `table_t`: agrégale un guion bajo al
  componente (`p%init_ = p%column('init')`).
- Errores con código estable: `db.invalid_value`, `db.unique_violation`, `db.foreign_key_violation`, `db.not_null_violation`,
  `db.check_violation`, `db.timeout`, `db.unavailable`, `db.error`...
- `/health/ready` responde 503 mientras la base no esté disponible.

### Trabajos en segundo plano

Lo lento o lo que puede fallar (enviar un correo, generar un informe, llamar a un servicio externo) no debe ocupar a un
worker que atiende peticiones. La cola vive en PostgreSQL (`tf_jobs`), sin otro servicio que mantener:

```fortran
! En register_x(app), antes del fork: quién ejecuta cada tipo de trabajo.
call app%job('correo.enviar', enviar_correo)
call app%every('informe.diario', 86400)          ! uno cada 24 h (el tipo 'informe.diario' necesita su handler)

! Desde un handler HTTP, o desde otro trabajo.
call enqueue_job('correo.enviar', '{"para": "ana@example.com"}', error)
call enqueue_job('informe.diario', '{}', error, delay_s=60, max_attempts=3)

subroutine enviar_correo(job, error)
  type(job_t), intent(in) :: job              ! job%payload es JSON; job%attempts cuenta el intento actual
  type(error_t), allocatable, intent(out) :: error
  ! Devolver un error reintenta con espera; un handler debe poder repetirse sin daño.
end subroutine enviar_correo
```

- **Procesos aparte.** El maestro lanza `JOB_WORKERS` procesos dedicados (por defecto uno, si hay base de datos y la app registró
  `app%job` o `app%every`) y los reemplaza si mueren. Un trabajo lento no ocupa un worker HTTP.
- **Al menos una vez.** Un worker reclama con `FOR UPDATE SKIP LOCKED` y fija un plazo (`JOB_TIMEOUT_S`). Si muere o tarda más,
  otro lo retoma. Con SIGTERM termina el trabajo en curso antes de salir.
- **Reintentos.** Un error del handler devuelve el trabajo a la cola esperando `JOB_BACKOFF_S` y el doble en cada intento (hasta
  una hora). Agotados `max_attempts` (5 por defecto) queda `dead` con su último error.
- **Transaccional.** Encolar dentro de `db_begin`/`db_commit` crea el trabajo solo si el resto se confirma.
- **Tareas periódicas.** `app%every` no duplica entre réplicas ni entre reinicios: no encola si ya hay uno pendiente o en curso, ni
  si se creó otro del mismo tipo dentro del intervalo.
- **A la vista.** `/admin/jobs` (permiso `admin.jobs`) lista la cola, filtra por estado y tipo, y reintenta o borra. Los terminados
  se borran a los `JOB_KEEP_DAYS` días; los `dead` se quedan hasta que alguien los vea.

No hay `LISTEN/NOTIFY`: un worker sin nada que hacer mira la cola cada `JOB_POLL_MS` (1 s). Una cola que necesite milisegundos
de latencia pediría eso.

### Migraciones

Archivos `NNNN_nombre.sql` en `migrations/`, junto a `fpm.toml`. `use_database` los aplica al arrancar,
en el maestro y antes de lanzar los workers, en orden de versión: cada uno en su transacción, registrado
en `tendroforge_migrations` con su SHA-256. Un advisory lock evita que dos réplicas migren a la vez.

```
migrations/
  0001_crear_productos.sql
  0002_agregar_precio.sql
```

El arranque se detiene, con el archivo en el mensaje, si una migración falla (sin dejar nada a medias),
si una ya aplicada cambió o desapareció, si hay una pendiente con versión menor que otra aplicada o si
dos archivos comparten versión. Una migración aplicada no se edita: se agrega otra que la corrija.
Con `DATABASE_URL` definida, la app no arranca si no puede conectar para migrar: atender con un esquema
desconocido sería peor, y el orquestador la reinicia hasta que la base responda. Si la base cae después
del arranque, `/health/ready` responde 503.

Antes que las de la app se aplican las del framework, que crean el sistema base: `tf_users`,
`tf_roles`, `tf_role_permissions`, `tf_user_roles`, `tf_sessions`, `tf_login_failures` y `tf_identities`.
Las tablas de la app pueden referenciarlas (`user_id bigint REFERENCES tf_users`).
`CREATE INDEX CONCURRENTLY` no puede ir en una migración, porque PostgreSQL no lo admite en una
transacción. Durante las migraciones no rige `DATABASE_STATEMENT_TIMEOUT_MS`.

### CRUD desde la base (`entity`)

Un archivo `.f90f` declara qué expone la app de una tabla, y `forge build` genera el módulo completo: rutas,
JSON, validación, filtros, búsqueda, páginas, permisos y auditoría. Las columnas salen de las migraciones.

```fortran
entity productos
  path('/api/productos')
  list permission('catalogo.ver') page(20, 100)
  show permission('catalogo.ver')
  create permission('catalogo.editar')
  update permission('catalogo.editar')
  delete permission('catalogo.editar')
  filter(categoria_id, activo)
  search(nombre, descripcion)
  hidden(costo)
  readonly(creado_por, creado_en)
  audit
  hook(validate, before_create)     ! reglas propias, en un submódulo que regenerar no toca
  pages('/productos')               ! además de la API, páginas HTML
  reference(categoria_id, nombre)   ! la categoría se elige por su nombre
end entity productos
```

Cada `entity` genera su `register_productos(app)`, y `wire_modules` (ver [Arranque](#arranque)) lo llama por ti. A mano:

```fortran
use productos_entity, only: register_productos
call register_productos(host%app)
```

Con `pages`, cada entidad tiene lista, alta, edición y borrado en HTML sin JavaScript, con los mismos permisos y reglas
que la API. `set_page_layout(mi_marco)` cambia la cabecera y los estilos de todas.

Al cambiar una tabla:

```sh
cd tools/forge
fpm run forge -- schema ../../examples/hola   # migraciones -> schema.snapshot (necesita DATABASE_URL)
fpm run forge -- build ../..                  # .f90f + snapshot -> .f90 (no necesita base)
```

`schema` trabaja en un esquema temporal y lo borra al terminar; aun así, usa una base de desarrollo. El ejemplo
completo está en `examples/hola/src/catalog`, y **cada palabra del lenguaje, en el
[glosario](docs/GLOSARIO.md)**.

### Servidor Connect para clientes tipados

De cada `entity`, `forge build` escribe también un `.proto` con su servicio (`List`, `Get`, `Create`, `Update` y `Delete`, según las
operaciones que la entidad declare), y el servidor lo
sirve con [Connect](https://connectrpc.com/docs/protocol) unario sobre HTTP/1.1, en protobuf binario o en proto3-JSON. Un cliente
generado con `buf`, connect-es o connect-go lo habla tal cual; no hay `protoc` ni plugin en el servidor.

```sh
# El .proto de cada entidad queda junto a su .f90f (examples/hola/src/catalog/productos.proto):
buf generate examples/hola/src/catalog

# Sin cliente generado, el mismo servicio responde a curl en JSON:
curl -s https://app.example.com/hola.v1.ProductosService/List \
  -H 'Authorization: Bearer <token>' -H 'Content-Type: application/json' \
  -d '{"limit": 10, "activo": true, "q": "café"}'
curl -s https://app.example.com/hola.v1.ProductosService/Get \
  -H 'Authorization: Bearer <token>' -H 'Content-Type: application/json' -d '{"id": "7"}'
```

- **Misma lógica que el REST.** Connect reutiliza `fetch_rows` y `find_row`, así que los permisos de cada operación, los filtros,
  la búsqueda, el orden y la paginación son los mismos, y no hay dos lugares donde mantener una regla. Solo cambia el códec.
- **Formatos.** `application/proto` (binario) o `application/json` (proto3-JSON); la respuesta usa el mismo que la petición. Los
  enteros de 64 bits viajan como texto en JSON (un número JSON pierde precisión pasados 2^53), un `NULL` se omite, y los campos
  conservan el nombre de la columna. Un campo que el servidor no conoce se ignora, como en protobuf.
- **Errores.** Siempre JSON, con el código y el estado de Connect: `{"code": "not_found", "message": "..."}` con 404,
  `invalid_argument` con 400, `unauthenticated` con 401, `permission_denied` con 403, `unavailable` con 503. Un tipo de contenido
  distinto responde 415 con `Accept-Post`.
- **Autenticación.** Un cliente de servicio usa un token Bearer (`/oauth/token`, ver [Clientes de API](#usuarios-y-sesiones)) y no
  necesita CSRF. Un navegador con la cookie de sesión debe además enviar `X-CSRF-Token`, como en cualquier `POST`.
- **Números de campo estables.** La fila usa los del snapshot; los filtros de `List` se numeran `3 + el número de campo de su
  columna`, así que agregar un filtro no renumera los demás.
- **Escrituras.** `Create` y `Update` reciben los campos que el cliente puede escribir (los mismos que el REST), todos con
  presencia explícita (`optional`): en protobuf solo así se distingue "no enviado" de "cero". El mensaje se traduce a un cuerpo
  JSON del REST y entra por el mismo `read_row`, `insert_row` y `change_row`, así que la validación (largos, `NOT NULL`, reglas,
  ganchos, auditoría) es una sola. En `Update` lo que llega se cambia; para dejar un campo en `NULL`, su nombre va en
  `clear_fields` (en JSON, un `null` hace lo mismo). `Delete` recibe la clave y responde un mensaje vacío.
- **Diferencias con el REST.** Un campo que el servidor no conoce, o que la entidad no deja escribir, se ignora (así lo pide
  protobuf para ser compatible hacia adelante); el REST lo rechaza. Un texto con un byte nulo se rechaza: PostgreSQL no lo admite.
  Un `Timestamp` binario se convierte a ISO 8601 en UTC; un JSON lo recibe como texto. gRPC queda fuera: exige HTTP/2.

```sh
curl -s https://app.example.com/hola.v1.ProductosService/Update \
  -H 'Authorization: Bearer <token>' -H 'Content-Type: application/json' \
  -d '{"id": "7", "stock": 12, "clear_fields": ["descripcion"]}'
```

### Consultas con lambdas (`.f90f`)

En un archivo `.f90f` las consultas se escriben al estilo LINQ, y `forge build` genera el `.f90` de
al lado con las llamadas al builder:

```fortran
q = from(productos) &
      %where(p => p%precio > minimo .and. p%nombre == busqueda) &
      %order_by(p => p%precio, descending) &
      %select(p => [p%nombre, p%precio]) &
      %take(20) &
      %skip(pagina*20)
```

`minimo`, `busqueda` y `pagina` son variables Fortran corrientes: el compilador las comprueba y viajan
como parámetros. En un `.f90f`, `from` está reservado.

```sh
cd tools/forge
fpm run forge -- build ../..            # regenera los .f90
fpm run forge -- build --check ../..    # falla si alguno quedó desfasado (lo corre la CI)
```

El `.f90` generado se commitea, así fpm, el editor y Docker funcionan sin la CLI. Nunca se edita a mano. Lleva marcas de
línea para que los errores de gfortran señalen el `.f90f`.

### Contratos y tipos sellados

Como TypeScript sobre JavaScript: se comprueban al traducir y no cuestan nada en ejecución.

```fortran
type, interface, sealed :: pago_t             ! solo su módulo puede implementarla
  subroutine cobrar(monto)
    real(real64), intent(in) :: monto
  end subroutine cobrar
end type pago_t

type, implements(pago_t) :: tarjeta_t         ! si falta cobrar, o tiene otra firma, no se traduce
contains
  procedure, sealed :: cobrar => cobrar_tarjeta
end type tarjeta_t

match (pago)                                  ! si falta un tipo, tampoco
  type is (tarjeta_t)
    ...
end match
```

Reglas y ejemplos completos en el [glosario](docs/GLOSARIO.md#contratos-y-tipos-sellados).

## Desplegar

- **Kubernetes:** `deploy/kubernetes.yaml` (Secret, Deployment con sondas de arranque, vida y disponibilidad, Service y
  PodDisruptionBudget). Reemplaza `REGISTRY`, `TAG` y lo marcado `CAMBIAR`.
- **ECS Fargate:** `deploy/ecs-task-definition.json`, con los secretos desde Secrets Manager. Reemplaza `ACCOUNT_ID`, `REGION`, `DB_HOST` y
  `TAG`; apunta el health check del balanceador a `/health/ready` (la imagen no trae `curl`, así que no uses un health check del
  contenedor). Para Graviton, cambia `cpuArchitecture` a `ARM64` y usa una imagen `linux/arm64`.

Sin verificar en un clúster real: los manifiestos solo se han validado como YAML y JSON, y el contenedor sí se ha probado con las
mismas restricciones (sin root, disco de solo lectura, sin capabilities).

**IP del cliente detrás de un balanceador.** Por defecto `request%client_ip` es la del balanceador, y el límite de intentos de login
por IP se comparte entre todos. `FORWARDED_IP_HEADER` le dice qué cabecera confiar, y solo es seguro si el proxy la **sobrescribe**
siempre: con nginx, `proxy_set_header X-Real-IP $remote_addr`. Con un ALB de AWS, `X-Forwarded-For` no sirve: el ALB agrega la IP
real al final pero conserva lo que el cliente haya puesto antes, y se tomaría la primera entrada.

El TLS lo termina el Ingress o el balanceador: el contenedor habla HTTP.

Con base de datos, define `DATABASE_URL` sin contraseña y entrega `PGPASSWORD` desde un Secret de
Kubernetes o desde Secrets Manager en ECS. Cada worker abre una conexión: réplicas × `WORKERS` debe caber
en el `max_connections` de PostgreSQL.

El estado del proyecto está en [RESUMEN.md](RESUMEN.md). La arquitectura, las decisiones y lo que falta están en [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md).

## Licencia

[MIT](LICENSE). Las fuentes de `assets/` tienen la suya, SIL Open Font License: [Fraunces](assets/OFL-Fraunces.txt) y
[Martian Mono](assets/OFL-MartianMono.txt).
