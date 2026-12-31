# Arquitectura

## Mapa

| Ruta | Responsabilidad |
|---|---|
| `src/core/` | Errores, texto, JSON, configuración y logs. No conoce HTTP |
| `src/http/` | Petición, respuesta, URLs, rutas y middleware. No conoce sockets |
| `src/server/` | Servidor embebido y procesos. `tendroforge_shim.c` es la frontera con libmicrohttpd y POSIX |
| `src/data/` | PostgreSQL y query builder. `tendroforge_pg.c` es la frontera con libpq |
| `src/admin/` | Sincronización de permisos y rol admin (`use_admin`) y el panel `/admin` (`use_admin_panel`), en HTML sin JavaScript |
| `src/crud/` | Lo que usa el código que genera `forge`: filas y entidades (`entity`, `rows`) y lo que comparten las páginas HTML (`pages`: marco, formularios, selectores y navegación) |
| `src/services/` | Servicios del framework sin dominio propio: CORS, sondas, assets y documentación de la API. Cada uno lo agrega `host_t` |
| `src/host/` | `host_t`: arranque de la app. Configura los servicios por fase (ver abajo) |
| `src/jobs/` | La cola de trabajos en segundo plano sobre `tf_jobs`: encolar, reclamar, reintentar y el bucle del worker de trabajos |
| `src/auth/` | Usuarios, sesiones, permisos y OIDC. Fronteras en C: `tendroforge_crypto.c` (libargon2, OpenSSL) y `tendroforge_fetch.c` (libcurl) |
| `src/tendroforge.f90` | API pública: lo que una app obtiene con `use tendroforge` |
| `examples/hola/` | Monolito modular de ejemplo; será la plantilla de `new app` |
| `test/`, `scripts/` | Pruebas unitarias y `check.sh` |
| `tools/e2e/` | Pruebas de punta a punta en Fortran: arnés de procesos y sockets (shim POSIX mínimo) y un proveedor OIDC falso |
| `tools/forge/` | CLI `forge`: `schema` lee la base y `build` convierte `.f90f` en `.f90`. Paquete fpm aparte |
| `docs/GLOSARIO.md` | Definición de cada palabra del lenguaje `.f90f`. Las pruebas de `forge` exigen que esté completo |
| `docs/wiki/` | Páginas de la wiki de GitHub: aquí se editan, `wiki.yml` las publica, y las mismas pruebas traducen sus ejemplos |
| `assets/` | Fuentes (Fraunces y Martian Mono, licencia OFL) y `tf.css`, el tema de las páginas del framework |
| `deploy/` | Kubernetes y ECS |

Dependencias: `server -> http -> core` y `data -> http -> core`, nunca al revés; `data` solo toca `http`
para registrar su middleware y su sonda. Las apps solo usan `tendroforge`, salvo el dominio,
que solo usa `tendroforge_error`.

## Arranque

`host_t` (`src/host/`) es la raíz de composición de la app. Cada servicio extiende `service_t`, declara su `phase` e implementa `configure`; `host%run` los configura por fase, y dentro de una fase en orden de registro, después de que la app registró sus rutas:

| Fase | Servicios | Por qué ahí |
|---|---|---|
| `PHASE_EDGE` (10) | CORS | Antes de todo middleware: también cubre lo que corte otro |
| `PHASE_DATA` (20) | base y migraciones | Una vez en el maestro, antes del `fork` |
| `PHASE_IDENTITY` (30) | sesiones, OIDC, clientes de API | Dependen de la base |
| `PHASE_ROUTES` (50) | assets, sondas | Rutas del propio framework |
| `PHASE_DOCS` (80) | panel `/admin`, `/_tf/api` | Necesitan ver todas las rutas |
| `PHASE_FINAL` (90) | permisos y rol admin | Sincronizan con las rutas completas |

Un servicio propio se agrega con `host%use(mi_servicio)` y se ordena solo. Con `modules app_modules` en un `.f90f`, `forge build` escribe `wire_modules(host)`: registra cada `register_x(app)` y agrega cada tipo concreto que extienda `service_t` bajo el directorio de la app, así que un módulo o servicio nuevo no obliga a editar el `main`. Un error de cualquier `configure` detiene el arranque con `stop 1`.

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

Los `type, json` extienden `json_object_t`: `forge build` escribe su `from_json` y su `write_json`, porque Fortran no puede
recorrer los campos de un tipo en ejecución. Bajan por nodos del árbol y no por punteros: con punteros, leer una lista de n
elementos costaría n². `json_writer_t` crece al doble por la misma razón.

`json(a=x)` se traduce a una expresión, `json_new(json_member('a', x))`. `json_member` recibe `class(*), optional, value(..)`: así una
sola función acepta cualquier tipo, escalar o lista, y un `allocatable` sin asignar llega como ausente y sale `null`.

## Contratos

`forge build` hace dos pasadas: primero `forge_types` lee todos los `.f90f` y `.f90`, y anota tipos, herencia, firmas y `use`; después
se traduce y se comprueba cada archivo con ese registro. Una interfaz se vuelve un tipo `abstract` con procedimientos `deferred`; la
primera de `implements` pasa a ser el padre, y las demás solo se comprueban. `sealed` en un tipo desaparece, en un procedimiento es
`non_overridable`, y `match` es `select type` con un `class default` que no debería ocurrir.

La lectura es tolerante: lo que `forge_types` no entiende se lo deja al compilador en vez de rechazarlo.

## Filas y formularios

`tendroforge_fields` define `fields_t`: campos con nombre cuyo valor llega como texto. Lo extienden las filas de una consulta
(`tendroforge_rows`) y los formularios (`tendroforge_http`), y cada `type, json` tiene un solo `from_fields` que sirve para ambos.
Cada origen decide qué error es un campo que falta: 422 en un formulario, 500 en una consulta mal escrita.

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
`forge build` traduce la sintaxis `p => ...` de los `.f90f` a estas llamadas. Solo reescribe las
sentencias `x = from(...)...` y los bloques `entity`; el resto del archivo pasa intacto. Dentro de una lambda, `p%columna` pasa
a ser `tabla%columna`, y usar el parámetro para otra cosa es un error. El `.f90` generado se commitea y
la CI comprueba que esté al día.

## Fuzz

Todo lo que recibe entrada ajena se ataca con entradas generadas y mutadas: el parser JSON, `percent_decode`/`percent_encode`, `parse_form`, `request%cookie`, `base64url` y el transpilador de `forge` (con los ejemplos válidos del glosario como corpus). Cada objetivo tiene dos clases de comprobación: un round-trip canónico, donde la entrada es válida por construcción y el resultado se conoce, y la misma entrada mutada (borrar, insertar, reemplazar, truncar, duplicar, intercambiar), que puede aceptarse o rechazarse pero nunca romper el proceso.

- **En cada `check.sh`:** `test/test_fuzz.f90` y `tools/forge/test/test_fuzz.f90`, de semilla fija (PRNG xorshift64, determinista en cualquier máquina), bajo valgrind.
- **Corrida larga:** `scripts/fuzz.sh [vueltas] [semillas]`, con ASAN y UBSAN; el workflow `Fuzz` la corre cada noche y a pedido. Una falla imprime `FUZZ_SEED` y la vuelta: `FUZZ_SEED=n FUZZ_ITERATIONS=v scripts/fuzz.sh` la repite.

**NaN e infinito.** La entrada los rechaza (`[NaN]`, `[Infinity]` y `1e999` como `get_real`), y la salida, que no tiene cómo escribirlos, escribe `null`: el JSON que produce el framework es siempre válido. `percent_decode` rechaza a propósito el UTF-8 inválido y el NUL, y el fuzz lo comprueba como un si y solo si.

**Hallazgo del primer fuzz:** `forge modules` pasaba procedimientos internos como argumento; gfortran los lleva en un trampolín de pila, que ASAN y los toolchains con pila no ejecutable tratan como un salto a memoria inválida. Se reescribió sin callbacks. Ojo al escribir código nuevo: evita pasar procedimientos internos como argumentos.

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
- **`try` y `request%json()` en vez de excepciones.** Se traducen a la llamada, la revisión y el `return`, a la vista en el
  `.f90`. El error no se puede olvidar: si no hay dónde informarlo, `forge build` lo rechaza. La alternativa, una asignación
  definida, lo habría perdido.
- **Comprobación de arreglos en producción.** Se prefiere reiniciar a leer memoria ajena.
- **Imagen Ubuntu 24.04.** Misma versión de compilador y librerías que la CI.
- **Todo en Fortran.** El framework, sus herramientas (`forge`) y sus pruebas, incluidas las de punta a
  punta, están en Fortran: sin JavaScript, Python ni otros lenguajes. La única excepción es C de
  frontera, en shims chicos y sin lógica, donde Fortran no puede llamar directo a una librería del
  sistema (funciones variádicas, arreglos de punteros, `fork`), y un `check.sh` mínimo que orquesta.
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
  volvería a abrir la puerta a concatenar input. `forge build` la convierte en Fortran antes de
  compilar: los valores capturados son variables que el compilador comprueba.
- **Generados commiteados.** Los `.f90` que salen de un `.f90f` van al repo, para que fpm, el editor y
  Docker no dependan de la CLI. La CI falla si alguno quedó desfasado.

## Generación desde la base

El objetivo es que el código humano sea poco: el boilerplate de cada entidad (tipos, CRUD, JSON,
protobuf) sale de la base y de declaraciones cortas, y se traduce a Fortran **al compilar**. No hay
intérprete en runtime, por la misma razón que con las lambdas.

```
migraciones SQL ──forge schema──> schema.snapshot   (commiteado)
snapshot + .f90f ──forge build──> .f90              (commiteado; la CI comprueba que esté al día)
                                  .proto            (commiteado, junto al .f90f)
```

Piezas de `tools/forge`, de adentro hacia afuera: `forge_text` (sentencias, listas, corte de líneas),
`forge_schema` (lee el snapshot), `forge_query` (consultas), `forge_json_type` (`type, json`), `forge_json_value`
(`json(campo=valor)`), `forge_flow` (`handler`, `try` y
`request%...()`), `forge_db` (`db%...()`), `forge_contract` (`interface`, `implements`, `sealed` y
`match`, con el registro de tipos del proyecto de `forge_types`), `forge_entity` (lee y comprueba un bloque `entity`),
`forge_entity_code` (escribe su módulo) y `forge_transpile` (recorre el archivo). Ninguna conoce PostgreSQL ni el framework. `forge_schema_export` es la
excepción: usa `tendroforge` para aplicar las migraciones con el mismo motor que la app.

El código generado es delgado a propósito: leer campos, filtros y claves, pasar a JSON y responder errores
está en `tendroforge_entity`, que se prueba una vez y se corrige sin regenerar. Las páginas usan
`tendroforge_pages`, que escapa todo valor: el código generado no puede olvidarlo. API y páginas guardan con las
mismas rutinas (`insert_row`, `change_row`, `remove_row`), así que ninguna puede saltarse una regla de la otra.

- **La base es la fuente de verdad.** Tablas, columnas, tipos, nulos y claves salen de las migraciones.
  Nadie escribe a mano un `.proto` ni un tipo de entidad. Las migraciones siguen siendo SQL escrito a
  mano: generarlas desde otra declaración obligaría a comparar esquemas.
- **El snapshot desacopla el build de la base.** `forge schema` aplica las migraciones en un esquema temporal,
  lee el catálogo y escribe `schema.snapshot`. `forge build` solo lee el snapshot, así que compilar no
  necesita PostgreSQL. La CI regenera el snapshot y falla si difiere del commiteado.
- **El `.f90f` declara comportamiento, no forma:** qué endpoints expone una entidad, con qué permiso,
  qué filtros, paginación y ganchos (el [glosario](GLOSARIO.md) define cada palabra). Lo que se puede saber al
  traducir es un error con su línea: una columna mal escrita, un acceso sin declarar, un `create` imposible. Es Fortran válido con extensiones, no un lenguaje nuevo:
  el verificador de tipos sigue siendo gfortran y cualquier parte puede escribirse en Fortran normal.
  Las extensiones se agregan cuando un patrón se repite en código real (primero, el CRUD de la etapa 4).
- **Lo generado no se edita.** El módulo generado declara las interfaces de los puntos de extensión
  (`validate`, `before_create`...) y el código propio los implementa en un submódulo aparte. Así
  regenerar nunca pisa trabajo humano.
- **Errores en la línea original.** El `.f90` generado lleva marcas `# línea "archivo"` hacia el `.f90f`.
  gfortran las entiende sin `-cpp` y reporta los errores en el archivo que se escribió. Dentro del módulo de
  una entidad apuntan al `.f90`, porque ese código no existe en el `.f90f`.
- **API sellada.** Lo generado solo usa `use tendroforge`, nunca módulos internos. Esa API pública es
  el contrato del generador y se versiona. Los `.mod` de gfortran 13 y 14 no son compatibles entre sí:
  el framework se distribuye como código e imagen, no como `.mod` precompilados.

### Patrones del panel

El panel `/admin` (`src/admin/`) se escribió a mano para ver qué se repite antes de inventar
extensiones del `.f90f`. Se repite esto, en cada una de sus cinco secciones:

- **Lista:** un `SELECT` con alias, una tabla cuyas celdas pasan por `html_escape` y, a veces, un filtro
  GET por texto (`position(lower($1) in lower(col))`) y un límite. Candidato: declarar columnas y filtros
  de una entidad y generar consulta y tabla.
- **Ficha por id:** leer `{id}` de la ruta (`parse_id`: dígitos y positivo, si no 404), varias consultas
  y 404 si la fila no existe.
- **Acción de un botón:** `POST /recurso/{id}/verbo` con el CSRF oculto, una llamada al dominio, y un
  cierre común: si falla, la misma página con el error y 422; si no, auditar y mostrarla con un aviso.
  Candidato: `action` con nombre de auditoría y permiso, generando ruta, formulario y cierre.
- **Selector desde un catálogo:** `<select>` obligatorio con las filas de otra tabla (roles, permisos)
  y una primera opción vacía.
- **Guardas de autoprotección:** no deshabilitarse, no quitarse el rol admin, no borrar el rol admin.
  Son reglas de dominio y deben seguir siendo código propio (puntos de extensión), no declaraciones.

### Protobuf y Connect desde la base

Hecho: `forge build` escribe un `.proto` por `entity`, junto al `.f90f`, a partir del snapshot; no hace falta `protoc`, porque
el `.proto` es solo texto (`forge_proto`). Trae la fila (`<Tabla>Row`) y, si la entidad lista o muestra, el servicio
`<Tabla>Service` con `List` y `Get`. El servidor lo sirve como Connect unario sobre HTTP/1.1 (`src/connect`):

- **El códec cambia, la lógica no.** Los handlers `connect_list` y `connect_get` que genera `forge build` convierten el mensaje de
  entrada a los mismos parámetros que lee el REST y llaman a `fetch_rows` y `find_row`; solo la salida se codifica distinto
  (`row_proto`, binario, y `row_connect_json`, proto3-JSON). Permisos, filtros, búsqueda y paginación son uno solo.
- **`tendroforge_protobuf`** es el formato de cable, lo justo: varints, `int32`/`int64`, `bool`, `double`, textos, mensajes
  anidados y `Timestamp`. Se prueba contra los ejemplos de la documentación de protobuf y contra fechas de `date(1)`, no contra
  sí mismo, y se somete a fuzz como el resto de lo que recibe entrada ajena.
- **`tendroforge_connect`** decodifica el mensaje de entrada, binario o JSON, a pares nombre-texto, y traduce los errores al
  formato de Connect. Un campo desconocido se ignora (como en protobuf); un tipo equivocado o un mensaje cortado, no.
- **Autenticación.** Un token Bearer no pasa por CSRF; una cookie de sesión sí, así que un navegador envía `X-CSRF-Token`.
- **Escrituras sin máscara de campos.** Los mensajes de entrada llevan todos sus campos con presencia explícita (`optional`), y
  `Update` agrega `clear_fields` para dejar algo en NULL. El mensaje se traduce (`connect_rest_body`) a un cuerpo JSON del REST y la
  llamada entra por `read_object`, `read_row` y `insert_row`/`change_row`/`remove_row`; la petición interna copia la original
  (usuario, permisos, cabeceras), así que los ganchos y la auditoría ven lo mismo que con el REST. Ningún camino de escritura
  nuevo: solo un códec nuevo delante del de siempre.
- **Límite.** gRPC queda fuera: exige HTTP/2 y libmicrohttpd no lo tiene.

- **Números de campo estables.** El snapshot guarda el número asignado a cada columna, por nombre. Una
  columna nueva toma el siguiente número; una borrada queda como `reserved` y su número no se reutiliza.
  No se usa `attnum` de PostgreSQL: un dump y restore lo renumera. Renombrar una columna es borrar y
  agregar, salvo que se declare como renombre.
- **Tipos:** `numeric` va como `string` (proto no tiene decimal), `timestamptz` como
  `google.protobuf.Timestamp`, `uuid` como `string` y las columnas que admiten nulo como `optional`.
- **Compatibilidad:** `buf breaking` en la CI detecta cambios que rompen el wire format antes de integrar.

## Trabajos en segundo plano

La cola es una tabla, `tf_jobs` (migración 0004 del framework), y los workers de trabajos son procesos del mismo maestro:
`supervise` reserva casillas tras las de los workers HTTP (`JOB_WORKERS`, por defecto uno si hay base de datos y la app registró
`app%job` o `app%every`), las lanza con el mismo `fork` y las reemplaza con la misma espera anti-bucle. Un trabajo lento nunca
ocupa un worker HTTP; es el límite principal que existía.

```
encolar ── INSERT tf_jobs (pending, run_at) ─────────────────────────────┐
                                                                          ▼
worker ── UPDATE ... WHERE id = (SELECT ... FOR UPDATE SKIP LOCKED) ── running + locked_until
   │            ▲ también retoma un running cuyo locked_until venció
   ├─ handler sin error ──> done
   └─ handler con error ──> pending con run_at = now + backoff·2^(intento-1)   (dead al agotar max_attempts)
```

- **Al menos una vez, no exactamente una.** Si el worker muere a mitad, otro retoma el trabajo al vencer `JOB_TIMEOUT_S`. Un
  handler debe poder repetirse: es la garantía honesta que da una cola sobre una base de datos sin transacción distribuida.
- **Reclamar es una sola sentencia**, así que dos workers nunca toman el mismo trabajo, y `SKIP LOCKED` evita que se
  esperen entre sí. Un trabajo vencido que ya gastó sus intentos no se retoma: queda `dead` (`give_up_lost`).
- **Encolar es parte de la transacción de quien encola.** Dentro de `db_begin`/`db_commit` el trabajo existe solo si el resto se
  confirma, sin la salida de dos fases que pediría un broker externo.
- **Los handlers se registran en el maestro**, en `register_x(app)`, antes del `fork`: los workers de trabajos los heredan,
  igual que las rutas. Por eso `app_t` guarda registros de largo fijo (un `allocatable` en un arreglo de tipos pierde memoria).
- **Tareas periódicas** (`app%every`): cada worker lleva su propio reloj y al tocar intenta encolar con un lock consultivo
  (`pg_try_advisory_xact_lock`) y un `NOT EXISTS`; solo una réplica inserta, y tampoco se repite dentro del intervalo.
- **Sin `LISTEN/NOTIFY`.** Un worker libre mira la cola cada `JOB_POLL_MS`. Es suficiente para segundos de latencia; si hiciera falta
  menos, el cambio es local a `run_job_worker`.
- **Un handler que deja una transacción abierta** se revierte antes de contar el resultado: no contamina al siguiente trabajo.
- **Visible**: `/admin/jobs` (`admin.jobs`) con conteos, filtros, reintento y borrado, todo auditado.

## Límites conocidos

- Un handler HTTP lento ocupa a su worker: con N workers, N peticiones lentas a la vez bloquean el resto,
  incluidas las sondas. Las consultas tienen tiempo máximo; el código Fortran del handler, no. Lo lento se saca a
  un [trabajo en segundo plano](#trabajos-en-segundo-plano).
- Los logs de varios procesos comparten stdout. Una línea de más de 4 KiB podría mezclarse con otra.
- JSON: se lee a un árbol completo (no en streaming); el tamaño lo acota `MAX_BODY_BYTES`.
  Una lista no puede ser el cuerpo de una petición leída con `request%json()`.
- Archivos estáticos: solo los del framework (`/_tf/assets`), un nivel de directorio y extensiones de una
  lista; se cargan en memoria al arrancar. Sin compresión ni subida de archivos.
- La política CORS es una por proceso: el middleware no recibe contexto. Basta mientras cada proceso
  sirva una sola app.
- El formulario `POST /` del ejemplo es anónimo y no lleva token CSRF: con una sesión abierta, responde 403.
- Query builder: una tabla por consulta (sin JOIN) y hasta 16 columnas en `select`. Para más, SQL con
  `db_query` y `sql_params_t`.
- En un `.f90f`, `from` está reservado: `a = from(b)` siempre se traduce como consulta.
- Entidades: filtros solo por igualdad, sin relaciones anidadas ni claves compuestas (ver el
  [glosario](GLOSARIO.md#límites)).

## Etapas

1. **Hecha:** base, HTTP y contenedor.
2. **Hecha:** prefork, PostgreSQL (consultas parametrizadas, transacciones, timeouts), migraciones al
   arrancar, query builder, `forge transpile` y lectura de JSON.
3. **Hecha:** usuarios (Argon2id), sesiones en PostgreSQL, CSRF, permisos en las rutas, roles y login
   con OIDC.
4. **Hecha:** administración del sistema base: catálogo de permisos, roles con vencimiento, auditoría,
   clientes de API (OAuth2 client credentials), proveedores OIDC en la base con secretos cifrados, la
   documentación de la API en `/_tf/api`, generada desde el registro de rutas, y el panel `/admin`,
   escrito a mano. Sus patrones repetidos están en [Patrones del panel](#patrones-del-panel).
5. **Hecha en lo esencial.** Hecho: `forge schema`, `forge build` con bloques `entity` (API JSON y páginas HTML), el
   lenguaje de handlers, JSON, base de datos y contratos, y el glosario, según
   [Generación desde la base](#generación-desde-la-base). Hecho también `forge new app`, `forge dev`, el arranque con `host_t` y
   [Protobuf y Connect](#protobuf-y-connect-desde-la-base): un `.proto` por entidad y su servidor Connect
   (`List`, `Get`, `Create`, `Update` y `Delete`, binario y proto3-JSON). Connect incluye las escrituras (`Create`, `Update` con `clear_fields` y `Delete`).
   gRPC queda fuera porque exige HTTP/2, y libmicrohttpd no lo tiene. Es trabajo de build, no un middleware: cambiar el
   contrato en caliente rompería a los clientes sin aviso.
