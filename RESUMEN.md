# Resumen del proyecto

Estado al 27-12-2026.

## Objetivo

Un framework web en Fortran, con una experiencia parecida a la de .NET, para generar **monolitos
modulares** que se despliegan como contenedor en Kubernetes o ECS. Debe incluir:

- Sistema base con usuarios, roles, permisos y sesiones, con login local y OAuth.
- Scaffolding desde la base de datos: leer las tablas y generar entidades de dominio, API, frontend y tests.

## Estado

| Etapa | Estado |
|---|---|
| 1. Base, servidor HTTP y contenedor | Hecha |
| 2. PostgreSQL: consultas parametrizadas, transacciones, migraciones, varios procesos | En curso: varios procesos y PostgreSQL hechos; faltan migraciones y JSON |
| 3. Sistema base: usuarios, roles, permisos, sesiones, CSRF, OAuth | Pendiente |
| 4. Un CRUD completo a mano, como referencia | Pendiente |
| 5. Generador: `new app` y `scaffold <tabla>`, contratos protobuf | Pendiente |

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
- Query builder con operadores (`p%precio > minimo .and. p%nombre == busqueda`): los valores son
  parámetros por construcción.
- Consultas con lambdas en archivos `.f90f` (`from(t)%where(p => p%precio > x)%take(20)`), que
  `forge transpile` convierte en llamadas al builder. La CI comprueba que los generados estén al día.
- App de ejemplo en `examples/hola`, con un módulo separado en dominio y HTTP.

## Qué se comprobó

- 201 comprobaciones del framework, 14 del transpilador, el test del módulo de ejemplo y 49 de punta a punta: todas pasan,
  sobre la imagen oficial `ubuntu:24.04`.
- La CI corre las pruebas del framework bajo valgrind y falla ante cualquier fuga.
- Sin fugas de memoria ni errores con valgrind en 160 peticiones, siguiendo al maestro y a 2 workers
  con la base activa.
- Unas 32.000 peticiones por segundo con un "hola mundo" en el entorno de desarrollo, no en srv1
  (también antes del cambio de nombre).
- El contenedor corre sin root, con disco de solo lectura y sin privilegios.
- La CI de GitHub Actions pasa en `main`: PostgreSQL 16 como servicio, pruebas bajo valgrind,
  `forge transpile --check`, e2e y construcción de la imagen.
- En srv1 (https://forge.tendrolapio.cl, 1 CPU, 2 workers): reemplaza un worker matado con `kill -9`
  sin cortar el servicio, `docker stop` termina en 0,4 s con código 0 y el contenedor usa 1,4 MiB.

## Qué falta comprobar

- Despliegue real en Kubernetes y ECS, y arquitectura ARM.

## Decisiones tomadas

| Tema | Decisión |
|---|---|
| Nombre | TendroForge |
| Servidor | Embebido, con libmicrohttpd; el TLS lo termina el balanceador |
| Primera base de datos | PostgreSQL |
| Despliegue | Una imagen por monolito, para Kubernetes o ECS |
| Concurrencia | Prefork: un maestro y N workers de un hilo |
| Migraciones | SQL versionado, aplicado al arrancar con un advisory lock |
| JSON | Parser propio, estricto y con límites |

Propuesto y aún por validar: liboauth2 para OAuth, HTML desde el servidor con htmx para el frontend, y
código generado en archivos separados de los escritos a mano.

## Pendiente de decidir

- Protobuf (etapa 5): el `.proto` de cada entidad se regenera cuando esta cambia, con un chequeo en la
  CI. Falta elegir la herramienta de generación (plugin de `protoc` u otra).
- Licencia del proyecto.
- Revisión de marca antes de publicar: existen "Tendro" (Noruega) y "Tenderforge", ambos de software.

## Límite principal

Cada worker atiende una petición a la vez: con N workers, N peticiones lentas bloquean el resto. Las
consultas a PostgreSQL tienen tiempo máximo (`DATABASE_STATEMENT_TIMEOUT_MS`); el código del handler,
no.

gfortran 13 y 14 pierden memoria con constructores de arreglos (`[a, b]`) de tipos con componentes
allocatable. El framework los evita; el código de las apps también debe hacerlo.

## Dónde seguir

- [README.md](README.md): cómo ejecutarlo, configurarlo y desplegarlo.
- [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md): estructura del código, razones técnicas y límites.
