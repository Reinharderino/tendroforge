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
| 2. PostgreSQL: consultas parametrizadas, transacciones, migraciones, varios procesos | Propuesta, por confirmar |
| 3. Sistema base: usuarios, roles, permisos, sesiones, CSRF, OAuth | Pendiente |
| 4. Un CRUD completo a mano, como referencia | Pendiente |
| 5. Generador: `new app` y `scaffold <tabla>` | Pendiente |

## Qué funciona hoy

- Rutas con parámetros, middleware, formularios y errores en `application/problem+json`.
- Configuración por variables de entorno `TENDROFORGE_*`, logs JSON y sondas de salud.
- Apagado ordenado al recibir SIGTERM.
- App de ejemplo en `examples/hola`, con un módulo separado en dominio y HTTP.

## Qué se comprobó

- 87 comprobaciones del framework, el test del módulo de ejemplo y 30 de punta a punta: todas pasan.
- Sin fugas de memoria en 160 peticiones con valgrind (medido antes del cambio de nombre).
- Unas 32.000 peticiones por segundo con un "hola mundo" en el entorno de desarrollo, no en srv1
  (también antes del cambio de nombre).
- El contenedor corre sin root, con disco de solo lectura y sin privilegios.

## Qué falta comprobar

- Construir con la imagen oficial `ubuntu:24.04`; se usó una base equivalente.
- La prueba en srv1.
- Despliegue real en Kubernetes y ECS, ejecución de la CI y arquitectura ARM.

## Decisiones tomadas

| Tema | Decisión |
|---|---|
| Nombre | TendroForge |
| Servidor | Embebido, con libmicrohttpd; el TLS lo termina el balanceador |
| Primera base de datos | PostgreSQL |
| Despliegue | Una imagen por monolito, para Kubernetes o ECS |

Propuesto y aún por validar: liboauth2 para OAuth, HTML desde el servidor con htmx para el frontend, y
código generado en archivos separados de los escritos a mano.

## Pendiente de decidir

- Licencia del proyecto.
- Revisión de marca antes de publicar: existen "Tendro" (Noruega) y "Tenderforge", ambos de software.

## Límite principal

Cada proceso atiende una petición a la vez: una lenta bloquea a las demás, incluidas las sondas.
Está previsto resolverlo en la etapa 2.

## Dónde seguir

- [README.md](README.md): cómo ejecutarlo, configurarlo y desplegarlo.
- [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md): estructura del código, razones técnicas y límites.
