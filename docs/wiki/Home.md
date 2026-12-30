TendroForge es un framework web en Fortran para construir monolitos modulares y desplegarlos como un contenedor. Trae servidor
HTTP, PostgreSQL, usuarios y permisos, y un lenguaje corto (`.f90f`) que se traduce a Fortran al compilar.

```f90f
handler mostrar
  type(producto_t) :: producto
  integer(int64) :: id
  id = request%int('id')                                          ! si no es un número, 404
  producto = db%one('select * from productos where id = $1', id)  ! si no existe, 404
  call response%json(producto)
end handler mostrar
```

## Por dónde empezar

| Quiero | Página |
|---|---|
| Instalarlo y hacer mi primera API | [Primeros pasos](Primeros-pasos) |
| Leer peticiones y responder | [Handlers](Handlers) |
| Consultar PostgreSQL y migrar | [Base de datos](Base-de-datos) |
| Generar API y páginas desde una tabla | [CRUD desde una tabla](CRUD-desde-una-tabla) |
| Interfaces, tipos sellados y `match` | [Contratos](Contratos) |
| Login, roles y permisos | [Usuarios y permisos](Usuarios-y-permisos) |
| Llevarlo a producción | [Despliegue](Despliegue) |
| Entender un error de `forge` o de gfortran | [Problemas frecuentes](Problemas-frecuentes) |

## Referencia

- [Glosario](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md): cada palabra del lenguaje, con su gramática.
- [README](https://github.com/Reinharderino/tendroforge/blob/main/README.md): todas las variables de configuración y la API de usuarios, OIDC y clientes.
- [Arquitectura](https://github.com/Reinharderino/tendroforge/blob/main/docs/ARCHITECTURE.md): cómo está hecho por dentro, y por qué.
- [Resumen](https://github.com/Reinharderino/tendroforge/blob/main/RESUMEN.md): qué está terminado y qué falta.

Demo en vivo: <https://forge.tendrolapio.cl>.
