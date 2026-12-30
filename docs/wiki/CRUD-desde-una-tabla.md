Un bloque `entity` genera la API JSON de una tabla y, si quieres, sus páginas HTML. Las columnas salen de tus migraciones.

```f90f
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
  pages('/productos')
  reference(categoria_id, nombre)
end entity productos
```

## Pasos

1. Escribe la migración que crea la tabla.
2. Guarda el bloque en un `.f90f`.
3. Desde `tools/forge`, genera el esquema y el código:

   ```sh
   fpm run forge -- schema /ruta/a/tu/app   # migraciones -> schema.snapshot (usa DATABASE_URL)
   fpm run forge -- build /ruta/a/tu/app    # .f90f -> .f90 (no necesita base)
   ```

4. En `main`, `use productos_entity, only: register_productos` y `call register_productos(app)`.

Al cambiar la tabla, agrega una migración y repite el paso 3. `schema` trabaja en un esquema temporal que borra al terminar; aun así, usa
una base de desarrollo.

## Lo que obtienes

| Ruta | Qué hace |
|---|---|
| `GET /api/productos?q=pan&activo=true&limit=20` | Lista, con búsqueda, filtros y páginas |
| `GET`, `PATCH` y `DELETE /api/productos/7` | Una fila |
| `POST /api/productos` | Crea, con todas las validaciones de la tabla |
| `/productos` | Lista, alta, edición y borrado en HTML, sin JavaScript |

## Reglas propias

`hook(validate, before_create)` declara ganchos que escribes en un submódulo aparte: regenerar no los toca. Hay un ejemplo completo en
[examples/hola/src/catalog](https://github.com/Reinharderino/tendroforge/tree/main/examples/hola/src/catalog).

Más detalle: [entidades](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md#entidades).
