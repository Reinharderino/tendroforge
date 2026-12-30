TendroForge usa PostgreSQL. La conexión sale de `DATABASE_URL`, y `call use_database(app, config, error)` en `main` la abre.

## Consultar

| Escribe | Obtiene |
|---|---|
| `lista = db%query(sql, a, b)` | Todas las filas, en una lista de objetos |
| `objeto = db%one(sql, a)` | La primera fila; sin filas, responde 404 |
| `n = db%value(sql, a)` | Un valor suelto |
| `call db%run(sql, a)` | Ejecuta; `n = db%run(sql, a)` dice cuántas filas cambió |

Los valores van aparte del SQL, como `$1`, `$2`..., así que no hay dónde inyectar.

```f90f
handler resumen
  type(producto_t), allocatable :: baratos(:)
  integer :: total
  baratos = db%query('select * from productos where precio < $1 order by nombre', 1000)
  total = db%value('select count(*) from productos')
  call response%json(total=total, baratos=baratos)
end handler resumen
```

La columna `precio_total` llena el campo `precioTotal`. Si una columna puede ser `NULL`, declara el campo `optional`.

## Sin escribir SQL

```f90f
handler buscar
  type(producto_t), allocatable :: encontrados(:)
  encontrados = db%query(from(productos)%where(p => p%precio > minimo)%order_by(p => p%nombre)%take(20))
  call response%json(encontrados)
end handler buscar
```

## Transacciones

```f90f
handler transferir
  try call db_begin()
  call db%run('update cuentas set saldo = saldo - $1 where id = $2', monto, origen)
  call db%run('update cuentas set saldo = saldo + $1 where id = $2', monto, destino)
  try call db_commit()
  response%status = 204
end handler transferir
```

Si algo falla en medio, se revierte todo. `db_begin` y `db_commit` se importan en el módulo, con `use tendroforge`.

## Migraciones

Archivos `NNNN_nombre.sql` en `migrations/`. Se aplican al arrancar, en orden, cada uno en su transacción. Dos réplicas no migran a la
vez. Una migración ya aplicada **no se edita**: la app se niega a arrancar. Agrega otra que la corrija.

Más detalle: [base de datos](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md#base-de-datos) y [consultas](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md#consultas).
