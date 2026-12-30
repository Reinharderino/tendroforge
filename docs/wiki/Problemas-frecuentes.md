## Al traducir

**`desfasado: x.f90 (corre forge build)`.** Cambiaste un `.f90f` y no lo tradujiste, o editaste el `.f90` generado. Corre `forge build` y
guarda los dos archivos en git.

**`un bloque entity necesita schema.snapshot`.** Corre `forge schema` en la app primero.

**`no se conoce la interfaz x_t`.** Falta su `use`, o corriste `forge build` sobre un solo archivo. Córrelo desde la raíz del proyecto.

**`try necesita estar en un handler...`.** `try` y `db%` tienen que saber qué hacer con el error. Agrega al procedimiento un argumento
`type(error_t), allocatable, intent(out) :: error`.

**`... va solo a la derecha del =`.** `request%int('id') + 1` no se puede: primero `id = request%int('id')`, y usa `id` después.

## Al compilar

**El error señala una línea del `.f90f`.** Es a propósito: los archivos generados llevan marcas de línea. Corrige ahí.

**`Symbol 'int64' ... has no IMPLICIT type`.** Falta `use, intrinsic :: iso_fortran_env, only: int64`.

**`USE statement ... cannot follow data declaration`.** Pusiste un `use` dentro de un `handler`. Llévalo al módulo.

**Valgrind informa fugas con `[a, b]`.** gfortran 13 y 14 pierden memoria con constructores de arreglos de tipos con componentes
allocatable. Llena el arreglo elemento por elemento.

## Al arrancar

**Una migración aplicada cambió.** No se editan: deshaz el cambio y agrega otra migración.

**La app termina si la base no responde.** Es a propósito cuando `DATABASE_URL` está definida: no atiende con un esquema desconocido.

## Al ejecutar

**500 con `db.unexpected_null` en el log.** La columna trajo `NULL` y el campo es obligatorio: decláralo `optional`.

**500 con `db.missing_column`.** La consulta no trae una columna para ese campo. El mensaje dice cuál.

**403 en un `POST` con sesión.** Falta el token CSRF en `X-CSRF-Token` o `_csrf`, o `Origin` es de otro sitio que no está en
`CORS_ORIGINS`.

**415.** El cliente no envió `Content-Type: application/json`.

¿Otra cosa? Abre un [issue](https://github.com/Reinharderino/tendroforge/issues).
