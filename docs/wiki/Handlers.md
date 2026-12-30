Un `handler` atiende una petición. Siempre recibe `request` y `response`, sin declararlos. Vive en un módulo, y los `use` van en
el módulo, no dentro del handler.

## Leer

| Escribe | Lee | Si falla |
|---|---|---|
| `datos = request%json()` | El cuerpo JSON, a un `type, json` | 400, 415 o 422 |
| `datos = request%form()` | Un formulario HTML, al mismo tipo | 400, 415 o 422 |
| `id = request%int('id')` | Un parámetro de la ruta o la query string | 404 en la ruta, 400 en la query |
| `n = request%int('limite', 20)` | Lo mismo, con valor por defecto | 400 si no es un entero |

También están `request%real`, `request%logical` y `request%text`.

```f90f
module pedidos_http
  implicit none

  type, json :: item_t
    character(len=:), allocatable :: nombre
    integer :: cantidad = 1                          ! si falta, vale 1
  end type item_t

  type, json :: pedido_t
    character(len=:), allocatable :: cliente         ! obligatorio
    character(len=:), allocatable, optional :: nota  ! puede faltar
    type(item_t), allocatable :: items(:)
  end type pedido_t

contains

  handler crear
    type(pedido_t) :: pedido
    pedido = request%json()
    try call guardar(pedido)
    call response%json(pedido, 201)
  end handler crear
end module pedidos_http
```

## Responder

```f90f
handler ejemplos
  call response%json(id=7, estado='creado', cliente=json(nombre='Ana', activo=.true.), 201)
end handler ejemplos
```

Los argumentos con nombre arman el objeto. El último, sin nombre, es el estado HTTP. También hay `response%html(texto)` y
`response%redirect(ruta)`.

## Errores

`try call` llama a un procedimiento que devuelve `error`. Si falla, el handler responde y termina; en un procedimiento con un argumento
`error`, se lo pasa a quien llamó. Tus reglas fallan con un código y un mensaje, y eso responde 422:

```f90f
subroutine guardar(cantidad, error)
  use tendroforge, only: error_t, fail
  integer, intent(in) :: cantidad
  type(error_t), allocatable, intent(out) :: error
  if (cantidad < 1) then
    call fail(error, 'pedido.vacio', 'El pedido no tiene productos')
    return
  end if
  call db%run('insert into pedidos (cantidad) values ($1)', cantidad)
end subroutine guardar
```

Para mostrar el error dentro de una página en vez de responder JSON, no uses `try`: recibe `error` y decide tú.

Más detalle: [handlers y errores](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md#handlers-y-errores), [parámetros y
formularios](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md#parámetros-y-formularios) y [JSON](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md#json).
