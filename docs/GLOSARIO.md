# Glosario del lenguaje `.f90f`

Un archivo `.f90f` es Fortran con seis extensiones: **handlers** (`handler`, `try`, `request%...()`), **tipos JSON**
(`type, json`), **base de datos** (`db%query(...)`), **contratos** (`interface`, `sealed`, `match`), **consultas** (`from(...)%where(...)`) y **entidades** (`entity ... end entity`). `forge build` las traduce a Fortran
antes de compilar; el resto del archivo pasa intacto. Este documento define cada palabra que agregan.

> Las pruebas de `forge` comprueban este archivo: cada palabra del lenguaje debe tener su entrada, no
> puede haber entradas de palabras que no existen, y todos los ejemplos `f90f` se traducen de verdad.

- [Índice de palabras](#índice-de-palabras)
- [Conceptos](#conceptos)
- [Handlers y errores](#handlers-y-errores)
- [Parámetros y formularios](#parámetros-y-formularios)
- [JSON](#json)
- [Base de datos](#base-de-datos)
- [Contratos y tipos sellados](#contratos-y-tipos-sellados)
- [Entidades](#entidades): [estructura](#estructura), [operaciones](#operaciones), [acceso](#acceso),
  [listado](#listado), [columnas](#columnas), [auditoría y ganchos](#auditoría-y-ganchos),
  [páginas](#páginas)
- [Consultas](#consultas)
- [Tipos](#tipos)
- [Qué se genera](#qué-se-genera)
- [La API que resulta](#la-api-que-resulta)
- [Comandos](#comandos)
- [Formato de `schema.snapshot`](#formato-de-schemasnapshot)
- [Gramática](#gramática)
- [Límites](#límites)

## Índice de palabras

| Palabra | Dónde | En una línea |
|---|---|---|
| [`handler`](#handler) | módulo | Una subrutina que atiende una petición |
| [`try`](#try) | procedimiento | Llama, y si falla responde o propaga el error |
| [`int`](#int) | petición | Parámetro entero |
| [`real`](#real) | petición | Parámetro real |
| [`logical`](#logical) | petición | Parámetro verdadero o falso |
| [`text`](#text) | petición | Parámetro de texto |
| [`form`](#form) | petición | Lee un formulario a un tipo |
| [`json`](#json) | `type`, petición y respuesta | Lee JSON a un tipo, lo escribe, o arma un objeto nuevo |
| [`optional`](#optional) | campo de `type, json` | El campo puede faltar |
| [`query`](#query) | `db` | Consulta que llena una lista de objetos |
| [`one`](#one) | `db` | Consulta que llena un objeto, o responde 404 |
| [`value`](#value) | `db` | Consulta que da un valor suelto |
| [`run`](#run) | `db` | Ejecuta un `insert`, `update` o `delete` |
| [`interface`](#interface) | `type` | Contrato: qué procedimientos debe tener un tipo |
| [`implements`](#implements) | `type` | El tipo promete cumplir uno o varios contratos |
| [`sealed`](#sealed) | `type` y `procedure` | Nadie lo extiende fuera de su módulo, o nadie lo redefine |
| [`match`](#match) | procedimiento | Un caso por tipo, y tienen que estar todos |
| [`entity`](#entity) | archivo | Abre el bloque que expone una tabla |
| [`path`](#path) | entidad | Ruta base de la API |
| [`list`](#list) | entidad | `GET` de varias filas, por páginas |
| [`show`](#show) | entidad | `GET` de una fila |
| [`create`](#create) | entidad | `POST` de una fila nueva |
| [`update`](#update) | entidad | `PATCH` de los campos enviados |
| [`delete`](#delete) | entidad | `DELETE` de una fila |
| [`permission`](#permission) | operación | Exige un permiso |
| [`authenticated`](#authenticated) | operación | Exige haber iniciado sesión |
| [`public`](#public) | operación | No exige nada |
| [`page`](#page) | `list` | Tamaño normal y máximo de página |
| [`filter`](#filter) | entidad | Columnas por las que se puede filtrar |
| [`search`](#search) | entidad | Columnas en las que busca `?q=` |
| [`order_by`](#order_by) | entidad y consulta | Orden de las filas |
| [`ascending`](#ascending) | `order_by` | De menor a mayor |
| [`descending`](#descending) | `order_by` | De mayor a menor |
| [`readonly`](#readonly) | entidad | Columnas que se muestran y no se escriben |
| [`hidden`](#hidden) | entidad | Columnas que la API no menciona |
| [`audit`](#audit) | entidad | Registra cada cambio |
| [`hook`](#hook) | entidad | Declara reglas propias en Fortran |
| [`validate`](#validate) | `hook` | Aprueba o rechaza una fila |
| [`before_create`](#before_create) | `hook` | Corre antes de insertar |
| [`before_update`](#before_update) | `hook` | Corre antes de modificar |
| [`before_delete`](#before_delete) | `hook` | Corre antes de borrar |
| [`pages`](#pages) | entidad | Genera páginas HTML además de la API |
| [`title`](#title) | páginas | Título de las páginas |
| [`label`](#label) | páginas | Nombre visible de una columna |
| [`columns`](#columns) | páginas | Columnas de la tabla, y su orden |
| [`reference`](#reference) | páginas | Elige una clave foránea por su texto |
| [`modules`](#modules) | archivo | La lista de módulos de la app, escrita por `forge build` |
| [`from`](#from) | consulta | Tabla que se consulta |
| [`where`](#where) | consulta | Condición |
| [`select`](#select) | consulta | Columnas que se traen |
| [`take`](#take) | consulta | Máximo de filas |
| [`skip`](#skip) | consulta | Filas que se saltan |

## Conceptos

| Término | Significado |
|---|---|
| **Entidad** | Una tabla vista desde la API: qué operaciones admite, quién puede usarlas y qué columnas muestra. No describe la tabla; eso ya lo hace la base |
| **Snapshot** | `schema.snapshot`: tablas, columnas y tipos, leídos de las migraciones y guardados como texto en el repositorio. Permite traducir sin una base de datos |
| **Traducir** o **transpilar** | Convertir un `.f90f` en un `.f90` equivalente. Ocurre al compilar; en ejecución no hay intérprete |
| **Código generado** | El `.f90` resultante. Se guarda en el repositorio y nunca se edita: se cambia el `.f90f` y se regenera |
| **Operación** | `list`, `show`, `create`, `update` o `delete`. La que no se declara no existe: responde 405 o 404 |
| **Acceso** | Quién puede usar una operación. Es obligatorio declararlo, para que nada quede público por olvido |
| **Fila** (`<tabla>_row_t`) | Tipo Fortran con un campo por columna. Un campo sin asignar es `NULL` |
| **Clave** | La clave primaria: una columna entera o `uuid` cuyo valor genera la base |
| **Gancho** | Procedimiento propio que el código generado llama en un momento fijo. Se escribe en un submódulo, así regenerar nunca lo toca |
| **Marco** | El HTML que rodea a una página: cabecera, navegación y estilos. Uno para todas las entidades |
| **Referencia** | Clave foránea que se muestra y se elige por el texto de la fila a la que apunta |
| **Propagar** | Devolver a quien llamó el error que dio una llamada, y terminar ahí |
| **Lambda** | `p => p%precio > 10`. `p` representa a la tabla y solo sirve para nombrar columnas |
| **Cláusula** | Lo que sigue a una operación en su misma línea, separado por espacios: `list public page(20, 100)` |
| **Marca de línea** | `# 12 "productos.f90f"` en el `.f90`. Hace que gfortran señale los errores en el archivo que escribiste |

## Handlers y errores

Fortran no tiene excepciones: los procedimientos devuelven el fallo en un argumento `error`. Estas dos palabras evitan
escribir a mano la revisión de cada uno.

#### `handler`

Una subrutina que atiende una petición. `request` y `response` ya están declarados.

```f90f
handler mostrar_saludo
  call response%text('Hola, '//request%param('nombre'))
end handler mostrar_saludo
```

Equivale a `subroutine mostrar_saludo(request, response)`, y se registra igual: `call app%get('/hola/{nombre}', mostrar_saludo)`.
Dentro no se escriben `use` ni `implicit none`: van al comienzo del módulo.

#### `try`

`try call x(...)` hace la llamada y, si falla, termina el procedimiento:

- **En un handler**, responde el error. El estado sale de su código, según [esta tabla](#la-api-que-resulta).
- **En un procedimiento con un argumento `type(error_t), allocatable, intent(out)`**, lo propaga.

```f90f
handler crear
  type(pedido_t) :: pedido
  pedido = request%json()
  try call guardar(pedido)
  call response%json(pedido, 201)
end handler crear
```

```f90f
subroutine guardar(pedido, error)
  type(pedido_t), intent(in) :: pedido
  type(error_t), allocatable, intent(out) :: error
  try call revisar(pedido)
  try call insertar(pedido)
end subroutine guardar
```

- El procedimiento llamado debe tener un argumento que se llame `error`. `try` lo agrega: no lo escribas.
- Funciona también en una `subroutine` escrita a mano que reciba un `request_t` y un `response_t`, como un middleware.
- No va en la misma línea que un `if`. Usa `if (...) then`.
- Para tratar un error de otra forma, llama sin `try` y revisa `error` tú mismo.
- Si había una transacción abierta, se revierte al terminar la petición.

```f90f error
subroutine sin_donde_avisar()
  try call guardar()
end subroutine sin_donde_avisar
```

## Parámetros y formularios

`x = request%int('id')` y sus hermanas buscan el parámetro primero en la ruta (`/productos/{id}`) y después en la query string
(`?id=3`). Si falla, pasa lo mismo que con [`try`](#try):

| Caso | Responde |
|---|---|
| Falta, o vino en blanco, y no hay valor por defecto | 400 |
| Tiene otra forma, en la query string | 400 |
| Tiene otra forma, en la ruta | 404: esa dirección no existe |

El segundo argumento es el valor por defecto. Son sentencias completas: no se pueden usar dentro de otra expresión.

#### `int`

Sirve para `integer` y para `integer(int64)`.

```f90f
handler mostrar
  integer(int64) :: id
  integer :: limite
  id = request%int('id')
  limite = request%int('limite', 20)
  call response%json(id=id, limite=limite)
end handler mostrar
```

#### `real`

Para `real(real64)`.

```f90f
handler buscar
  real(real64) :: maximo
  maximo = request%real('max', 1000)
  call response%json(max=maximo)
end handler buscar
```

#### `logical`

Acepta `true`, `false`, `1`, `0`, `on` y `off`.

```f90f
handler listar
  logical :: activos
  activos = request%logical('activos', .true.)
  call response%json(activos=activos)
end handler listar
```

#### `text`

Para `character(len=:), allocatable`.

```f90f
handler buscar
  character(len=:), allocatable :: texto
  texto = request%text('q', '')
  call response%json(q=texto)
end handler buscar
```

#### `form`

Lee un formulario HTML a un [`type, json`](#json): el mismo tipo sirve para los dos.

```f90f
handler guardar
  type(cliente_t) :: cliente
  cliente = request%form()
  try call insertar(cliente)
  call response%redirect('/clientes')
end handler guardar
```

- El `name` de cada `<input>` es el nombre del campo.
- Un campo en blanco es como uno que falta: usa su valor por defecto, queda sin asignar si es `optional`, o responde 422.
- Una casilla sin marcar no se envía: decláralo `logical :: acepta = .false.`.
- Los objetos y las listas del tipo no se llenan desde un formulario.
- Para mostrar el error en la misma página en vez de responder JSON, usa `call request%read_form(cliente, error)`.

## JSON

#### `json`

Tiene tres usos. En un tipo, hace que se pueda leer de JSON y escribir a JSON:

```f90f
module pedidos
  use, intrinsic :: iso_fortran_env, only: real64
  use tendroforge
  implicit none

  type, json :: item_t
    character(len=:), allocatable :: nombre
    integer :: cantidad = 1
  end type item_t

  type, json :: pedido_t
    character(len=:), allocatable :: cliente
    real(real64) :: total
    type(item_t), allocatable :: items(:)
  end type pedido_t
end module pedidos
```

En una petición, `x = request%json()` lee el cuerpo a una variable de uno de esos tipos. Si el cuerpo no sirve, el handler
responde el error y termina, igual que con [`try`](#try): 415 si no es `application/json`, 400 si está mal formado y 422 si
falta un campo o es de otro tipo.

```f90f
handler crear
  type(pedido_t) :: pedido
  pedido = request%json()
  call response%json(pedido, 201)
end handler crear
```

Con argumentos con nombre, arma un objeto nuevo sin declarar un tipo:

```f90f
handler crear
  type(pedido_t) :: pedido
  pedido = request%json()
  call response%json(id=pedido%id, estado='creado', total=pedido%total, 201)
end handler crear
```

```f90f
handler resumen
  call response%json(cliente=json(nombre=nombre, 'user-id'=id), items=items, etiquetas=['a', 'b'])
end handler resumen
```

- Admite los campos que quieras, de estos tipos: números, textos, `logical`, `string_t`, objetos `type, json`, otro `json(...)`, y
  listas de cualquiera de ellos. Uno sin asignar sale `null`.
- En `response%json(...)`, un último argumento sin nombre es el estado. Sin él, es 200.
- Fuera de una respuesta es una expresión: `texto = to_json(json(id=1))`. `json()` es `{}`.
- La clave conserva las mayúsculas. Si no es un nombre válido en Fortran, va entre comillas.
- Si el primer argumento no lleva nombre, no se toca: `response%json(pedido, 201)` sigue respondiendo el objeto.
- Un valor de otro tipo (una fecha propia, un tipo sin `json`, una matriz) detiene el programa al ejecutarse, con el nombre del campo:
  el compilador no puede detectarlo.
- Los textos de largo fijo se escriben con sus espacios finales. Usa `trim`.

```f90f error
handler repetido
  call response%json(id=1, id=2)
end handler repetido
```

Úsalo para respuestas cortas. Si la misma forma se repite, o hay que leerla, conviene un `type, json`: ahí el compilador revisa los
nombres.

Para el resto:

| Quiero | Escribo |
|---|---|
| Responder un objeto nuevo | `call response%json(id=1, nombre=n)` |
| Responder un objeto con su tipo, o una lista | `call response%json(pedido)`, `call response%json(pedidos)` |
| Leer un texto cualquiera, como la respuesta de otra API | `try call json_parse(texto, pedido)` |
| Obtener el texto | `texto = to_json(pedido)` |
| Leer campos sueltos, sin declarar un tipo | `try call request%read_json(doc)`, con `type(json_t) :: doc`, y `try call doc%get_text('/items/0/nombre', nombre)` |

Reglas de los tipos:

- El tipo va en la parte de declaraciones de un módulo, y solo lleva campos. Admite `public` o `private`.
- La clave JSON es el nombre del campo tal como está escrito, con sus mayúsculas: `precioTotal`. Fortran no las distingue al
  usarlo.
- Todo campo es obligatorio, salvo que tenga [`optional`](#optional) o un valor por defecto (`integer :: cantidad = 1`).
- Las claves del JSON que el tipo no declara se ignoran.
- Un error dice dónde está: `Falta el campo "/items/1/nombre"`.
- Campos admitidos: `integer`, `integer(int64)`, `real(real64)`, `logical`, `character(len=:), allocatable`, otros `type, json`, y
  listas `(:)` de cualquiera de ellos. Una lista de textos es `type(string_t), allocatable :: etiquetas(:)`.

```f90f error
module medidas
  type, json :: medida_t
    real :: alto
  end type medida_t
end module medidas
```

#### `optional`

El campo puede faltar o venir `null`. Queda sin asignar, así que se consulta con `allocated`. Al escribirlo sale `null`.

```f90f
module clientes
  type, json :: cliente_t
    character(len=:), allocatable :: nombre
    character(len=:), allocatable, optional :: telefono
    integer, optional :: edad
  end type cliente_t
end module clientes
```

No hace falta escribir `allocatable`: `optional` lo implica. No se combina con un valor por defecto, que ya hace optativo al campo
(pero no admite `null`).

## Base de datos

`db%` ejecuta SQL y llena variables. Lo que sigue al texto son los valores de `$1`, `$2`..., todos los que hagan falta: viajan como
parámetros, así que no hay dónde inyectar. Uno sin asignar va como `NULL`. Si algo falla, pasa lo mismo que con [`try`](#try).

Los objetos son de un [`type, json`](#json), y cada columna llena el campo de su nombre:

- `precio_total` llena el campo `precioTotal`, y también `precio_total`.
- Las columnas sin campo se ignoran.
- Un campo obligatorio sin columna, o con `NULL`, es un error del programa: responde 500 y el log dice cuál. Si puede ser `NULL`,
  declara el campo `optional`.
- Un `timestamptz` llega a un campo de texto en formato RFC 3339.
- Los objetos y las listas del tipo no salen de una fila: la lista queda vacía, para llenarla con otra consulta.

#### `query`

Llena una lista. Sin filas, queda vacía.

```f90f
handler listar
  type(producto_t), allocatable :: productos(:)
  productos = db%query('select * from productos where precio <= $1 and activo = $2 order by nombre', maximo, .true.)
  call response%json(productos)
end handler listar
```

En vez de SQL admite una [consulta](#consultas), escrita ahí mismo o en un `query_t`:

```f90f
handler baratos
  type(producto_t), allocatable :: baratos(:)
  baratos = db%query(from(productos)%where(p => p%precio <= maximo)%order_by(p => p%nombre)%take(20))
  call response%json(baratos)
end handler baratos
```

#### `one`

Llena un objeto con la primera fila. Sin filas, responde 404. Si no encontrar nada es normal, usa `query` y mira el largo de la lista.

```f90f
handler pedido
  type(pedido_t) :: pedido
  integer(int64) :: id
  id = request%int('id')
  pedido = db%one('select id, cliente from pedidos where id = $1', id)
  pedido%items = db%query('select nombre, cantidad from items where pedido_id = $1', id)
  call response%json(pedido)
end handler pedido
```

#### `value`

La primera columna de la primera fila, a un `integer`, `integer(int64)`, `real(real64)`, `logical` o texto. Un `NULL` deja el texto sin
asignar, y para los demás es un error: usa `coalesce`.

```f90f
handler contar
  integer :: total
  total = db%value('select count(*) from productos where activo = $1', .true.)
  call response%json(total=total)
end handler contar
```

#### `run`

Ejecuta sin leer filas. Con `call` solo ejecuta; asignado a un `integer`, dice cuántas filas cambió.

```f90f
subroutine archivar(dias, cambiados, error)
  integer, intent(in) :: dias
  integer, intent(out) :: cambiados
  type(error_t), allocatable, intent(out) :: error
  cambiados = db%run('update pedidos set archivado = true where creado < now() - make_interval(days => $1)', dias)
  call db%run('insert into historial(evento) values ($1)', 'archivado')
end subroutine archivar
```

Para que varias sentencias valgan juntas, van entre `try call db_begin()` y `try call db_commit()`. Si algo falla en medio, se revierte
todo.

## Contratos y tipos sellados

Funcionan como los tipos de TypeScript sobre JavaScript: `forge build` lee todos los archivos bajo la ruta que le das, comprueba las
reglas y genera Fortran corriente, donde no queda rastro de ellas. Un incumplimiento es un error con su archivo y su línea:

```
pagos.f90f:12: tarjeta_t no cumple pago_t: falta cobrar(monto, recibo)
pagos.f90f:40: match no cubre todos los casos de pago_t: falta efectivo_t
otro.f90:4: efectivo_t es sealed: solo se puede extender en su módulo, pagos
```

#### `interface`

Los procedimientos que debe tener un tipo. No se escribe `self`: `forge` lo agrega, con `intent(inout)` en una `subroutine` e
`intent(in)` en una `function`. Si necesitas otro, declara `self` como primer argumento.

```f90f
module pagos
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none

  type, interface :: pago_t
    subroutine cobrar(monto, recibo)
      real(real64), intent(in) :: monto
      character(len=:), allocatable, intent(out) :: recibo
    end subroutine cobrar

    integer function cuotas()
    end function cuotas
  end type pago_t
end module pagos
```

- Va en la parte de declaraciones de un módulo y solo lleva `subroutine` y `function`, sin campos.
- Puede ampliar otra: `type, interface, extends(pago_t) :: pago_con_cuotas_t`.
- Una variable que acepta cualquiera que la cumpla se declara `class(pago_t)`, y `call pago%cobrar(...)` llama al del tipo real.

#### `implements`

El tipo promete cumplir los contratos que nombra. Se comprueba que tenga cada procedimiento, propio o heredado, y que coincidan el
nombre, el tipo y los atributos de cada argumento, y el resultado.

```f90f
module formas
  implicit none

  type, interface :: con_area_t
    real function area()
    end function area
  end type con_area_t

  type, interface :: con_nombre_t
    function nombre() result(texto)
      character(len=:), allocatable :: texto
    end function nombre
  end type con_nombre_t

  type, implements(con_area_t, con_nombre_t) :: cuadrado_t
    real :: lado = 1
  contains
    procedure :: area => area_cuadrado
    procedure :: nombre => nombre_cuadrado
  end type cuadrado_t

contains

  real function area_cuadrado(self)
    class(cuadrado_t), intent(in) :: self
    area_cuadrado = self%lado**2
  end function area_cuadrado

  function nombre_cuadrado(self) result(texto)
    class(cuadrado_t), intent(in) :: self
    character(len=:), allocatable :: texto
    texto = 'cuadrado'
  end function nombre_cuadrado
end module formas
```

- **El orden importa.** Fortran tiene herencia simple: solo la primera interfaz se puede usar como `class(con_area_t)`. Las demás se
  comprueban y no dejan nada en el Fortran generado. Si el tipo ya tiene `extends(...)`, eso vale para todas.
- Un tipo `abstract` puede dejar procedimientos pendientes para quien lo extienda.
- Un `type, json` no lleva procedimientos, así que no puede cumplir una interfaz.

#### `sealed`

En un tipo o una interfaz: solo se puede extender o implementar **en su mismo módulo**, submódulos incluidos. Un tipo sellado sin hijos
en su módulo queda cerrado del todo, como en C#. En un procedimiento: quien herede no puede redefinirlo.

```f90f
module cuentas
  implicit none

  type, sealed :: saldo_t
    integer :: centavos = 0
  contains
    procedure, sealed :: abonar
  end type saldo_t

contains

  subroutine abonar(self, centavos)
    class(saldo_t), intent(inout) :: self
    integer, intent(in) :: centavos
    self%centavos = self%centavos + centavos
  end subroutine abonar
end module cuentas
```

- Se combina con lo demás: `type, interface, sealed`, `type, abstract, sealed`, `type, json, sealed`, `type, sealed, implements(x_t)`.
- También se revisan los `.f90` corrientes que estén bajo la ruta de `forge build`.
- Las funciones de un módulo no llevan `sealed`: en Fortran ya no se pueden redefinir. Para esconderlas está `private`.

#### `match`

Elige según el tipo real, y obliga a cubrir todos los que existen. Si mañana agregas otro medio de pago, `forge build` señala cada
`match` que hay que completar.

```f90f
module cobros
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none

  type, abstract, sealed :: medio_t
  end type medio_t
  type, extends(medio_t) :: tarjeta_t
    character(len=:), allocatable :: numero
  end type tarjeta_t
  type, extends(medio_t) :: efectivo_t
    real(real64) :: recibido = 0
  end type efectivo_t

contains

  function describir(medio) result(texto)
    class(medio_t), intent(in) :: medio
    character(len=:), allocatable :: texto
    match (medio)
      type is (tarjeta_t)
        texto = 'tarjeta '//medio%numero
      type is (efectivo_t)
        texto = 'efectivo'
    end match
  end function describir
end module cobros
```

Este no se traduce, porque falta `efectivo_t`:

```f90f error
module cobros
  type, abstract, sealed :: medio_t
  end type medio_t
  type, extends(medio_t) :: tarjeta_t
  end type tarjeta_t
  type, extends(medio_t) :: efectivo_t
  end type efectivo_t
contains
  subroutine mostrar(medio)
    class(medio_t), intent(in) :: medio
    match (medio)
      type is (tarjeta_t)
        print *, 'tarjeta'
    end match
  end subroutine mostrar
end module cobros
```

- `type is` cubre ese tipo exacto; `class is`, ese y sus hijos; `class default`, el resto.
- Si el tipo no es `sealed`, puede haber otros que `forge` no ve, y entonces exige `class default`.
- Un componente se nombra igual que en `select type`: `match (medio => pedido%medio)`.
- La variable debe estar asignada: si no, el programa termina con `match: tipo no previsto`.

## Entidades

El bloque va solo en la línea que lo abre y en la que lo cierra. Dentro, cada sentencia ocupa una línea;
`&` la continúa y `!` comenta, como en Fortran. Las mayúsculas no importan. El orden tampoco, salvo que
`filter`, `search` y `order_by` van después de `list`.

### Estructura

#### `entity`

Abre el bloque de una tabla del snapshot y `end entity` lo cierra. Repetir el nombre al cerrar es optativo,
pero si se escribe debe coincidir.

```f90f
entity productos
  path('/api/productos')
  list public
end entity productos
```

- La tabla necesita una clave primaria de una sola columna, entera o `uuid`, que genere la base
  (`GENERATED ... AS IDENTITY`, `serial` o un `DEFAULT`).
- Hace falta al menos una operación.
- `entity` no es palabra reservada fuera de esta forma: una variable `entity` sigue siendo válida.

#### `path`

Ruta base, obligatoria. `list` y `create` responden en ella; `show`, `update` y `delete`, en `<ruta>/{id}`.

```f90f
entity productos
  path('/api/productos')
  show public
end entity
```

Empieza con `/` y solo lleva letras, dígitos, `/`, `-`, `_` y `.`. Va entre comillas simples o dobles.

### Operaciones

#### `list`

`GET <ruta>`: devuelve filas por páginas. Admite [`page`](#page).

```f90f
entity productos
  path('/api/productos')
  list permission('catalogo.ver') page(20, 100)
end entity
```

#### `show`

`GET <ruta>/{id}`: devuelve una fila, o 404.

```f90f
entity productos
  path('/api/productos')
  show authenticated
end entity
```

#### `create`

`POST <ruta>` con un objeto JSON. Responde 201, la fila completa y `Location`.

```f90f
entity productos
  path('/api/productos')
  create permission('catalogo.editar')
end entity
```

Son obligatorias las columnas `NOT NULL` sin `DEFAULT`. Si una de ellas está en `readonly` o `hidden` y no hay
`hook(before_create)` que la asigne, `forge build` lo rechaza: esa operación nunca funcionaría.

```f90f error
entity productos
  path('/api/productos')
  create public
  readonly(nombre)
end entity
```

#### `update`

`PATCH <ruta>/{id}`: cambia solo los campos enviados. `null` deja el campo en `NULL`, si la columna lo admite.
Responde 200 con la fila completa.

```f90f
entity productos
  path('/api/productos')
  update permission('catalogo.editar')
end entity
```

#### `delete`

`DELETE <ruta>/{id}`: responde 204, 404 si no existe, o 409 si otra tabla la usa.

```f90f
entity productos
  path('/api/productos')
  delete permission('catalogo.editar')
end entity
```

### Acceso

Cada operación lleva exactamente una de estas tres cláusulas.

#### `permission`

Exige un permiso, que el usuario recibe por sus roles o el cliente de API por los suyos. Sin sesión
responde 401; sin el permiso, 403.

```f90f
entity productos
  path('/api/productos')
  list permission('catalogo.ver')
end entity
```

`use_admin` registra el permiso en el catálogo al arrancar. El nombre lleva letras, dígitos, `.`, `-` y `_`.

#### `authenticated`

Basta con haber iniciado sesión.

```f90f
entity productos
  path('/api/productos')
  list authenticated
end entity
```

#### `public`

Sin control de acceso. Hay que escribirlo: omitir el acceso es un error, no un permiso abierto.

```f90f
entity productos
  path('/api/productos')
  list public
end entity
```

```f90f error
entity productos
  path('/api/productos')
  list
end entity
```

### Listado

#### `page`

`page(normal, máximo)`: filas por página si no se pide `?limit=`, y el tope de `?limit=`. Pedir más responde
400. Sin esta cláusula vale `page(20, 100)`.

```f90f
entity productos
  path('/api/productos')
  list public page(10, 50)
end entity
```

#### `filter`

Columnas por las que se puede filtrar por igualdad: `?categoria_id=3&activo=true`. Varios filtros se suman (Y).
Un valor de otro tipo responde 400; uno vacío (`?activo=`) es como no filtrar.

```f90f
entity productos
  path('/api/productos')
  list public
  filter(categoria_id, activo)
end entity
```

Una columna oculta no se puede filtrar, porque probando valores se descubriría su contenido. Tampoco se admiten
columnas llamadas `q`, `limit`, `offset` o `aviso`.

```f90f error
entity productos
  path('/api/productos')
  list public
  hidden(costo)
  filter(costo)
end entity
```

#### `search`

Columnas de texto en las que busca `?q=`: basta con que una lo contenga, sin distinguir mayúsculas. Los
caracteres `%` y `_` se buscan tal cual.

```f90f
entity productos
  path('/api/productos')
  list public
  search(nombre, descripcion)
end entity
```

No usa un índice por sí sola: en tablas grandes conviene uno de trigramas (`pg_trgm`).

#### `order_by`

Orden de las filas, por una columna y, si se quiere, su sentido. Se puede repetir: la segunda desempata a la
primera. En una entidad la clave se agrega siempre al final, para que las páginas no repitan ni salten filas.

```f90f
entity productos
  path('/api/productos')
  list public
  order_by(categoria_id)
  order_by(precio, descending)
end entity
```

En una consulta recibe una lambda:

```f90f
q = from(productos)%order_by(p => p%precio, descending)
```

#### `ascending`

De menor a mayor. Es lo normal, así que rara vez hace falta escribirlo.

```f90f
q = from(productos)%order_by(p => p%nombre, ascending)
```

#### `descending`

De mayor a menor.

```f90f
q = from(productos)%order_by(p => p%creado_en, descending)
```

### Columnas

Sin declarar nada, toda columna se muestra y se puede escribir, salvo la clave y las que calcula la base.

| | Sale en las respuestas | El cliente la escribe | La ven los ganchos |
|---|---|---|---|
| Sin declarar | sí | sí | sí |
| `readonly` | sí | no: 422 | sí, y pueden asignarla |
| `hidden` | no | no: 422 | sí, y pueden asignarla |

#### `readonly`

El cliente la ve pero no la escribe. La llenan la base (`DEFAULT`) o un gancho.

```f90f
entity productos
  path('/api/productos')
  list public
  create authenticated
  readonly(creado_por, creado_en)
end entity
```

#### `hidden`

No aparece en las respuestas, ni se acepta, ni se puede filtrar. Es también la forma de dejar fuera una columna de un
[tipo sin soporte](#tipos).

```f90f
entity productos
  path('/api/productos')
  list public
  hidden(costo)
end entity
```

La clave no se puede ocultar.

### Auditoría y ganchos

#### `audit`

Registra en `tf_audit_log` cada cambio que se completó, como `productos.creado`, `productos.modificado` o
`productos.borrado`, con el usuario, la IP y el id.

```f90f
entity productos
  path('/api/productos')
  delete permission('catalogo.editar')
  audit
end entity
```

#### `hook`

Declara qué reglas propias existen. El módulo generado define sus interfaces, y tú las implementas en un
submódulo de `<tabla>_entity`. Si falta una, el enlazado falla.

```f90f
entity productos
  path('/api/productos')
  create public
  update public
  delete public
  hook(validate, before_create)
  hook(before_update, before_delete)
end entity
```

```fortran
submodule(productos_entity) productos_rules
  implicit none
contains
  module subroutine productos_validate(row, error)
    type(productos_row_t), intent(in) :: row
    type(error_t), allocatable, intent(out) :: error
    if (len_trim(row%nombre) == 0) call fail(error, 'productos.nombre_vacio', 'El nombre no puede estar vacío')
  end subroutine productos_validate
end submodule productos_rules
```

- Para rechazar, asigna `error` con `fail`. Responde 422 con ese mensaje; con el código `entity.forbidden`, 403.
- El submódulo hereda lo que importa el módulo (`fail`, `error_t`, `request_t`...). No lo importes otra vez.
- Un campo que admite nulos puede llegar sin asignar: consulta `allocated(row%campo)` antes de usarlo. En
  `validate`, al crear, eso incluye a las columnas con `DEFAULT` que el cliente no envió.
- Los ganchos `before_*` y el cambio comparten transacción: si el gancho escribe en otra tabla y algo falla, se
  revierte todo.

El ejemplo completo está en `examples/hola/src/catalog/productos_rules.f90`.

#### `validate`

`<tabla>_validate(row, error)`. Corre al crear y al modificar, después de `before_create` o `before_update`, con la
fila como quedaría. No puede cambiarla. Las reglas que la base pueda imponer (`CHECK`, `UNIQUE`) van mejor en una
migración, porque valen para cualquier programa que escriba en la tabla.

```f90f
entity productos
  path('/api/productos')
  create public
  hook(validate)
end entity
```

#### `before_create`

`<tabla>_before_create(request, row, error)`. Corre antes de insertar y puede asignar campos, incluidos los `readonly` y
los `hidden`: el autor, por ejemplo. Un campo obligatorio que el cliente sí puede escribir se exige antes de llegar aquí.

```f90f
entity productos
  path('/api/productos')
  create authenticated
  readonly(creado_por)
  hook(before_create)
end entity
```

#### `before_update`

`<tabla>_before_update(request, row, error)`. Recibe la fila con los cambios ya aplicados. De lo que asigne, se guardan
los campos `readonly` y `hidden`, y los que envió el cliente; otros campos no se guardan.

```f90f
entity productos
  path('/api/productos')
  update authenticated
  readonly(stock)
  hook(before_update)
end entity
```

#### `before_delete`

`<tabla>_before_delete(request, row, error)`. Recibe la fila que se va a borrar, sin poder cambiarla.

```f90f
entity productos
  path('/api/productos')
  delete authenticated
  hook(before_delete)
end entity
```

### Páginas

Las páginas son HTML hecho en el servidor, sin JavaScript. Usan las mismas rutinas que la API para guardar y borrar,
así que valen los mismos permisos, reglas, ganchos y auditoría.

#### `pages`

Ruta base de las páginas, distinta de `path`. Necesita `list`. Solo existen las páginas de las operaciones declaradas, y
cada una exige el acceso de la suya:

| Página | Operación |
|---|---|
| `<ruta>`: tabla, filtros, búsqueda y páginas | `list` |
| `<ruta>/nuevo`: formulario de alta | `create` |
| `<ruta>/{id}`: formulario de edición | `update` |
| `<ruta>/{id}/borrar`: confirmación de borrado | `delete` |

```f90f
entity productos
  path('/api/productos')
  list permission('catalogo.ver')
  create permission('catalogo.editar')
  update permission('catalogo.editar')
  delete permission('catalogo.editar')
  pages('/productos')
end entity
```

- Un campo vacío se guarda como `NULL`. Si la columna no admite nulos pide completarlo, salvo que tenga un `DEFAULT` y se esté
  creando.
- Si algo se rechaza, el formulario vuelve con el motivo y con lo que se había escrito.
- Los formularios llevan el token CSRF de la sesión. Los enlaces a editar y borrar aparecen solo si el usuario puede usarlos.
- Sin sesión, una página protegida responde 401 en JSON, igual que `/admin`; no redirige al login.
- El marco por defecto usa el tema del framework, así que la app debe llamar a `use_assets`. Para poner el tuyo, llama a
  `set_page_layout(mi_marco)` en `main`; vale para todas las entidades.

```fortran
function mi_marco(request, title, content) result(html)
  type(request_t), intent(in) :: request
  character(len=*), intent(in) :: title, content   ! title sin escapar; content ya es HTML
  character(len=:), allocatable :: html
  html = '<!doctype html><title>'//html_escape(title)//'</title><main>'//content//'</main>'
end function mi_marco
```

```f90f error
entity productos
  path('/api/productos')
  show public
  pages('/productos')
end entity
```

#### `title`

Título de las páginas. Sin él, se usa el nombre de la tabla: `lista_precios` se lee "Lista precios".

```f90f
entity productos
  path('/api/productos')
  list public
  pages('/productos')
  title('Catálogo')
end entity
```

#### `label`

Nombre visible de una columna en la tabla, los formularios y sus mensajes. Sin él, se usa el de la columna: `creado_en` se lee
"Creado en". No cambia nada en la API.

```f90f
entity productos
  path('/api/productos')
  list public
  pages('/productos')
  label(precio, 'Precio de venta')
end entity
```

#### `columns`

Qué columnas lleva la tabla, y en qué orden. Sin declararlo van todas las visibles. No afecta a los formularios ni a la API.

```f90f
entity productos
  path('/api/productos')
  list public
  pages('/productos')
  columns(nombre, precio, stock)
end entity
```

#### `reference`

`reference(columna, texto)`: para una clave foránea, los formularios y el filtro muestran una lista con el texto de la otra tabla,
y la tabla muestra ese texto en vez del número.

```f90f
entity productos
  path('/api/productos')
  list public
  create public
  pages('/productos')
  reference(categoria_id, nombre)
end entity
```

- La columna debe ser una clave foránea hacia una tabla de la app, y el texto, una columna de texto de ella.
- Quien puede ver la página ve esos textos, aunque no tenga permiso sobre la otra tabla.
- Con más de 500 filas en la otra tabla, el campo pasa a pedir el identificador.

```f90f error
entity productos
  path('/api/productos')
  list public
  pages('/productos')
  reference(precio, nombre)
end entity
```

## Módulos de la app

#### `modules`

Declara el módulo que une la app con `host_t`. `forge build` lo escribe: revisa todos los archivos bajo el directorio del
`.f90f` que lo contiene, y por cada `register_x(app)` y cada tipo concreto que extienda `service_t` agrega la llamada
correspondiente a `wire_modules(host)`.

```f90f
module saludos
  use tendroforge, only: app_t
  implicit none
  private
  public :: register_saludos
contains
  subroutine register_saludos(app)
    type(app_t), intent(inout) :: app
    call app%get('/', mostrar)
  end subroutine register_saludos
end module saludos

modules app_modules
```

El `main` queda así, y no vuelve a cambiar cuando se agrega un módulo:

```fortran
type(host_t), target :: host
call host%defaults()
call wire_modules(host)
call host%run()
```

- Un `register_x(app)` es una subrutina pública de un solo argumento, `app`. `entity x` cuenta como `register_x`.
- Un servicio es un tipo concreto que extiende `service_t` y se puede construir sin argumentos (`x_t()`).
- Servicios de otro paquete se agregan a mano con `host%use`: `forge` solo mira el directorio de la app.
- Si no hay nada que registrar bajo ese directorio, es un error: un `modules` vacío casi siempre es un directorio equivocado.
- `modules` no es palabra reservada fuera de esta forma.

## Consultas

Una consulta es una asignación cuyo lado derecho empieza con `from(...)`. El destino es una variable `type(query_t)`,
que después se ejecuta con [`db%query(q)`](#query) o con `db_fetch(q, result, error)`. Los valores son variables Fortran corrientes y viajan como
parámetros SQL: no hay texto donde inyectar.

```f90f
q = from(productos) &
      %where(p => p%precio > minimo .and. p%nombre == busqueda) &
      %order_by(p => p%precio, descending) &
      %select(p => [p%nombre, p%precio]) &
      %take(20) &
      %skip(pagina*20)
```

[`order_by`](#order_by), [`ascending`](#ascending) y [`descending`](#descending) están en [Listado](#listado).

#### `from`

Tabla que se consulta: una variable de un tipo que extiende `table_t`. Las entidades ya la generan (`use productos_entity,
only: productos`). Está reservado: en un `.f90f`, `a = from(b)` siempre es una consulta.

```f90f
q = from(productos)
```

#### `where`

Condición, como lambda. Admite `==`, `/=`, `<`, `<=`, `>`, `>=`, `.and.`, `.or.`, `.not.`, y `is_null`, `is_not_null`, `like` e
`ilike`. Repetirlo suma condiciones (Y).

```f90f
q = from(productos)%where(p => p%precio >= minimo .or. is_null(p%precio))%where(p => p%activo == visible)
```

#### `select`

Columnas que se traen, entre corchetes; hasta 16. Sin `select` se traen todas.

```f90f
q = from(productos)%select(p => [p%id, p%nombre])
```

#### `take`

Máximo de filas (`LIMIT`).

```f90f
q = from(productos)%take(10)
```

#### `skip`

Filas que se saltan antes de empezar (`OFFSET`). Úsalo con `order_by`: sin un orden, PostgreSQL puede devolver las filas en
cualquier secuencia.

```f90f
q = from(productos)%order_by(p => p%id)%take(10)%skip(30)
```

## Tipos

| PostgreSQL | Snapshot | Campo Fortran | JSON |
|---|---|---|---|
| `text`, `varchar(n)`, `char(n)` | igual | `character(len=:)` | texto; `n` se mide en caracteres |
| `smallint`, `integer` | igual | `integer` | número entero |
| `bigint` | igual | `integer(int64)` | número entero |
| `real`, `double precision` | `real`, `double` | `real(real64)` | número; `NaN` e infinito salen como `null` |
| `numeric(p, s)` | igual | `character(len=:)` | **texto**: `"10.50"`, para no perder exactitud |
| `boolean` | igual | `logical` | `true` o `false` |
| `date` | igual | `character(len=:)` | texto, `"2026-12-30"` |
| `timestamptz` | igual | `character(len=:)` | texto RFC 3339, `"2026-12-30T13:09:00-03:00"` |
| `timestamp` | igual | `character(len=:)` | texto sin zona, `"2026-12-30T13:09:00"` |
| `uuid` | igual | `character(len=:)` | texto |
| Cualquier otro (`jsonb`, arreglos, enumerados...) | su nombre | ninguno | sin soporte: hay que declararlo `hidden` |

Todos los campos son `allocatable`. JavaScript redondea los enteros de más de 2⁵³: si un `bigint` puede llegar ahí, el
cliente debe leerlo con cuidado.

## Qué se genera

De `entity productos` en `productos.f90f` sale `productos.f90`, con el módulo `productos_entity`:

| Nombre | Qué es |
|---|---|
| `register_productos(app)` | Registra las rutas. `wire_modules` (ver [`modules`](#modules)) lo llama por ti |
| `productos` | La tabla, para consultas propias |
| `init_productos()` | Prepara `productos`. Ya lo hace `register_productos`; hace falta solo si se consulta sin registrar las rutas |
| `productos_t` | Tipo de la tabla, con sus columnas |
| `productos_row_t` | Tipo de una fila |
| `productos_validate`, `productos_before_create`... | Interfaces de los ganchos declarados |
| `connect_list`, `connect_get`, `connect_create`, `connect_update`, `connect_delete` | Los handlers Connect, que reutilizan las mismas rutinas del REST (`fetch_rows`, `find_row`, `read_row`, `insert_row`, `change_row`, `remove_row`); no se llaman a mano |
| `row_proto`, `row_connect_json` | La fila en protobuf binario y en proto3-JSON |

Una columna llamada `init` o `column` lleva un guion bajo en Fortran (`row%init_`), porque `table_t` ya usa esos nombres. En
JSON y en SQL conserva el suyo.

De cada `entity` sale también `productos.proto`, junto al `.f90f`: un mensaje `ProductosRow` de proto3 con las columnas que
la API expone (las `hidden` no salen), para que un cliente genere su código con sus propias herramientas. `numeric` va como
`string`, `timestamptz` como `google.protobuf.Timestamp`, lo que admite nulo como `optional`, y los números de campo salen
del snapshot, así que cambiar la tabla no rompe a los clientes ya compilados: una columna borrada queda `reserved`. El
paquete es el `name` del `fpm.toml` más cercano, con `.v1`. `forge build --check` lo comprueba como al resto de lo generado.

Según las operaciones que la entidad declare, el `.proto` trae además los mensajes de petición y de respuesta y el servicio
`<Tabla>Service` con `rpc List`, `Get`, `Create`, `Update` y `Delete`, y el módulo generado los sirve como Connect en
`POST /<paquete>.v1.<Tabla>Service/<método>`, con el permiso de la operación correspondiente. Los campos de `Create` y `Update` son
los que la entidad deja escribir, con presencia explícita; `Update` agrega `repeated string clear_fields = 1000` para dejar campos
en NULL. Ver [Servidor Connect](../README.md#servidor-connect-para-clientes-tipados).
## La API que resulta

`list` responde:

```json
{"items": [{"id": 1, "nombre": "Pan"}], "limit": 20, "offset": 0, "has_more": false}
```

Los errores van en `application/problem+json`. La tabla vale también para `try` y `request%json()`; cualquier código que no
esté en ella, como los de tus reglas, responde 422 con su mensaje:

| Estado | Cuándo |
|---|---|
| 400 | JSON o formulario mal formado, o un parámetro que falta o no vale (`limit`, `offset`, un filtro...) |
| 401, 403 | Sin sesión, credenciales incorrectas, o sin permiso; también un gancho que falla con `entity.forbidden` |
| 404 | No existe, o el id no tiene la forma de la clave |
| 405 | Operación que la entidad no declara |
| 409 | Valor repetido (`UNIQUE`), referencia inexistente, fila en uso, o un email ya registrado |
| 415 | El cuerpo no es `application/json`, o no es un formulario |
| 422 | Campo faltante, de otro tipo, demasiado largo o que no se puede escribir; un `CHECK`; una regla propia |
| 429 | Demasiados intentos de login |
| 503 | La base no responde o tardó demasiado |

Los mensajes de la base van al log y nunca al cliente. Un campo desconocido se rechaza en vez de ignorarse.

## Comandos

Se corren desde `tools/forge`, con `fpm run forge -- <comando>`.

| Comando | Qué hace |
|---|---|
| `schema [app...]` | Aplica `app/migrations` en un esquema temporal de `DATABASE_URL`, escribe `app/schema.snapshot` y borra el esquema |
| `build [rutas...]` | Traduce cada `.f90f` al `.f90` de al lado, con el `schema.snapshot` más cercano hacia arriba |
| `transpile` | Nombre anterior de `build` |
| `new app <nombre> [--path ruta]` | Crea `./nombre`: `fpm.toml`, `app/main.f90` con el host, `src/app.f90f` con `modules`, una primera ruta, `migrations/`, una prueba, un README y un `Dockerfile` independiente (imagen sin root con las fuentes del framework). Con `--path` la dependencia de TendroForge es local; sin él, la de GitHub. No toca un directorio que ya exista |
| `dev [app]` | Traduce, compila y corre la app, y repite cada vez que cambia un `.f90f`, `.f90`, `.sql`, `.toml` o `schema.snapshot`. Si algo falla, la versión anterior sigue sirviendo y el error queda a la vista. Ctrl-C detiene la app y sale |
| `--check` | Con `schema` o `build`: no escribe y falla si algo está desfasado. Lo usa la CI |

Al cambiar una tabla: agrega la migración, corre `schema`, corre `build` y compila. Usa una base de desarrollo: una
migración que nombre otro esquema (`public.x`) actuaría sobre él.

## Formato de `schema.snapshot`

Lo escribe `forge schema`; no se edita. Una línea por columna, para que un cambio se lea bien en un diff. Los números de `field` se conservan entre corridas: `forge schema` lee el snapshot anterior y solo asigna los de columnas nuevas.

```
version 1

table productos
  column id bigint not_null generated primary_key field 1
  column categoria_id bigint references(categorias.id) field 7
  reserved 9 costo
```

| Palabra | Significado |
|---|---|
| `version 1` | Versión del formato |
| `table` | Empieza una tabla. Las del framework (`tf_*`) no se incluyen |
| `column` | Nombre y tipo de una columna |
| `not_null` | No admite nulos |
| `default` | Tiene un valor por defecto: no es obligatoria al crear |
| `generated` | La genera la base (identidad, `serial` o calculada): no se escribe |
| `primary_key` | Es parte de la clave primaria |
| `references(tabla.columna)` | Clave foránea de una columna |
| `field N` | Número de campo del `.proto`. Una columna nueva toma el siguiente; no depende de la posición ni se reutiliza |
| `reserved N nombre` | Una columna que se borró: su número queda reservado para siempre |

## Gramática

`{x}` es cero o más veces, `[x]` es optativo, y lo que va entre comillas es literal.

```
handler     = "handler" nombre NL { sentencia_fortran NL } "end" "handler" [nombre]
intento     = "try" "call" procedimiento [ "(" argumentos ")" ]
objeto      = "json" "(" [ clave "=" expresion { "," clave "=" expresion } ] ")"
respuesta   = "response" "%" "json" "(" clave "=" expresion { "," clave "=" expresion } [ "," estado ] ")"
clave       = nombre | texto
lectura     = destino "=" "request" "%" ( "json" | "form" ) "(" ")"
            | destino "=" "request" "%" ( "int" | "real" | "logical" | "text" ) "(" nombre [ "," por_defecto ] ")"
base        = destino "=" "db" "%" ( "query" | "one" | "value" | "run" ) "(" fuente { "," parametro } ")"
            | "call" "db" "%" "run" "(" sql { "," parametro } ")"
tipo_json   = "type" "," "json" { "," ("sealed" | "public" | "private") } "::" nombre NL { campo NL } "end" "type" [nombre]
campo       = tipo { "," ("allocatable" | "optional") } "::" nombre [ "(:)" | "=" valor ] { "," nombre [ ... ] }

entidad     = "entity" tabla NL { sentencia NL } "end" "entity" [tabla]
sentencia   = "path" "(" texto ")"
            | operacion { clausula }
            | ("filter" | "search" | "readonly" | "hidden") "(" columna { "," columna } ")"
            | "order_by" "(" columna [ "," sentido ] ")"
            | "hook" "(" gancho { "," gancho } ")"
            | "audit"
            | ("pages" | "title") "(" texto ")"
            | "label" "(" columna "," texto ")"
            | "columns" "(" columna { "," columna } ")"
            | "reference" "(" columna "," columna ")"
operacion   = "list" | "show" | "create" | "update" | "delete"
clausula    = "permission" "(" texto ")" | "authenticated" | "public" | "page" "(" entero "," entero ")"
sentido     = "ascending" | "descending"
gancho      = "validate" | "before_create" | "before_update" | "before_delete"

interfaz    = "type" "," "interface" { "," ( "sealed" | "extends" "(" nombre ")" | "public" | "private" ) } "::" nombre NL
              { firma NL { declaracion NL } "end" [ "subroutine" | "function" ] NL } "end" "type" [nombre]
tipo        = "type" { "," ( "sealed" | "implements" "(" nombre { "," nombre } ")" | atributo_fortran ) } "::" nombre
sellado     = "procedure" "," "sealed" { "," atributo_fortran } "::" enlaces
match       = "match" "(" [ nombre "=>" ] variable ")" NL
              { ( "type" "is" | "class" "is" ) "(" nombre ")" NL { sentencia_fortran NL } | "class" "default" NL ... }
              "end" "match"

consulta    = destino "=" "from" "(" tabla ")" { "%" metodo }
metodo      = "where" "(" lambda ")"
            | "order_by" "(" lambda [ "," sentido ] ")"
            | "select" "(" nombre "=>" "[" columnas "]" ")"
            | ("take" | "skip") "(" expresion ")"
lambda      = nombre "=>" expresion
```

## Límites

- `sealed`, `implements` y `match` valen para lo que está bajo la ruta de `forge build`: córrelo desde la raíz del proyecto. Otro
  proyecto que use el Fortran generado puede extender un tipo sellado, porque allí ya no queda rastro.
- La variable de un `match` tiene que estar declarada en el mismo archivo; si no, usa `select type`.
- Una clave JSON que no sea un nombre de Fortran válido (`user-id`, `2x`) no se puede poner en un `type, json`: hay que leerla
  suelta con `json_t`. Para escribirla, `json('user-id'=id)`.
- El cuerpo de una petición no puede ser una lista al leerlo con `request%json()`: envuélvela en un objeto.
- Una entidad por tabla. En la API no hay relaciones anidadas: `categoria_id` sale como número, no como objeto.
- Los filtros son solo por igualdad. Para rangos u otras condiciones, escribe una ruta propia con una consulta.
- `list` no informa el total de filas, solo si hay más.
- En las páginas, un `timestamptz` se edita como texto: el control de fecha y hora de HTML no maneja zonas horarias.
- Dos `PATCH` simultáneos a campos distintos conviven; al mismo campo, queda el último.
- No hay claves compuestas ni de texto libre.
- La tabla no puede llamarse como algo que el código generado usa (`request`, `row`, `error`...); `forge build` lo avisa.
