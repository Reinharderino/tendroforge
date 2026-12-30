!> Lo que genera `type, json`, `handler` y `try`, ejecutado.
program test_typed_json
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, check_text, finish
  use orders, only: item_t, order_t, register_orders, tree_t
  use tendroforge_app, only: app_t
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_json, only: json_parse, to_json
  implicit none

  character(len=*), parameter :: MINIMAL = '"clienteNombre":"Ana","numero":9007199254740993,"total":0.1,"envio":{"calle":"Ñ 1"}'
  type(app_t) :: app

  call register_orders(app)
  call test_read()
  call test_round_trip()
  call test_errors()
  call test_http()
  call test_sizes()
  call finish()

contains

  subroutine test_read()
    type(order_t) :: order
    type(error_t), allocatable :: error
    call json_parse('{'//MINIMAL//',"items":[{"nombre":"pan"},{"nombre":"té","cantidad":3}],"etiquetas":["x","y z "],'// &
                    '"codigos":[1,-2],"medidas":[1.5],"marcas":[true,false],"descuento":5,"otro":{"se":"ignora"}}', order, error)
    call check('lee el objeto', .not. allocated(error))
    if (allocated(error)) then
      call check(error%message, .false.)
      return
    end if
    call check_text('clave con mayusculas', order%clienteNombre, 'Ana')
    call check('entero de 64 bits', order%numero == 9007199254740993_int64)
    call check_text('objeto anidado', order%envio%calle, 'Ñ 1')
    call check('lista', size(order%items) == 2)
    call check('valor por defecto si falta', order%items(1)%cantidad == 1 .and. order%items(2)%cantidad == 3)
    call check('opcional presente', order%descuento == 5)
    call check('opcional ausente', .not. allocated(order%mesa) .and. .not. allocated(order%nota) .and. &
               .not. allocated(order%facturacion) .and. .not. allocated(order%extras))
    call check_text('lista de textos', order%etiquetas(2)%text, 'y z ')
    call check('listas simples', order%codigos(2) == -2 .and. order%marcas(1) .and. .not. order%marcas(2))
  end subroutine test_read

  subroutine test_round_trip()
    type(order_t) :: order
    type(tree_t) :: tree
    type(item_t) :: item, none(0)
    type(error_t), allocatable :: error
    character(len=:), allocatable :: first
    character(len=*), parameter :: LEAVES = '{"valor":1,"hijos":[{"valor":2,"hijos":null},{"valor":3,"hijos":[]}]}'

    call json_parse('{'//MINIMAL//',"items":[]}', order, error)
    first = to_json(order)
    call check_text('escribe todos los campos, null si faltan', first, '{'// &
      '"clienteNombre":"Ana","nota":null,"numero":9007199254740993,"total":0.1,"pagado":false,"descuento":null,"mesa":null,'// &
      '"propina":null,"regalo":null,"envio":{"calle":"Ñ 1"},"facturacion":null,"items":[],"extras":null,"etiquetas":null,'// &
      '"codigos":null,"medidas":null,"marcas":null}')
    call json_parse(first, order, error)
    call check_text('leer y escribir da lo mismo', to_json(order), first)
    call json_parse(LEAVES, tree, error)
    call check_text('tipo recursivo', to_json(tree), LEAVES)
    call json_parse('{"valor":7}', tree, error)
    call check_text('reusar la variable no deja restos', to_json(tree), '{"valor":7,"hijos":null}')
    call json_parse('{"nombre":"a","cantidad":9}', item, error)
    call json_parse('{"nombre":"b"}', item, error)
    call check('ni el valor anterior', item%cantidad == 1)
    call check_text('lista vacia', to_json(none), '[]')
    item%nombre = '"'//achar(10)//'<'
    call check_text('escapa', to_json(item), '{"nombre":"\"\u000A<","cantidad":1}')
  end subroutine test_round_trip

  subroutine expect_error(name, text, code, fragment)
    character(len=*), intent(in) :: name, text, code, fragment
    type(order_t) :: order
    type(error_t), allocatable :: error
    call json_parse(text, order, error)
    call check(name//' falla', allocated(error))
    if (.not. allocated(error)) return
    call check_text(name//' codigo', error%code, code)
    call check(name//' dice ['//fragment//'] | '//error%message, index(error%message, fragment) > 0)
  end subroutine expect_error

  subroutine test_errors()
    character(len=*), parameter :: WITH_ITEMS = '{'//MINIMAL//',"items":['
    call expect_error('falta un campo', '{"numero":1}', 'json.missing', '/clienteNombre')
    call expect_error('null en obligatorio', '{"clienteNombre":null}', 'json.wrong_type', '/clienteNombre')
    call expect_error('dentro de una lista', WITH_ITEMS//'{"nombre":"a"},{"nombre":1}]}', 'json.wrong_type', '/items/1/nombre')
    call expect_error('falta dentro de una lista', WITH_ITEMS//'{}]}', 'json.missing', '/items/0/nombre')
    call expect_error('elemento que no es objeto', WITH_ITEMS//'3]}', 'json.wrong_type', '/items/0')
    call expect_error('no trunca', WITH_ITEMS//'{"nombre":"a","cantidad":1.5}]}', 'json.wrong_type', '/items/0/cantidad')
    call expect_error('no desborda', WITH_ITEMS//'{"nombre":"a","cantidad":3000000000}]}', 'json.wrong_type', '32 bits')
    call expect_error('null no es el valor por defecto', WITH_ITEMS//'{"nombre":"a","cantidad":null}]}', 'json.wrong_type', &
                      '/items/0/cantidad')
    call expect_error('lista con otro tipo', WITH_ITEMS//'],"codigos":[1,"2"]}', 'json.wrong_type', '/codigos/1')
    call expect_error('opcional de otro tipo', WITH_ITEMS//'],"mesa":"x"}', 'json.wrong_type', '/mesa')
    call expect_error('real desbordado', '{"clienteNombre":"a","numero":1,"total":1e999}', 'json.wrong_type', '/total')
    call expect_error('la raiz no es objeto', '[]', 'json.wrong_type', 'un objeto')
    call expect_error('JSON roto', '{', 'json.invalid', 'posición')
  end subroutine test_errors

  subroutine send(method, target, body, status, fragment, content_type)
    character(len=*), intent(in) :: method, target, body, fragment
    integer, intent(in) :: status
    character(len=*), intent(in), optional :: content_type
    type(request_t) :: request
    type(response_t) :: response
    character(len=4) :: got
    request = new_request(method, target, body)
    if (present(content_type)) then
      call request%add_header('Content-Type', content_type)
    else
      call request%add_header('Content-Type', 'application/json')
    end if
    call app%handle(request, response)
    write (got, '(i0)') response%status
    call check(method//' '//target//' | '//got//response%body, response%status == status .and. index(response%body, fragment) > 0)
  end subroutine send

  subroutine test_http()
    character(len=*), parameter :: GOOD = '{'//MINIMAL//',"items":[{"nombre":"pan"}]}'
    call send('POST', '/pedidos', GOOD, 201, '"pagado":true')
    call send('POST', '/pedidos', '{', 400, 'inválido')
    call send('POST', '/pedidos', '{}', 422, 'clienteNombre')
    call send('POST', '/pedidos', GOOD, 415, 'application/json', 'text/plain')
    call send('POST', '/pedidos', '{'//MINIMAL//',"items":[{"nombre":"pan","cantidad":0}]}', 422, 'positiva')
    call send('POST', '/pedidos/manual', GOOD, 200, '"pagado":true')
    call send('POST', '/pedidos/manual', '{'//MINIMAL//',"items":[{"nombre":"pan","cantidad":0}]}', 422, 'positiva')
    call send('GET', '/pedidos?limite=4', '', 200, '[{"nombre":"a \"b\"","cantidad":4},{"nombre":"ñ","cantidad":1}]')
    call send('GET', '/pedidos?limite=x', '', 400, 'limite')
    call send('GET', '/fijo', '', 200, 'hola')
    call send('GET', '/anonimo', '', 202, '{"texto":"ñ \"x\" ","fijo":"fijo","entero":-1,"largo":9007199254740993,'// &
              '"real":1.5,"simple":0.1,"logico":true,"sinTexto":null,"sinNumero":null,"sinLista":null,"sinObjeto":null,'// &
              '"sinObjetos":null,"numeros":[1,2],"reales":[0.5],"logicos":[true,false],"etiquetas":["uno",""],'// &
              '"objeto":{"nombre":"c","cantidad":1},"objetos":[{"nombre":"a","cantidad":1},{"nombre":"b","cantidad":1}],'// &
              '"vacios":[],"con-guion":{"anidado":{"hondo":2},"nada":{}}}')
  end subroutine test_http

  !> Una lista larga cuesta lo que mide: con punteros, 100.000 elementos serían 5.000 millones de pasos.
  subroutine test_sizes()
    integer, parameter :: TOTAL = 100000
    type(tree_t) :: tree
    type(error_t), allocatable :: error
    character(len=:), allocatable :: text
    integer :: i, used
    integer(int64) :: start, finish_at, rate

    allocate (character(len=12*TOTAL + 40) :: text)
    text(:23) = '{"valor":0,"hijos":[   '
    used = 23
    do i = 1, TOTAL
      text(used + 1:used + 12) = '{"valor":1},'
      used = used + 12
    end do
    text(used:used + 1) = ']}'
    call system_clock(start, rate)
    call json_parse(text(:used + 1), tree, error)
    call check('lista larga', .not. allocated(error))
    if (allocated(error)) return
    call check('completa', size(tree%hijos) == TOTAL)
    call check('se escribe completa', len(to_json(tree)) > 20*TOTAL)
    call system_clock(finish_at)
    call check('en tiempo proporcional', (finish_at - start)/rate < 20)
  end subroutine test_sizes

end program test_typed_json
