!> La capa Connect sin base de datos: el mensaje de entrada en JSON y en binario, los errores y el proto3-JSON de salida.
program test_connect
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use checks, only: check, check_text, finish
  use tendroforge_connect, only: connect_add, connect_decode, connect_fail, connect_inner_request, connect_rest_body
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_protobuf, only: pb_writer_t
  implicit none

  character(len=*), parameter :: NAMES(5) = [character(len=10) :: 'limit', 'offset', 'q', 'categoria', 'activo']
  character(len=:), allocatable :: members, text, empty, absent  ! del programa: el compilador avisa en falso dentro de la subrutina
  integer, parameter :: NUMBERS(5) = [1, 2, 3, 4, 5]
  character(len=*), parameter :: KINDS(5) = [character(len=6) :: 'int32', 'int32', 'string', 'int64', 'bool']

  call test_json_input()
  call test_binary_input()
  call test_content_type()
  call test_rest_body()
  call test_errors()
  call test_output()
  call finish()

contains

  function call_with(media, body, v, b, e) result(ok)
    character(len=*), intent(in) :: media, body
    type(pair_list_t), intent(out) :: v
    logical, intent(out) :: b
    type(error_t), allocatable, intent(out) :: e
    logical :: ok
    type(request_t) :: request

    request = new_request('POST', '/hola.v1.ProductosService/List', body)
    if (len(media) > 0) call request%add_header('Content-Type', media)
    call connect_decode(request, NAMES, NUMBERS, KINDS, v, b, e)
    ok = .not. allocated(e)
  end function call_with

  subroutine test_json_input()
    type(pair_list_t) :: v
    type(error_t), allocatable :: e
    logical :: b

    call check('json válido', call_with('application/json', '{"limit": 5, "offset": "10", "q": "caf\u00e9", ' // &
                                        '"categoria": "9007199254740993", "activo": true}', v, b, e))
    call check('responde en JSON', .not. b)
    call check_text('un número queda como texto', v%get('limit'), '5')
    call check_text('un entero escrito como texto se conserva', v%get('offset'), '10')
    call check_text('un texto con escapes se decodifica', v%get('q'), 'café')
    call check_text('un int64 por encima de 2^53 no pierde precisión', v%get('categoria'), '9007199254740993')
    call check_text('un booleano', v%get('activo'), 'true')

    call check('un campo desconocido se ignora', call_with('application/json', '{"limit": 5, "otro": [1, 2]}', v, b, e))
    call check_text('y los conocidos se leen', v%get('limit'), '5')
    call check('un null equivale a ausente', call_with('application/json', '{"limit": null, "q": null}', v, b, e) .and. &
               .not. v%has('limit') .and. .not. v%has('q'))
    call check('sin cuerpo, el mensaje está vacío', call_with('application/json', '', v, b, e) .and. v%count() == 0)
    call check('un cuerpo de espacios también', call_with('application/json', '   ', v, b, e) .and. v%count() == 0)

    call check('un texto donde va un entero con decimales', .not. call_with('application/json', '{"limit": 1.5}', v, b, e))
    call check('con el motivo', allocated(e))
    if (allocated(e)) call check_text('código connect.invalid', e%code, 'connect.invalid')
    call check('un entero donde va un texto', .not. call_with('application/json', '{"q": 5}', v, b, e))
    call check('un texto donde va un booleano', .not. call_with('application/json', '{"activo": "si"}', v, b, e))
    call check('una lista no es un mensaje', .not. call_with('application/json', '[1]', v, b, e))
    call check('JSON roto', .not. call_with('application/json', '{"limit": ', v, b, e))
    call check('clave duplicada', .not. call_with('application/json', '{"q": "a", "q": "b"}', v, b, e))
  end subroutine test_json_input

  subroutine test_binary_input()
    type(pair_list_t) :: v
    type(error_t), allocatable :: e
    type(pb_writer_t) :: w, other
    logical :: b

    call w%int32(1, 25)
    call w%int32(2, 50)
    call w%string(3, 'café')
    call w%int64(4, 9007199254740993_int64)
    call w%bool(5, .true.)
    call check('binario válido', call_with('application/proto', w%contents(), v, b, e))
    call check('responde en binario', b)
    call check_text('int32', v%get('limit'), '25')
    call check_text('segundo int32', v%get('offset'), '50')
    call check_text('texto', v%get('q'), 'café')
    call check_text('int64 grande', v%get('categoria'), '9007199254740993')
    call check_text('bool', v%get('activo'), 'true')

    call other%int32(1, 7)
    call other%string(9, 'desconocido')          ! campo que este mensaje no define
    call other%int64(1, 8_int64)                 ! repetido: gana el último
    call check('campos desconocidos y repetidos', call_with('application/proto', other%contents(), v, b, e))
    call check_text('gana el último valor', v%get('limit'), '8')
    call check('un campo ausente no aparece', .not. v%has('offset'))
    call check('sin cuerpo, mensaje vacío', call_with('application/proto', '', v, b, e) .and. v%count() == 0)

    w = pb_writer_t()
    call w%int32(1, -1)
    call check('un int32 negativo', call_with('application/proto', w%contents(), v, b, e))
    call check_text('conserva el signo', v%get('limit'), '-1')
    w = pb_writer_t()
    call w%int64(1, 3000000000_int64)
    call check('un int32 fuera de rango se rechaza', .not. call_with('application/proto', w%contents(), v, b, e))

    w = pb_writer_t()
    call w%string(1, 'no es un entero')
    call check('un tipo de cable equivocado se rechaza', .not. call_with('application/proto', w%contents(), v, b, e))
    w = pb_writer_t()
    call w%int64(3, 5_int64)
    call check('un número donde va un texto se rechaza', .not. call_with('application/proto', w%contents(), v, b, e))
    w = pb_writer_t()
    call w%string(3, char(255)//char(254))
    call check('un texto que no es UTF-8 se rechaza', .not. call_with('application/proto', w%contents(), v, b, e))
    w = pb_writer_t()
    call w%string(3, 'a'//char(0)//'b')
    call check('un texto con un byte nulo se rechaza (PostgreSQL y el JSON del REST no lo admiten)', &
               .not. call_with('application/proto', w%contents(), v, b, e))
    if (allocated(e)) call check('con un mensaje que lo dice', index(e%message, 'nulos') > 0)
    call check('un mensaje cortado se rechaza', .not. call_with('application/proto', char(8)//char(150), v, b, e))
    call check('un largo mayor al mensaje se rechaza', .not. call_with('application/proto', char(26)//char(100)//'abc', v, b, e))
    call check('un tipo de cable inexistente se rechaza', .not. call_with('application/proto', char(11)//char(0), v, b, e))
    call check('un campo desconocido cortado se rechaza', .not. call_with('application/proto', char(74)//char(9)//'abc', v, b, e))
  end subroutine test_binary_input

  !> Las escrituras: el mensaje de Connect se traduce al cuerpo JSON que ya valida el REST.
  subroutine test_rest_body()
    character(len=*), parameter :: W_NAMES(7) = [character(len=12) :: 'nombre', 'precio', 'stock', 'activo', 'peso', 'creado', &
                                                                       'clear_fields']
    integer, parameter :: W_NUMBERS(7) = [2, 3, 4, 5, 6, 7, 1000]
    character(len=*), parameter :: W_KINDS(7) = [character(len=9) :: 'string', 'string', 'int32', 'bool', 'double', 'timestamp', &
                                                                     'strings']
    type(error_t), allocatable :: e
    type(pb_writer_t) :: w, stamp
    type(request_t) :: request, inner
    character(len=:), allocatable :: body
    logical :: b

    request = new_request('POST', '/x', '{"nombre": "Ana", "stock": "5", "activo": true, "peso": 1.5, '// &
                          '"creado": "2026-12-30T13:09:00Z"}')
    call request%add_header('Content-Type', 'application/json')
    call connect_rest_body(request, W_NAMES, W_NUMBERS, W_KINDS, body, b, e)
    call check('JSON a cuerpo REST', .not. allocated(e) .and. .not. b)
    call check_text('enteros como números, texto como texto', body, &
                    '{"nombre":"Ana","stock":5,"activo":true,"peso":1.5,"creado":"2026-12-30T13:09:00Z"}')

    call rest('{"precio": null}', body, e, b)
    call check_text('un null pide dejar el campo en NULL', body, '{"precio":null}')
    call rest('{"nombre": "x", "clear_fields": ["precio", "stock"]}', body, e, b)
    call check_text('clear_fields también', body, '{"nombre":"x","precio":null,"stock":null}')
    call rest('{}', body, e, b)
    call check_text('un mensaje vacío', body, '{}')
    call rest('{"stock": "-12"}', body, e, b)
    call check_text('un entero escrito como texto, con signo', body, '{"stock":-12}')

    call rest('{"stock": "abc"}', body, e, b)
    call check('un entero que no lo es se rechaza', allocated(e))
    call rest('{"nombre": "x", "clear_fields": ["nombre"]}', body, e, b)
    call check('un campo con valor y en clear_fields se rechaza', allocated(e))
    call rest('{"clear_fields": ["inexistente"]}', body, e, b)
    call check('limpiar un campo que no existe se rechaza', allocated(e))
    call rest('{"clear_fields": ["clear_fields"]}', body, e, b)
    call check('clear_fields no se limpia a sí mismo', allocated(e))
    call rest('{"clear_fields": "precio"}', body, e, b)
    call check('clear_fields debe ser una lista', allocated(e))
    call rest('{"creado": 5}', body, e, b)
    call check('un timestamp debe ser texto', allocated(e))

    call w%string(2, 'Ana')
    call w%int32(4, 5)
    call w%bool(5, .true.)
    call stamp%int64(1, 1798636140_int64)
    call stamp%int32(2, 250000000)
    call w%message(7, stamp%contents())
    call w%string(1000, 'precio')
    call w%string(1000, 'peso')
    request = new_request('POST', '/x', w%contents())
    call request%add_header('Content-Type', 'application/proto')
    call connect_rest_body(request, W_NAMES, W_NUMBERS, W_KINDS, body, b, e)
    call check('binario a cuerpo REST', .not. allocated(e) .and. b)
    call check_text('lo presente, el timestamp con microsegundos y lo limpiado', body, &
                    '{"nombre":"Ana","precio":null,"stock":5,"activo":true,"peso":null,"creado":"2026-12-30T13:09:00.250000Z"}')

    w = pb_writer_t()
    call w%string(1000, 'zzz')
    request = new_request('POST', '/x', w%contents())
    call request%add_header('Content-Type', 'application/proto')
    call connect_rest_body(request, W_NAMES, W_NUMBERS, W_KINDS, body, b, e)
    call check('binario: clear_fields con un campo inexistente se rechaza', allocated(e))
    w = pb_writer_t()
    stamp = pb_writer_t()
    call stamp%int64(1, 253402300800_int64)
    call w%message(7, stamp%contents())
    request = new_request('POST', '/x', w%contents())
    call request%add_header('Content-Type', 'application/proto')
    call connect_rest_body(request, W_NAMES, W_NUMBERS, W_KINDS, body, b, e)
    call check('un timestamp fuera del año 9999 se rechaza', allocated(e))
    w = pb_writer_t()
    call w%int64(7, 5_int64)
    request = new_request('POST', '/x', w%contents())
    call request%add_header('Content-Type', 'application/proto')
    call connect_rest_body(request, W_NAMES, W_NUMBERS, W_KINDS, body, b, e)
    call check('un timestamp con el tipo de cable equivocado se rechaza', allocated(e))

    request = new_request('POST', '/hola.v1.X/Create', 'xx')
    request%user_id = 42
    request%client_id = 7
    request%permissions = ' a.b c.d '
    request%id = 'req-1'
    request%client_ip = '203.0.113.5'
    inner = connect_inner_request(request, 'PATCH', '{"a":1}', key='99')
    call check('la petición interna lleva la identidad', inner%user_id == 42 .and. inner%client_id == 7 .and. &
               inner%permissions == ' a.b c.d ' .and. inner%id == 'req-1' .and. inner%client_ip == '203.0.113.5')
    call check_text('el cuerpo y el método REST', inner%body//' '//inner%method, '{"a":1} PATCH')
    call check_text('es JSON', inner%header('content-type'), 'application/json')
    call check_text('la clave llega como {id}', inner%param('id'), '99')
    inner = connect_inner_request(request, 'POST', '{}')
    call check('sin clave no hay {id}', len(inner%param('id')) == 0)
  end subroutine test_rest_body

  subroutine rest(text, body, e, b)
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: body
    type(error_t), allocatable, intent(out) :: e
    logical, intent(out) :: b
    character(len=*), parameter :: W_NAMES(7) = [character(len=12) :: 'nombre', 'precio', 'stock', 'activo', 'peso', 'creado', &
                                                                       'clear_fields']
    integer, parameter :: W_NUMBERS(7) = [2, 3, 4, 5, 6, 7, 1000]
    character(len=*), parameter :: W_KINDS(7) = [character(len=9) :: 'string', 'string', 'int32', 'bool', 'double', 'timestamp', &
                                                                     'strings']
    type(request_t) :: request

    request = new_request('POST', '/x', text)
    call request%add_header('Content-Type', 'application/json')
    call connect_rest_body(request, W_NAMES, W_NUMBERS, W_KINDS, body, b, e)
  end subroutine rest

  subroutine test_content_type()
    type(pair_list_t) :: v
    type(error_t), allocatable :: e
    logical :: b

    call check('con parámetros', call_with('application/json; charset=utf-8', '{}', v, b, e))
    call check('sin distinguir mayúsculas', call_with('Application/JSON', '{}', v, b, e))
    call check('application/proto', call_with('application/proto', '', v, b, e) .and. b)
    call check('otro tipo se rechaza', .not. call_with('text/plain', '{}', v, b, e))
    if (allocated(e)) call check_text('con su código', e%code, 'connect.content_type')
    call check('sin tipo, se rechaza', .not. call_with('', '{}', v, b, e))
    call check('un formulario no es un mensaje Connect', .not. call_with('application/x-www-form-urlencoded', 'a=1', v, b, e))
  end subroutine test_content_type

  subroutine test_errors()
    type(error_t), allocatable :: e
    type(response_t) :: response
    type(request_t) :: request
    type(json_t) :: body
    type(error_t), allocatable :: ignored
    character(len=:), allocatable :: text

    request = new_request('POST', '/x', '')
    call fail(e, 'entity.not_found', 'El recurso no existe')
    call connect_fail(request, response, e)
    call check('no existe: 404', response%status == 404 .and. response%content_type == 'application/json')
    call json_parse(response%body, body, ignored)
    call body%get_text('/code', text, ignored)
    call check_text('code not_found', text, 'not_found')
    call body%get_text('/message', text, ignored)
    call check_text('con su mensaje', text, 'El recurso no existe')

    call fail(e, 'entity.invalid', 'El nombre es obligatorio')
    call connect_fail(request, response, e)
    call check('una regla rota (422 en el REST) es invalid_argument y 400', response%status == 400 .and. &
               index(response%body, '"code":"invalid_argument"') > 0)
    call fail(e, 'connect.invalid', 'mal')
    call connect_fail(request, response, e)
    call check('un mensaje mal formado: 400', response%status == 400 .and. index(response%body, 'invalid_argument') > 0)
    call fail(e, 'entity.forbidden', 'no')
    call connect_fail(request, response, e)
    call check('permission_denied: 403', response%status == 403 .and. index(response%body, 'permission_denied') > 0)
    call fail(e, 'db.unique_violation', 'duplicado')
    call connect_fail(request, response, e)
    call check('already_exists: 409', response%status == 409 .and. index(response%body, 'already_exists') > 0)
    call fail(e, 'db.unavailable', 'sin base')
    call connect_fail(request, response, e)
    call check('unavailable: 503, y no filtra el detalle', response%status == 503 .and. &
               index(response%body, 'unavailable') > 0 .and. index(response%body, 'sin base') == 0)
    call fail(e, 'connect.content_type', 'otro')
    call connect_fail(request, response, e)
    call check('tipo de contenido: 415 con Accept-Post', response%status == 415 .and. &
               index(response%headers%get('Accept-Post'), 'application/proto') > 0)
  end subroutine test_errors

  subroutine test_output()
    integer, allocatable :: number
    integer(int64), allocatable :: big
    real(real64), allocatable :: fraction
    logical, allocatable :: flag

    allocate (character(len=0) :: members)
    text = 'dice "hola"'
    allocate (number, source=42)
    allocate (big, source=9007199254740993_int64)
    allocate (fraction, source=1.5_real64)
    allocate (flag, source=.false.)
    call connect_add(members, 'nombre', text)
    call connect_add(members, 'stock', number)
    call connect_add(members, 'id', big)
    call connect_add(members, 'peso', fraction)
    call connect_add(members, 'activo', flag)
    call connect_add(members, 'nota', absent)
    call check_text('texto escapado, enteros, int64 como texto, real, booleano; lo ausente se omite', members, &
                    '"nombre":"dice \"hola\"","stock":42,"id":"9007199254740993","peso":1.5,"activo":false')
    allocate (character(len=0) :: empty)
    call connect_add(empty, 'x', absent)
    call check_text('todo ausente: objeto vacío', empty, '')
    deallocate (members, text, empty)
  end subroutine test_output

end program test_connect
