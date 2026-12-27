program test_json
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use checks, only: check, check_text, finish
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t
  use tendroforge_json, only: json_t, json_parse, MAX_DEPTH
  implicit none

  call test_access()
  call test_strings()
  call test_numbers()
  call test_rejections()
  call test_limits()
  call test_request()
  call finish()

contains

  logical function failed_with(error, code)
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: code
    failed_with = allocated(error)
    if (failed_with) failed_with = error%code == code
  end function failed_with

  subroutine test_access()
    type(json_t) :: doc
    type(error_t), allocatable :: error
    character(len=:), allocatable :: text
    integer :: number
    logical :: flag

    call json_parse(' {"cliente": {"nombre": "Ana", "edad": 31, "activo": true, "nota": null},'// &
                    ' "items": [{"id": 1}, {"id": 2}, {"id": 3}], "a/b": 7, "m~n": 8, "": 9} ', doc, error)
    call check('documento valido', .not. allocated(error))
    call doc%get_text('/cliente/nombre', text, error)
    call check_text('texto anidado', text, 'Ana')
    call doc%get_int('/cliente/edad', number, error)
    call check('entero', .not. allocated(error) .and. number == 31)
    call doc%get_logical('/cliente/activo', flag, error)
    call check('booleano', .not. allocated(error) .and. flag)
    call check('null', doc%is_null('/cliente/nota'))
    call check('null no es ausente', doc%has('/cliente/nota') .and. .not. doc%has('/cliente/telefono'))
    call check('largo de arreglo', doc%count('/items') == 3)
    call doc%get_int('/items/2/id', number, error)
    call check('indice de arreglo desde cero', .not. allocated(error) .and. number == 3)
    call check('indice fuera de rango', .not. doc%has('/items/3'))
    call check('indice con cero a la izquierda no vale', .not. doc%has('/items/01'))
    call doc%get_int('/a~1b', number, error)
    call check('~1 es /', .not. allocated(error) .and. number == 7)
    call doc%get_int('/m~0n', number, error)
    call check('~0 es ~', .not. allocated(error) .and. number == 8)
    call doc%get_int('/', number, error)
    call check('clave vacia', .not. allocated(error) .and. number == 9)
    call check_text('tipo de la raiz', doc%type_of(''), 'object')
    call check_text('tipo de un arreglo', doc%type_of('/items'), 'array')
    call check_text('tipo ausente', doc%type_of('/nada'), '')

    call doc%get_text('/cliente/edad', text, error)
    call check('tipo equivocado', failed_with(error, 'json.wrong_type'))
    if (allocated(error)) call check('el error nombra el puntero', index(error%message, '/cliente/edad') > 0)
    call doc%get_text('/cliente/telefono', text, error)
    call check('campo ausente', failed_with(error, 'json.missing'))

    call json_parse('[]', doc, error)
    call check('arreglo vacio', .not. allocated(error) .and. doc%count('') == 0)
    call json_parse('"solo texto"', doc, error)
    call doc%get_text('', text, error)
    call check('un escalar es un documento valido', .not. allocated(error) .and. text == 'solo texto')
  end subroutine test_access

  subroutine test_strings()
    type(json_t) :: doc
    type(error_t), allocatable :: error
    character(len=:), allocatable :: text

    call json_parse('{"s": "a\"b\\c\/d\b\f\n\r\té€😀 José"}', doc, error)
    call doc%get_text('/s', text, error)
    call check_text('escapes y UTF-8', text, 'a"b\c/d'//achar(8)//achar(12)//achar(10)//achar(13)//achar(9)// &
                    'é€😀 José')
    call json_parse('{"s": "\ud83d"}', doc, error)
    call check('surrogate alto suelto', failed_with(error, 'json.invalid'))
    call json_parse('{"s": "\ude00"}', doc, error)
    call check('surrogate bajo suelto', failed_with(error, 'json.invalid'))
    call json_parse('{"s": "\u0000"}', doc, error)
    call check('rechaza el caracter nulo', failed_with(error, 'json.invalid'))
    call json_parse('{"s": "a'//achar(10)//'b"}', doc, error)
    call check('control sin escapar', failed_with(error, 'json.invalid'))
    call json_parse('{"s": "\x41"}', doc, error)
    call check('escape inventado', failed_with(error, 'json.invalid'))
    call json_parse('{"s": "'//char(195)//'"}', doc, error)
    call check('UTF-8 invalido', failed_with(error, 'json.invalid'))
  end subroutine test_strings

  subroutine test_numbers()
    type(json_t) :: doc
    type(error_t), allocatable :: error
    integer :: number
    integer(int64) :: big
    real(real64) :: real_number

    call json_parse('{"n": -0, "r": 1.5e3, "g": 9007199254740993, "f": 2.5, "x": 3000000000}', doc, error)
    call check('numeros validos', .not. allocated(error))
    call doc%get_real('/r', real_number, error)
    call check('exponente', .not. allocated(error) .and. abs(real_number - 1500.0_real64) < 1e-9_real64)
    call doc%get_int64('/g', big, error)
    call check('int64 sin perder precision', .not. allocated(error) .and. big == 9007199254740993_int64)
    call doc%get_int('/f', number, error)
    call check('un decimal no es entero', failed_with(error, 'json.wrong_type'))
    call doc%get_int('/x', number, error)
    call check('fuera de rango de integer', failed_with(error, 'json.wrong_type'))
    call doc%get_real('/n', real_number, error)
    call check('un entero tambien es real', .not. allocated(error))
  end subroutine test_numbers

  subroutine test_rejections()
    character(len=24), parameter :: BAD(24) = [character(len=24) :: &
      '', ' ', '{', '}', '[1,]', '{"a":1,}', '{a:1}', "{'a':1}", '[01]', '[1.]', '[.5]', '[1e]', '[+1]', &
      '[NaN]', '[Infinity]', '[tru]', '[nul]', '{"a" 1}', '[1 2]', '{"a":1} x', '// c'//achar(10)//'1', &
      '[1]]', '{"a":1,"a":2}', '[-]']
    type(json_t) :: doc
    type(error_t), allocatable :: error
    integer :: i

    do i = 1, size(BAD)
      call json_parse(trim(BAD(i)), doc, error)
      call check('rechaza ['//trim(BAD(i))//']', failed_with(error, 'json.invalid'))
    end do
    call json_parse('{"rol": "user", "x": {"rol": "a"}, "rol": "admin"}', doc, error)
    call check('clave duplicada aunque no sea contigua', failed_with(error, 'json.invalid'))
    if (allocated(error)) call check('el error nombra la clave', index(error%message, 'rol') > 0)
    call json_parse('{"x": {"rol": "a"}, "y": {"rol": "b"}}', doc, error)
    call check('misma clave en objetos distintos vale', .not. allocated(error))
  end subroutine test_rejections

  subroutine test_limits()
    type(json_t) :: doc
    type(error_t), allocatable :: error
    character(len=:), allocatable :: text, piece
    integer :: i, used

    call json_parse(repeat('[', MAX_DEPTH)//repeat(']', MAX_DEPTH), doc, error)
    call check('profundidad en el limite', .not. allocated(error))
    call json_parse(repeat('[', MAX_DEPTH + 1)//repeat(']', MAX_DEPTH + 1), doc, error)
    call check('profundidad excesiva', failed_with(error, 'json.too_deep'))

    ! Muchas claves distintas: la detección de duplicados no puede ser cuadrática.
    allocate (character(len=400000) :: text)
    text(1:1) = '{'
    used = 1
    do i = 1, 20000
      piece = '"k'//int_text(i)//'":'//int_text(i)
      if (i > 1) piece = ','//piece
      text(used + 1:used + len(piece)) = piece
      used = used + len(piece)
    end do
    text = text(:used)//'}'
    call json_parse(text, doc, error)
    call check('objeto con 20000 claves', .not. allocated(error) .and. doc%count('') == 20000)
  end subroutine test_limits

  subroutine test_request()
    type(request_t) :: request
    type(json_t) :: doc
    type(error_t), allocatable :: error
    character(len=:), allocatable :: name

    request = new_request('POST', '/api', '{"nombre": "Ana"}')
    call request%read_json(doc, error)
    call check('exige application/json', failed_with(error, 'json.content_type'))
    call request%add_header('Content-Type', 'application/json; charset=utf-8')
    call request%read_json(doc, error)
    call doc%get_text('/nombre', name, error)
    call check('lee el cuerpo JSON', .not. allocated(error) .and. name == 'Ana')
    request = new_request('POST', '/api', '{"nombre": ')
    call request%add_header('Content-Type', 'application/json')
    call request%read_json(doc, error)
    call check('cuerpo malformado', failed_with(error, 'json.invalid'))
  end subroutine test_request

  function int_text(number) result(text)
    integer, intent(in) :: number
    character(len=:), allocatable :: text
    character(len=12) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function int_text

end program test_json
