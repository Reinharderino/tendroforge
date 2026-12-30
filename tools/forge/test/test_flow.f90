!> `handler`, `try`, `request%json()` y `type, json`: qué generan y qué rechazan.
program test_flow
  use forge_transpile, only: transpile_text
  implicit none

  character(len=*), parameter :: NL = achar(10)
  character(len=*), parameter :: H = 'handler crear'//NL, E = 'end handler crear'//NL
  integer :: passed = 0, failed = 0

  call run()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine run()
    ! handler
    call expect('declara los argumentos', H//'  call response%json(request%path)'//NL//E, &
                'subroutine crear(request, response)')
    call expect('cierra la subrutina', H//'  x = request%path'//NL//E, 'end subroutine crear')
    call expect('sin usar request no hay advertencia', H//'  call f(response)'//NL//E, 'request%path) < 0')
    call reject('usar request no agrega nada', H//'  x = request%path'//NL//E, 'request%path) < 0')
    call expect('handler sigue siendo un nombre valido', 'handler = 3'//NL, 'handler = 3')
    call expect_error('handler sin cerrar', H//'x = 1'//NL, ':1: ', 'end handler')
    call expect_error('cierre con otro nombre', H//'end handler otro'//NL, ':2: ', 'crear')
    call expect_error('handler con argumentos', 'handler crear(a)'//NL//E, ':1: ', 'request')

    ! try
    call expect('agrega el error por nombre', H//'  try call guardar(p)'//NL//E, 'call guardar(p, error=tf_error)')
    call expect('responde y sale', H//'  try call guardar(p)'//NL//E, 'call tf_respond_error(request, response, tf_error)')
    call expect('sin argumentos', H//'  try call guardar()'//NL//E, 'call guardar(error=tf_error)')
    call expect('sin parentesis', H//'  try call guardar'//NL//E, 'call guardar(error=tf_error)')
    call expect('parentesis anidados y textos', H//"  try call a(i)%b(f(1), ')')"//NL//E, &
                "call a(i)%b(f(1), ')', error=tf_error)")
    call expect('con un argumento error, propaga', 'subroutine f(error)'//NL// &
                '  type(error_t), allocatable, intent(out) :: error'//NL//'  try call g(1)'//NL//'end subroutine f'//NL, &
                'call g(1, error=error)'//NL//'  if (allocated(error)) return')
    call expect('handler escrito a mano', 'subroutine f(pet, res)'//NL//'  type(request_t), intent(in) :: pet'//NL// &
                '  type(response_t), intent(inout) :: res'//NL//'  try call g(1)'//NL//'end subroutine f'//NL, &
                'call tf_respond_error(pet, res, tf_error)')
    call expect_error('try fuera de contexto', 'subroutine f()'//NL//'  try call g(1)'//NL//'end subroutine'//NL, ':2: ', &
                      'handler')
    call expect_error('el contexto no pasa al siguiente procedimiento', H//E//'subroutine f()'//NL//'  try call g()'//NL// &
                      'end subroutine'//NL, ':4: ', 'handler')
    call expect_error('try sin call', H//'  try x = 1'//NL//E, ':2: ', 'call')
    call expect_error('try tras un if', H//'  if (a) try call g()'//NL//E, ':2: ', 'then')
    call expect_error('ya trae error', H//'  try call g(1, error=e)'//NL//E, ':2: ', 'error')

    ! request%json()
    call expect('asignacion', H//'  pedido = request%json()'//NL//E, 'call request%read_json(pedido, error=tf_error)')
    call expect('sin distinguir mayusculas', H//'  pedido = Request%JSON( )'//NL//E, 'read_json(pedido')
    call expect('otro objeto no se toca', H//'  a = otro%json()'//NL//E, 'a = otro%json()')
    call expect_error('json con argumentos', H//'  a = request%json(b)'//NL//E, ':2: ', 'argumentos')

    ! type, json
    call expect('extiende la base', in_module('integer :: a'), 'type, extends(json_object_t) :: t')
    call expect('conserva otros atributos', 'module m'//NL//'type, public, json :: t'//NL//'integer :: a'//NL// &
                'end type'//NL//'end module m'//NL, 'type, public, extends(json_object_t) :: t')
    call expect('agrega contains si falta', in_module('integer :: a'), 'contains'//NL//'  recursive subroutine')
    call expect('importa lo que usa', in_module('integer :: a'), 'module m'//NL//'  use tendroforge, only: json_object_t')
    call expect('la clave conserva mayusculas', in_module('integer :: precioTotal'), "'precioTotal'")
    call expect('optional es allocatable', in_module('integer, optional :: a'), 'integer, allocatable :: a')
    call expect('valor por defecto no es obligatorio', in_module('integer :: a = 5'), "'a', self%a, error, required=.false.")
    call expect('varios por linea', in_module('integer :: a, b'), "'b', self%b")
    call expect('arreglo de objetos', in_module('type(item_t), allocatable :: items(:)'), 'self%items(i)%from_json(')
    call expect('usa el contains que ya existe', 'module m'//NL//'type, json :: t'//NL//'integer :: a'//NL//'end type'//NL// &
                'contains'//NL//'subroutine s()'//NL//'end subroutine'//NL//'end module m'//NL, &
                'contains'//NL//'  recursive subroutine')
    call expect('un type comun no se toca', 'module m'//NL//'type :: json'//NL//'integer :: a'//NL//'contains'//NL// &
                'procedure :: p'//NL//'end type'//NL//'end module m'//NL, 'type :: json')
    call expect_error('fuera de un modulo', 'program p'//NL//'type, json :: t'//NL//'integer :: a'//NL//'end type'//NL// &
                      'end program'//NL, ':2: ', 'módulo')
    call expect_error('tipo sin soporte', in_module('complex :: a'), ':3: ', 'complex')
    call expect_error('real simple', in_module('real :: a'), ':3: ', 'real(real64)')
    call expect_error('largo fijo', in_module('character(len=5) :: a'), ':3: ', 'len=:')
    call expect_error('arreglo de textos', in_module('character(len=:), allocatable :: a(:)'), ':3: ', 'string_t')
    call expect_error('dimension fija', in_module('integer :: a(3)'), ':3: ', '(:)')
    call expect_error('optional con valor', in_module('integer, optional :: a = 1'), ':3: ', 'optional')
    call expect_error('texto con valor', in_module("character(len=:), allocatable :: a = 'x'"), ':3: ', 'optional')
    call expect_error('atributo desconocido', in_module('integer, pointer :: a'), ':3: ', 'pointer')
    call expect_error('sin dos puntos', in_module('integer a'), ':3: ', '::')
    call expect_error('con procedimientos', in_module('contains'), ':3: ', 'contains')
    call expect_error('vacio', 'module m'//NL//'type, json :: t'//NL//'end type'//NL//'end module'//NL, ':2: ', 'campo')
  end subroutine run

  function in_module(field) result(text)
    character(len=*), intent(in) :: field
    character(len=:), allocatable :: text
    text = 'module m'//NL//'type, json :: t'//NL//field//NL//'end type t'//NL//'end module m'//NL
  end function in_module

  subroutine record(name, ok, detail)
    character(len=*), intent(in) :: name, detail
    logical, intent(in) :: ok
    if (ok) then
      passed = passed + 1
    else
      failed = failed + 1
      write (*, '(a)') 'FALLA  '//name//' | '//detail
    end if
  end subroutine record

  subroutine expect(name, input, fragment)
    character(len=*), intent(in) :: name, input, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', input, output, error)
    call record(name, len(error) == 0 .and. index(output, fragment) > 0, error//NL//output)
  end subroutine expect

  subroutine reject(name, input, fragment)
    character(len=*), intent(in) :: name, input, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', input, output, error)
    call record(name, len(error) == 0 .and. index(output, fragment) == 0, error//NL//output)
  end subroutine reject

  subroutine expect_error(name, input, where_at, fragment)
    character(len=*), intent(in) :: name, input, where_at, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', input, output, error)
    call record(name, index(error, where_at) > 0 .and. index(error, fragment) > 0, 'error: ['//error//']')
  end subroutine expect_error

end program test_flow
