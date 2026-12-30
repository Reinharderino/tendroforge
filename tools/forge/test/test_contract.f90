!> `interface`, `implements`, `sealed` y `match`: qué generan, y qué rechaza forge al traducir.
program test_contract
  use forge_transpile, only: transpile_text
  use forge_types, only: project_t
  implicit none

  character(len=*), parameter :: NL = achar(10)
  !> Líneas 1 a 9: un contrato con una subrutina y una función.
  character(len=*), parameter :: CONTRACT = 'type, interface :: pago_t'//NL// &
    'subroutine cobrar(monto, recibo)'//NL//'real(real64), intent(in) :: monto'//NL// &
    'character(len=:), allocatable, intent(out) :: recibo'//NL//'end subroutine cobrar'//NL// &
    'integer function cuotas()'//NL//'end function'//NL//'end type pago_t'//NL
  character(len=*), parameter :: SEALED_BASE = 'type, abstract, sealed :: base_t'//NL//'end type'//NL
  character(len=*), parameter :: CHARGE = 'subroutine cobrar_a(self, monto, recibo)'//NL// &
    'class(a_t), intent(inout) :: self'//NL//'real( real64 ), INTENT(IN) :: Monto'//NL// &
    'character(:), intent(out), allocatable :: recibo'//NL//'end subroutine'//NL
  character(len=*), parameter :: INSTALLMENTS = 'function cuotas(self) result(n)'//NL// &
    'class(a_t), intent(in) :: self'//NL//'integer :: n'//NL//'end function'//NL
  character(len=*), parameter :: BOUND = 'contains'//NL//'procedure :: cobrar => cobrar_a'//NL//'procedure :: cuotas'//NL
  integer :: passed = 0, failed = 0

  call test_interfaces()
  call test_implements()
  call test_sealed()
  call test_match()
  call test_project()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine test_interfaces()
    call expect('tipo abstracto', in_module(CONTRACT, ''), 'type, abstract :: pago_t')
    call expect('enlace diferido', in_module(CONTRACT, ''), 'procedure(pago_t_cobrar), deferred :: cobrar')
    call expect('agrega self', in_module(CONTRACT, ''), 'subroutine pago_t_cobrar(self, monto, recibo)')
    call expect('una subrutina puede modificar self', in_module(CONTRACT, ''), 'class(pago_t), intent(inout) :: self')
    call expect('una funcion no modifica self', in_module(CONTRACT, ''), 'class(pago_t), intent(in) :: self')
    call expect('conserva el tipo de la funcion', in_module(CONTRACT, ''), 'integer function pago_t_cuotas(self)')
    call expect('self escrito a mano se respeta', in_module('type, interface :: x_t'//NL//'subroutine f(self)'//NL// &
                'class(x_t), intent(in) :: self'//NL//'end subroutine'//NL//'end type'//NL, ''), 'subroutine x_t_f(self)')
    call expect('una interfaz amplia otra', in_module(CONTRACT//'type, interface, extends(pago_t) :: x_t'//NL// &
                'subroutine f()'//NL//'end subroutine'//NL//'end type'//NL, ''), 'type, abstract, extends(pago_t) :: x_t')
    call expect('una interface corriente no se toca', 'interface suma'//NL//'module procedure f'//NL//'end interface'//NL, &
                'interface suma')
    call expect_error('vacia', in_module('type, interface :: x_t'//NL//'end type'//NL, ''), ':2: ', 'x_t')
    call expect_error('con campos', in_module('type, interface :: x_t'//NL//'integer :: a'//NL//'end type'//NL, ''), ':3: ', &
                      'subroutine')
    call expect_error('sin cerrar', 'module m'//NL//'type, interface :: x_t'//NL//'subroutine f()'//NL//'end subroutine'//NL, &
                      ':2: ', 'end type')
    call expect_error('fuera de un modulo', CONTRACT, ':1: ', 'módulo')
    call expect_error('metodo repetido', in_module('type, interface :: x_t'//NL//'subroutine f()'//NL//'end subroutine'//NL// &
                      'subroutine f()'//NL//'end subroutine'//NL//'end type'//NL, ''), ':5: ', 'f')
  end subroutine test_interfaces

  subroutine test_implements()
    character(len=*), parameter :: OTHER = 'type, interface :: nombrable_t'//NL//'function nombre() result(texto)'//NL// &
      'character(len=:), allocatable :: texto'//NL//'end function'//NL//'end type'//NL
    character(len=*), parameter :: NAMING = 'function nombre(self) result(texto)'//NL//'class(a_t), intent(in) :: self'//NL// &
      'character(len=:), allocatable :: texto'//NL//'end function'//NL
    character(len=*), parameter :: PROCEDURES = CHARGE//INSTALLMENTS

    call expect('una interfaz es el padre', in_module(CONTRACT//type_a('implements(pago_t)', BOUND), PROCEDURES), &
                'type, extends(pago_t) :: a_t')
    call expect('varias', in_module(CONTRACT//OTHER//type_a('implements(pago_t, nombrable_t)', &
                BOUND//'procedure :: nombre'//NL), PROCEDURES//NAMING), 'type, extends(pago_t) :: a_t')
    call expect('con padre propio, el contrato no deja rastro', in_module(CONTRACT//'type :: p_t'//NL//'end type'//NL// &
                type_a('extends(p_t), implements(pago_t)', BOUND), PROCEDURES), 'type, extends(p_t) :: a_t')
    call expect('un tipo abstracto puede dejar algo pendiente', in_module(CONTRACT// &
                type_a('abstract, implements(pago_t)', ''), ''), 'type, abstract, extends(pago_t) :: a_t')
    call expect('lo heredado cuenta', in_module(CONTRACT//type_a('', BOUND)// &
                'type, extends(a_t), implements(pago_t) :: b_t'//NL//'end type'//NL, PROCEDURES), 'type, extends(a_t) :: b_t')
    call expect_error('falta un metodo', in_module(CONTRACT//type_a('implements(pago_t)', 'contains'//NL// &
                      'procedure :: cuotas'//NL), INSTALLMENTS), ':10: ', 'cobrar(monto, recibo)')
    call expect_error('falta en la segunda', in_module(CONTRACT//OTHER//type_a('implements(pago_t, nombrable_t)', BOUND), &
                      PROCEDURES), ':15: ', 'nombrable_t')
    call expect_error('falta en la que amplia', in_module(CONTRACT//'type, interface, extends(pago_t) :: x_t'//NL// &
                      'subroutine f()'//NL//'end subroutine'//NL//'end type'//NL//type_a('implements(x_t)', 'contains'//NL// &
                      'procedure :: f'//NL), 'subroutine f(self)'//NL//'class(a_t), intent(inout) :: self'//NL// &
                      'end subroutine'//NL), ':14: ', 'cobrar')
    call expect_error('otro tipo de argumento', with_charge('real(real64), intent(in) :: monto', &
                      'integer, intent(in) :: monto'), ':16: ', 'real(real64), intent(in)')
    call expect_error('otro intent', with_charge('real(real64), intent(in) :: monto', 'real(real64) :: monto'), ':16: ', 'monto')
    call expect_error('otro nombre de argumento', in_module(CONTRACT//type_a('implements(pago_t)', BOUND), &
                      'subroutine cobrar_a(self, total, recibo)'//NL//'end subroutine'//NL//INSTALLMENTS), ':16: ', 'monto')
    call expect_error('faltan argumentos', in_module(CONTRACT//type_a('implements(pago_t)', BOUND), &
                      'subroutine cobrar_a(self, monto)'//NL//'end subroutine'//NL//INSTALLMENTS), ':16: ', 'argumentos')
    call expect_error('funcion en vez de subrutina', in_module(CONTRACT//type_a('implements(pago_t)', BOUND), &
                      'integer function cobrar_a(self, monto, recibo)'//NL//'end function'//NL//INSTALLMENTS), ':16: ', &
                      'subroutine')
    call expect_error('otro resultado', in_module(CONTRACT//type_a('implements(pago_t)', BOUND), CHARGE// &
                      'logical function cuotas(self)'//NL//'class(a_t), intent(in) :: self'//NL//'end function'//NL), ':21: ', &
                      'integer')
    call expect_error('nopass no sirve', in_module(CONTRACT//type_a('implements(pago_t)', 'contains'//NL// &
                      'procedure, nopass :: cobrar => cobrar_a'//NL//'procedure :: cuotas'//NL), PROCEDURES), ':10: ', 'nopass')
    call expect_error('interfaz desconocida', in_module(type_a('implements(nada_t)', ''), ''), ':2: ', 'nada_t')
    call expect_error('no es una interfaz', in_module(SEALED_BASE//type_a('implements(base_t)', ''), ''), ':4: ', 'interfaz')
    call expect_error('type json', in_module('type, json, implements(x_t) :: a_t'//NL//'integer :: n'//NL//'end type'//NL, ''), &
                      ':2: ', 'json')
  end subroutine test_implements

  !> El módulo correcto, con una de sus líneas cambiada.
  function with_charge(old, new) result(text)
    character(len=*), intent(in) :: old, new
    character(len=:), allocatable :: text, body
    body = 'subroutine cobrar_a(self, monto, recibo)'//NL//'class(a_t), intent(inout) :: self'//NL//old//NL// &
           'character(len=:), allocatable, intent(out) :: recibo'//NL//'end subroutine'//NL
    body = body(:index(body, old) - 1)//new//body(index(body, old) + len(old):)
    text = in_module(CONTRACT//type_a('implements(pago_t)', BOUND), body//INSTALLMENTS)
  end function with_charge

  subroutine test_sealed()
    call expect('tipo sellado', in_module(type_a('sealed', ''), ''), 'type :: a_t')
    call expect('hijo en el mismo modulo', in_module(SEALED_BASE//type_a('extends(base_t)', ''), ''), &
                'type, extends(base_t) :: a_t')
    call expect('procedimiento sellado', in_module(type_a('', 'contains'//NL//'procedure, sealed :: f'//NL), &
                'subroutine f(self)'//NL//'class(a_t) :: self'//NL//'end subroutine'//NL), 'procedure, non_overridable :: f')
    call expect('un type json tambien', in_module('type, json, sealed :: a_t'//NL//'integer :: n'//NL//'end type'//NL, ''), &
                'type, extends(json_object_t) :: a_t')
    call expect('interfaz sellada', in_module('type, interface, sealed :: x_t'//NL//'subroutine f()'//NL//'end subroutine'//NL// &
                'end type'//NL, ''), 'type, abstract :: x_t')
    call expect('un nombre sealed sigue siendo valido', 'sealed = .true.'//NL, 'sealed = .true.')
    call expect_error('procedimiento sellado y diferido', in_module(type_a('abstract', 'contains'//NL// &
                      'procedure(x), deferred, sealed :: f'//NL), ''), ':4: ', 'deferred')
  end subroutine test_sealed

  subroutine test_match()
    character(len=*), parameter :: SHAPES = SEALED_BASE//'type, extends(base_t) :: a_t'//NL//'end type'//NL// &
      'type, extends(base_t) :: b_t'//NL//'end type'//NL//'type :: caja_t'//NL//'class(base_t), allocatable :: dentro'//NL// &
      'end type'//NL
    character(len=*), parameter :: S = 'subroutine f(x, caja, cajas)'//NL//'class(base_t), intent(in) :: x'//NL// &
      'type(caja_t) :: caja, cajas(:)'//NL
    character(len=*), parameter :: Z = 'end subroutine'//NL
    character(len=*), parameter :: A = 'type is (a_t)'//NL//'n = 1'//NL, B = 'type is (b_t)'//NL//'n = 2'//NL
    character(len=*), parameter :: LAST = 'end match'//NL

    call expect('se vuelve select type', in_module(SHAPES, S//'match (x)'//NL//A//B//LAST//Z), 'select type (x)')
    call expect('cierra', in_module(SHAPES, S//'match (x)'//NL//A//B//LAST//Z), 'end select')
    call expect('un caso imposible no pasa callado', in_module(SHAPES, S//'match (x)'//NL//A//B//LAST//Z), 'class default')
    call expect('un componente', in_module(SHAPES, S//'match (d => caja%dentro)'//NL//A//B//LAST//Z), &
                'select type (d => caja%dentro)')
    call expect('el componente de un elemento', in_module(SHAPES, S//'match (d => cajas(i)%dentro)'//NL//A//B//LAST//Z), &
                'select type (d => cajas(i)%dentro)')
    call expect('class is cubre a los hijos', in_module(SHAPES, S//'match (x)'//NL//'class is (base_t)'//NL//LAST//Z), &
                'class is (base_t)')
    call expect('class default cubre el resto', in_module(SHAPES, S//'match (x)'//NL//A//'class default'//NL//LAST//Z), &
                'class default')
    call expect('un select type adentro no cuenta', in_module(SHAPES, S//'match (x)'//NL//A//'select type (y => x)'//NL// &
                'type is (b_t)'//NL//'end select'//NL//B//LAST//Z), 'select type (y => x)')
    call expect('match sigue siendo un nombre valido', 'match(1) = 3'//NL//'match = 2'//NL, 'match(1) = 3')
    call expect_error('falta un caso', in_module(SHAPES, S//'match (x)'//NL//A//LAST//Z), ':15: ', 'b_t')
    call expect_error('falta el caso, aunque este adentro', in_module(SHAPES, S//'match (x)'//NL//A// &
                      'select type (y => x)'//NL//'type is (b_t)'//NL//'end select'//NL//LAST//Z), ':15: ', 'b_t')
    call expect_error('tipo abierto', in_module('type, abstract :: base_t'//NL//'end type'//NL//'type, extends(base_t) :: a_t'// &
                      NL//'end type'//NL, 'subroutine f(x)'//NL//'class(base_t) :: x'//NL//'match (x)'//NL//A//LAST//Z), &
                      ':9: ', 'sealed')
    call expect_error('variable desconocida', in_module(SHAPES, S//'match (y)'//NL//A//LAST//Z), ':15: ', 'y')
    call expect_error('la variable de otro procedimiento', in_module(SHAPES, S//Z//'subroutine g()'//NL//'match (x)'//NL//A// &
                      B//LAST//Z), ':17: ', 'x')
    call expect_error('sin cerrar', in_module(SHAPES, S//'match (x)'//NL//A//B//Z), ':15: ', 'end match')
    call expect_error('end match suelto', in_module(SHAPES, S//LAST//Z), ':15: ', 'match')
  end subroutine test_match

  !> Lo que solo se ve mirando todos los archivos.
  subroutine test_project()
    character(len=*), parameter :: BASE = 'module base'//NL//SEALED_BASE//CONTRACT//'end module'//NL
    character(len=*), parameter :: CHILD = 'type, extends(base_t) :: a_t'//NL//'end type'//NL//'end module'//NL
    character(len=*), parameter :: DONE = 'type, implements(pago_t) :: a_t'//NL//BOUND//'end type'//NL//'contains'//NL// &
      CHARGE//INSTALLMENTS//'end module'//NL
    call across('heredar de un sellado en otro modulo', BASE, 'module otro'//NL//'use base'//NL//CHILD, ':3: ', 'base_t')
    call across('con otro nombre', BASE, 'module otro'//NL//'use base, only: raiz_t => base_t'//NL// &
                'type, extends(raiz_t) :: a_t'//NL//'end type'//NL//'end module'//NL, ':3: ', 'base_t')
    call across('a traves de otro modulo', BASE//'module paso'//NL//'use base'//NL//'end module'//NL, &
                'module otro'//NL//'use paso'//NL//CHILD, ':3: ', 'base_t')
    call across('un submodulo es el mismo modulo', BASE, 'submodule (base) partes'//NL//CHILD, '', '')
    call across('otro tipo con el mismo nombre', BASE, 'module otro'//NL//'type :: base_t'//NL//'end type'//NL//CHILD, '', '')
    call across('cumplir una interfaz de otro modulo', BASE, 'module otro'//NL//'use base, only: pago_t'//NL//DONE, '', '')
    call across('interfaz sin importar', BASE, 'module otro'//NL//DONE, ':2: ', 'pago_t')
  end subroutine test_project

  subroutine across(name, first, second, where_at, fragment)
    character(len=*), intent(in) :: name, first, second, where_at, fragment
    character(len=:), allocatable :: output, error
    type(project_t) :: project
    call project%scan('base.f90', first)
    call project%scan('otro.f90f', second)
    call transpile_text('otro.f90f', second, output, error, project=project)
    if (len(fragment) == 0) then
      call record(name, len(error) == 0, error)
    else
      call record(name, index(error, 'otro.f90f'//where_at) == 1 .and. index(error, fragment) > 0, 'error: ['//error//']')
    end if
  end subroutine across

  function type_a(attributes, body) result(text)
    character(len=*), intent(in) :: attributes, body
    character(len=:), allocatable :: text
    text = 'type'
    if (len(attributes) > 0) text = text//', '//attributes
    text = text//' :: a_t'//NL//body//'end type'//NL
  end function type_a

  function in_module(declarations, procedures) result(text)
    character(len=*), intent(in) :: declarations, procedures
    character(len=:), allocatable :: text
    text = 'module m'//NL//declarations//'contains'//NL//procedures//'end module m'//NL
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

  subroutine expect_error(name, input, where_at, fragment)
    character(len=*), intent(in) :: name, input, where_at, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', input, output, error)
    call record(name, index(error, where_at) > 0 .and. index(error, fragment) > 0, 'error: ['//error//']')
  end subroutine expect_error

end program test_contract
