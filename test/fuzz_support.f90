!> Soporte del fuzz: un PRNG determinista (misma semilla, mismas entradas, en cualquier máquina) y mutaciones.
!>
!> FUZZ_SEED y FUZZ_ITERATIONS (variables de entorno) fijan la semilla y la cantidad de vueltas; sin ellas, una
!> corrida corta y fija, apta para la CI. Cuando algo falla, el mensaje trae la semilla y la vuelta para repetirlo.
module fuzz_support
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: rng_t, escape, iterations_from_env, seed_from_env, mutate, SYNTAX

  !> Los caracteres que más cambian el significado de un JSON, un formulario o una cookie.
  character(len=*), parameter :: SYNTAX = '"{}[],:\ -+.eE0123456789tfnul/%+&=;'//achar(9)//achar(10)

  !> xorshift64: solo desplazamientos y xor, así que no hay desbordes de enteros con signo.
  type :: rng_t
    integer(int64) :: state = 88172645463325252_int64
  contains
    procedure :: seed => rng_seed
    procedure :: next => rng_next
    procedure :: below => rng_below
    procedure :: byte => rng_byte
  end type rng_t

contains

  subroutine rng_seed(self, seed)
    class(rng_t), intent(inout) :: self
    integer(int64), intent(in) :: seed
    self%state = seed
    if (self%state == 0) self%state = 88172645463325252_int64
  end subroutine rng_seed

  integer(int64) function rng_next(self) result(x)
    class(rng_t), intent(inout) :: self
    x = self%state
    x = ieor(x, ishft(x, 13))
    x = ieor(x, ishft(x, -7))
    x = ieor(x, ishft(x, 17))
    self%state = x
  end function rng_next

  !> Un entero en [0, n).
  integer function rng_below(self, n) result(r)
    class(rng_t), intent(inout) :: self
    integer, intent(in) :: n
    r = 0
    if (n > 1) r = int(modulo(ishft(self%next(), -1), int(n, int64)))
  end function rng_below

  character(len=1) function rng_byte(self) result(c)
    class(rng_t), intent(inout) :: self
    c = char(self%below(256))
  end function rng_byte

  integer(int64) function seed_from_env() result(seed)
    seed = env_number('FUZZ_SEED', 20261231_int64)
  end function seed_from_env

  integer function iterations_from_env(default) result(n)
    integer, intent(in) :: default
    n = int(env_number('FUZZ_ITERATIONS', int(default, int64)))
  end function iterations_from_env

  integer(int64) function env_number(name, default) result(value)
    character(len=*), intent(in) :: name
    integer(int64), intent(in) :: default
    character(len=32) :: text
    integer :: length, status

    value = default
    call get_environment_variable(name, text, length, status)
    if (status /= 0 .or. length == 0) return
    read (text(:length), *, iostat=status) value
    if (status /= 0) value = default
  end function env_number

  !> Entre 1 y 3 cambios: borrar, insertar (casi siempre un carácter de sintaxis), reemplazar, truncar, duplicar un
  !> trozo o intercambiar dos bytes.
  function mutate(rng, text, alphabet) result(changed)
    type(rng_t), intent(inout) :: rng
    character(len=*), intent(in) :: text, alphabet
    character(len=:), allocatable :: changed
    integer :: step, at, other, size

    changed = text
    do step = 1, 1 + rng%below(3)
      size = len(changed)
      at = 1 + rng%below(max(size, 1))
      select case (rng%below(6))
      case (0)
        if (size > 0) changed = changed(:at - 1)//changed(at + 1:)
      case (1)
        changed = changed(:at - 1)//pick(rng, alphabet)//changed(at:)
      case (2)
        if (size > 0) changed(at:at) = pick(rng, alphabet)
      case (3)
        changed = changed(:at - 1)
      case (4)
        if (size > 0) then
          other = min(size, at + rng%below(8))
          changed = changed(:other)//changed(at:other)//changed(other + 1:)
        end if
      case default
        if (size > 1) then
          other = 1 + rng%below(size)
          call swap(changed, at, other)
        end if
      end select
    end do
  end function mutate

  !> Casi siempre del alfabeto de sintaxis, a veces cualquier byte.
  character(len=1) function pick(rng, alphabet) result(c)
    type(rng_t), intent(inout) :: rng
    character(len=*), intent(in) :: alphabet
    integer :: at
    if (rng%below(10) == 0 .or. len(alphabet) == 0) then
      c = rng%byte()
    else
      at = 1 + rng%below(len(alphabet))
      c = alphabet(at:at)
    end if
  end function pick

  subroutine swap(text, i, j)
    character(len=*), intent(inout) :: text
    integer, intent(in) :: i, j
    character(len=1) :: held
    held = text(i:i)
    text(i:i) = text(j:j)
    text(j:j) = held
  end subroutine swap

  !> Imprimible: lo que no es ASCII visible sale como \xNN, y se corta a 160 caracteres.
  function escape(text) result(shown)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: shown
    character(len=*), parameter :: HEX = '0123456789abcdef'
    integer :: i, code

    shown = ''
    do i = 1, min(len(text), 160)
      code = iachar(text(i:i))
      if (code >= 32 .and. code <= 126 .and. text(i:i) /= '\') then
        shown = shown//text(i:i)
      else
        shown = shown//'\x'//HEX(code/16 + 1:code/16 + 1)//HEX(mod(code, 16) + 1:mod(code, 16) + 1)
      end if
    end do
    if (len(text) > 160) shown = shown//'...(+'//itoa(len(text) - 160)//')'
  end function escape

  function itoa(number) result(text)
    integer, intent(in) :: number
    character(len=:), allocatable :: text
    character(len=16) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function itoa

end module fuzz_support
