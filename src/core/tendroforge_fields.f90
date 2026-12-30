!> Campos con nombre cuyo valor llega como texto: la fila de una consulta o un formulario. Los `type, json`
!> se llenan desde aquí con el mismo from_fields, venga de donde venga.
!>
!> Cada origen dice cómo buscar un campo y cómo contar que falta o que no se entiende: en un formulario es
!> culpa de quien lo envió (422); en una fila, de quien escribió la consulta (500).
module tendroforge_fields
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_error, only: error_t
  implicit none
  private
  public :: fields_t, parse_integer, parse_int, parse_real, parse_logical
  public :: FIELD_PRESENT, FIELD_NULL, FIELD_ABSENT

  integer, parameter :: FIELD_PRESENT = 1, FIELD_NULL = 2, FIELD_ABSENT = 3
  character(len=*), parameter :: DIGITS = '0123456789'

  type, abstract :: fields_t
  contains
    procedure(lookup_i), deferred :: lookup
    procedure(missing_i), deferred :: missing
    procedure(mistyped_i), deferred :: mistyped
    procedure :: read_text
    procedure :: read_int
    procedure :: read_int64
    procedure :: read_real
    procedure :: read_logical
    procedure :: optional_int
    procedure :: optional_int64
    procedure :: optional_real
    procedure :: optional_logical
    procedure, private :: obtain
  end type fields_t

  abstract interface
    !> `state` es FIELD_PRESENT, FIELD_NULL o FIELD_ABSENT; solo con el primero vale `text`.
    subroutine lookup_i(self, name, text, state)
      import :: fields_t
      class(fields_t), intent(in) :: self
      character(len=*), intent(in) :: name
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: state
    end subroutine lookup_i
    subroutine missing_i(self, name, state, error)
      import :: fields_t, error_t
      class(fields_t), intent(in) :: self
      character(len=*), intent(in) :: name
      integer, intent(in) :: state
      type(error_t), allocatable, intent(inout) :: error
    end subroutine missing_i
    subroutine mistyped_i(self, name, expected, error)
      import :: fields_t, error_t
      class(fields_t), intent(in) :: self
      character(len=*), intent(in) :: name, expected
      type(error_t), allocatable, intent(inout) :: error
    end subroutine mistyped_i
  end interface

contains

  !> Verdadero si hay un texto que convertir.
  logical function obtain(self, name, text, error, required)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: text
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: state

    obtain = .false.
    if (allocated(error)) return
    call self%lookup(name, text, state)
    obtain = state == FIELD_PRESENT
    if (.not. obtain .and. required) call self%missing(name, state, error)
  end function obtain

  subroutine read_text(self, name, value, error, required)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    character(len=:), allocatable :: text
    if (allocated(value)) deallocate (value)
    if (self%obtain(name, text, error, required)) call move_alloc(text, value)
  end subroutine read_text

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_int(self, name, value, error, required)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    character(len=:), allocatable :: text
    integer :: parsed
    logical :: ok
    if (.not. self%obtain(name, text, error, required)) return
    call parse_int(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'un entero de 32 bits', error)
    end if
  end subroutine read_int

  subroutine optional_int(self, name, value, error)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer, allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    integer :: parsed
    logical :: ok
    if (allocated(value)) deallocate (value)
    if (.not. self%obtain(name, text, error, .false.)) return
    call parse_int(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'un entero de 32 bits', error)
    end if
  end subroutine optional_int

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_int64(self, name, value, error, required)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(int64), intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    character(len=:), allocatable :: text
    integer(int64) :: parsed
    logical :: ok
    if (.not. self%obtain(name, text, error, required)) return
    call parse_integer(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'un entero', error)
    end if
  end subroutine read_int64

  subroutine optional_int64(self, name, value, error)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    integer(int64) :: parsed
    logical :: ok
    if (allocated(value)) deallocate (value)
    if (.not. self%obtain(name, text, error, .false.)) return
    call parse_integer(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'un entero', error)
    end if
  end subroutine optional_int64

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_real(self, name, value, error, required)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    real(real64), intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    character(len=:), allocatable :: text
    real(real64) :: parsed
    logical :: ok
    if (.not. self%obtain(name, text, error, required)) return
    call parse_real(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'un número', error)
    end if
  end subroutine read_real

  subroutine optional_real(self, name, value, error)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    real(real64) :: parsed
    logical :: ok
    if (allocated(value)) deallocate (value)
    if (.not. self%obtain(name, text, error, .false.)) return
    call parse_real(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'un número', error)
    end if
  end subroutine optional_real

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_logical(self, name, value, error, required)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    logical, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    character(len=:), allocatable :: text
    logical :: parsed
    logical :: ok
    if (.not. self%obtain(name, text, error, required)) return
    call parse_logical(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'true o false', error)
    end if
  end subroutine read_logical

  subroutine optional_logical(self, name, value, error)
    class(fields_t), intent(in) :: self
    character(len=*), intent(in) :: name
    logical, allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    logical :: parsed
    logical :: ok
    if (allocated(value)) deallocate (value)
    if (.not. self%obtain(name, text, error, .false.)) return
    call parse_logical(text, parsed, ok)
    if (ok) then
      value = parsed
    else
      call self%mistyped(name, 'true o false', error)
    end if
  end subroutine optional_logical

  ! ---- Conversión ----

  !> Dígitos con signo menos opcional: `read` aceptaría "1 2" o "3*4".
  subroutine parse_integer(text, number, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(out) :: number
    logical, intent(out) :: ok
    integer :: status, first

    number = 0
    first = 1
    if (len(text) > 1) then
      if (text(1:1) == '-') first = 2
    end if
    ok = len(text) > 0
    if (ok) ok = verify(text(first:), DIGITS) == 0
    if (.not. ok) return
    read (text, *, iostat=status) number
    ok = status == 0
  end subroutine parse_integer

  subroutine parse_int(text, number, ok)
    character(len=*), intent(in) :: text
    integer, intent(out) :: number
    logical, intent(out) :: ok
    integer(int64) :: wide
    number = 0
    call parse_integer(text, wide, ok)
    if (ok) ok = wide >= -int(huge(0), int64) - 1_int64 .and. wide <= int(huge(0), int64)
    if (ok) number = int(wide)
  end subroutine parse_int

  subroutine parse_real(text, number, ok)
    character(len=*), intent(in) :: text
    real(real64), intent(out) :: number
    logical, intent(out) :: ok
    integer :: status
    number = 0
    ! `read` acepta formas como "2*3" o "1,2": antes se exige un solo número.
    ok = scan(text, DIGITS) > 0 .and. verify(text, DIGITS//'+-.eE') == 0
    if (.not. ok) return
    read (text, *, iostat=status) number
    ok = status == 0
    if (ok) ok = ieee_is_finite(number)
  end subroutine parse_real

  !> t y f son de PostgreSQL; on, de una casilla de HTML.
  subroutine parse_logical(text, value, ok)
    character(len=*), intent(in) :: text
    logical, intent(out) :: value, ok
    value = .false.
    ok = .true.
    select case (text)
    case ('true', 't', 'on', '1'); value = .true.
    case ('false', 'f', 'off', '0')
    case default; ok = .false.
    end select
  end subroutine parse_logical

end module tendroforge_fields
