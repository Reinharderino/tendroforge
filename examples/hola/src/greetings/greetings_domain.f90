!> Reglas del módulo. Sin HTTP, sin base de datos: solo el negocio.
module greetings_domain
  use tendroforge_error, only: error_t, fail
  implicit none
  private
  public :: greet

  integer, parameter :: MAX_NAME_BYTES = 80

contains

  subroutine greet(name, greeting, error)
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: greeting
    type(error_t), allocatable, intent(out) :: error

    if (len_trim(name) == 0) then
      call fail(error, 'greetings.name_required', 'El nombre es obligatorio')
    else if (len_trim(name) > MAX_NAME_BYTES) then
      call fail(error, 'greetings.name_too_long', 'El nombre es demasiado largo')
    else
      greeting = 'Hola, '//trim(name)
    end if
  end subroutine greet

end module greetings_domain
