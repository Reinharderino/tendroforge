!> Errores como valores: si el argumento `error` vuelve asignado, la operación falló.
module tendroforge_error
  implicit none
  private
  public :: error_t, fail

  type :: error_t
    character(len=:), allocatable :: code     !< identificador estable, para el programa
    character(len=:), allocatable :: message  !< explicación, para personas
  end type error_t

contains

  subroutine fail(error, code, message)
    type(error_t), allocatable, intent(out) :: error
    character(len=*), intent(in) :: code, message

    allocate (error)
    error%code = code
    error%message = message
  end subroutine fail

end module tendroforge_error
