!> Mini arnés de pruebas: cada comprobación se informa y el proceso termina con error si alguna falla.
module checks
  use, intrinsic :: iso_fortran_env, only: output_unit
  implicit none
  private
  public :: check, check_text, finish
  integer :: passed = 0, failed = 0
contains
  subroutine check(name, condition)
    character(len=*), intent(in) :: name
    logical, intent(in) :: condition
    if (condition) then
      passed = passed + 1
    else
      failed = failed + 1
      write (output_unit, '(a)') 'FALLA  '//name
    end if
  end subroutine check

  subroutine check_text(name, actual, expected)
    character(len=*), intent(in) :: name, actual, expected
    logical :: same
    same = len(actual) == len(expected)
    if (same) same = actual == expected
    call check(name//' | esperado ['//expected//'] obtenido ['//actual//']', same)
  end subroutine check_text

  subroutine finish()
    write (output_unit, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
    flush (output_unit)
    if (failed > 0) error stop 1
  end subroutine finish
end module checks
