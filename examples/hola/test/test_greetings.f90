program test_greetings
  use tendroforge_error, only: error_t
  use greetings_domain, only: greet
  implicit none
  type(error_t), allocatable :: error
  character(len=:), allocatable :: greeting

  call greet('Ana ', greeting, error)
  if (allocated(error)) error stop 'un nombre normal es valido'
  if (greeting /= 'Hola, Ana') error stop 'saludo incorrecto'
  call greet('   ', greeting, error)
  if (.not. allocated(error)) error stop 'el nombre vacio debe fallar'
  if (error%code /= 'greetings.name_required') error stop 'codigo de error incorrecto'
  call greet(repeat('a', 81), greeting, error)
  if (.not. allocated(error)) error stop 'el nombre largo debe fallar'
  ! gfortran no libera los allocatable del programa principal, y valgrind los contaría como fuga.
  deallocate (error)
  if (allocated(greeting)) deallocate (greeting)
  print '(a)', 'greetings: correcto'
end program test_greetings
