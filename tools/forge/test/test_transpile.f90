program test_transpile
  use forge_transpile, only: transpile_text
  implicit none

  character(len=*), parameter :: NL = achar(10)
  character(len=*), parameter :: HEADER = &
    '! GENERADO por forge transpile desde ejemplo.f90f. No editar: cambia el .f90f.'//NL
  integer :: passed = 0, failed = 0

  call expect('Fortran normal pasa intacto', &
    'program x'//NL//'  print *, "a = from(b)"  ! comentario'//NL//'end program x'//NL, &
    HEADER//'program x'//NL//'  print *, "a = from(b)"  ! comentario'//NL//'end program x'//NL)

  call expect('cadena completa estilo LINQ', &
    '  q = from(productos) &'//NL// &
    '        %where(p => p%precio > minimo .and. p%nombre == busqueda) &'//NL// &
    '        %order_by(p => p%precio, descending) &'//NL// &
    '        %select(p => [p%nombre, p%precio]) &'//NL// &
    '        %take(20) &'//NL// &
    '        %skip(pagina*20)'//NL, &
    HEADER// &
    '  call q%reset()'//NL// &
    '  call q%from(productos)'//NL// &
    '  call q%where(productos%precio > minimo .and. productos%nombre == busqueda)'//NL// &
    '  call q%order_by(productos%precio, descending=.true.)'//NL// &
    '  call q%select(productos%nombre, productos%precio)'//NL// &
    '  call q%limit(20)'//NL// &
    '  call q%offset(pagina*20)'//NL)

  call expect('solo from', '    consulta = FROM(t)'//NL, &
    HEADER//'    call consulta%reset()'//NL//'    call consulta%from(t)'//NL)

  call expect('textos y limites de identificador', &
    "q = from(t)%where(x => x%a == 'x%b' .or. xx%c > x%d .and. X%e /= ""x%f"")"//NL, &
    HEADER//'call q%reset()'//NL//'call q%from(t)'//NL// &
    "call q%where(t%a == 'x%b' .or. xx%c > t%d .and. t%e /= ""x%f"")"//NL)

  call expect('comentarios dentro de la cadena', &
    'q = from(t) & ! tabla'//NL//'  & %where(p => p%id == id) ! filtro'//NL, &
    HEADER//'call q%reset()'//NL//'call q%from(t)'//NL//'call q%where(t%id == id)'//NL)

  call expect('order_by ascendente explicito', 'q = from(t)%order_by(p => p%nombre, ascending)'//NL, &
    HEADER//'call q%reset()'//NL//'call q%from(t)'//NL//'call q%order_by(t%nombre)'//NL)

  call expect_long_lines_wrapped()

  call expect_error('metodo desconocido', 'x = 1'//NL//'q = from(t)%group_by(p => p%a)'//NL, &
                    'ejemplo.f90f:2: ')
  call expect_error('nombra el metodo desconocido', 'q = from(t)%group_by(p => p%a)'//NL, 'group_by')
  call expect_error('lambda sin =>', 'q = from(t)%where(p%a > 1)'//NL, '=>')
  call expect_error('parametro sin columna', 'q = from(t)%where(p => p > 1)'//NL, 'p%')
  call expect_error('parentesis sin cerrar', 'q = from(t)%where(p => (p%a > 1)'//NL, 'paréntesis')
  call expect_error('select sin corchetes', 'q = from(t)%select(p => p%a)'//NL, '[')
  call expect_error('orden invalido', 'q = from(t)%order_by(p => p%a, al_reves)'//NL, 'descending')

  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine record(name, ok, detail)
    character(len=*), intent(in) :: name, detail
    logical, intent(in) :: ok
    if (ok) then
      passed = passed + 1
    else
      failed = failed + 1
      write (*, '(a)') 'FALLA  '//name//NL//detail
    end if
  end subroutine record

  subroutine expect(name, input, expected)
    character(len=*), intent(in) :: name, input, expected
    character(len=:), allocatable :: output, error
    logical :: same

    call transpile_text('ejemplo.f90f', input, output, error)
    if (len(error) > 0) then
      call record(name, .false., 'error inesperado: '//error)
      return
    end if
    same = len(output) == len(expected)
    if (same) same = output == expected
    call record(name, same, '--- esperado'//NL//expected//'--- obtenido'//NL//output)
  end subroutine expect

  subroutine expect_error(name, input, fragment)
    character(len=*), intent(in) :: name, input, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', input, output, error)
    call record(name, index(error, fragment) > 0, 'error obtenido: ['//error//'] se esperaba que contuviera ['// &
                fragment//']')
  end subroutine expect_error

  subroutine expect_long_lines_wrapped()
    character(len=:), allocatable :: output, error, condition
    integer :: i, start, longest

    condition = 'p%columna_con_nombre_largo > valor_minimo_permitido'
    do i = 1, 4
      condition = condition//' .and. p%otra_columna_larga_'//achar(48 + i)//' /= valor_excluido_numero'
    end do
    call transpile_text('ejemplo.f90f', 'q = from(tabla_de_productos)%where(p => '//condition//')'//NL, output, error)
    longest = 0
    start = 1
    do i = 1, len(output)
      if (output(i:i) /= NL) cycle
      longest = max(longest, i - start)
      start = i + 1
    end do
    call record('lineas largas se cortan con &', len(error) == 0 .and. longest <= 132 .and. &
                index(output, '&'//NL) > 0 .and. index(output, 'tabla_de_productos%otra_columna_larga_4') > 0, output)
  end subroutine expect_long_lines_wrapped

end program test_transpile
