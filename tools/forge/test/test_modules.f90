!> `modules`: la lista de módulos de la app sale de los archivos bajo su directorio.
program test_modules
  use forge_text, only: NL
  use forge_transpile, only: transpile_text
  use forge_types, only: project_t
  implicit none

  integer :: passed = 0, failed = 0

  call run()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine run()
    type(project_t) :: project
    character(len=:), allocatable :: output, error
    character(len=*), parameter :: ROOT = 'app/src/app.f90f'

    call project%scan('app/src/zeta.f90', &
      'module zeta'//NL//'contains'//NL//'  subroutine register_zeta(app)'//NL//'    type(app_t) :: app'//NL// &
      '  end subroutine register_zeta'//NL//'end module zeta'//NL)
    call project%scan('app/src/alfa.f90f', 'entity alfa'//NL//'  path(''/api/alfa'')'//NL//'end entity alfa'//NL)
    call project%scan('app/src/audit.f90', &
      'module audit_service'//NL//'  type, extends(service_t) :: audit_t'//NL//'  end type audit_t'//NL// &
      '  type, extends(audit_t) :: audit_deep_t'//NL//'  end type audit_deep_t'//NL//'end module audit_service'//NL// &
      'module helpers'//NL//'contains'//NL//'  subroutine register_helper(app, extra)'//NL//'  end subroutine register_helper'// &
      NL//'end module helpers'//NL)
    call project%scan('otra/src/ajena.f90', &
      'module ajena'//NL//'contains'//NL//'  subroutine register_ajena(app)'//NL//'  end subroutine register_ajena'//NL// &
      'end module ajena'//NL)

    call transpile_text(ROOT, 'modules app_modules'//NL, output, error, project=project)
    call record('sin errores', len(error) == 0, error)
    call record('registra las rutas ordenadas por módulo', &
                index(output, 'call register_alfa(host%app)') > 0 .and. index(output, 'call register_zeta(host%app)') > 0 .and. &
                index(output, 'call register_alfa(host%app)') < index(output, 'call register_zeta(host%app)'), output)
    call record('entity cuenta como register_x en su módulo generado', index(output, 'use alfa_entity, only: register_alfa') > 0, &
                output)
    call record('agrega el servicio directo y el heredado', &
                index(output, 'call host%use(audit_t())') > 0 .and. index(output, 'call host%use(audit_deep_t())') > 0, output)
    call record('register con más de un argumento no cuenta', index(output, 'register_helper') == 0, output)
    call record('otro directorio no entra', index(output, 'register_ajena') == 0, output)
    call record('el módulo lleva el nombre pedido', index(output, 'module app_modules') > 0, output)

    call transpile_text('vacio/src/app.f90f', 'modules app_modules'//NL, output, error, project=project)
    call record('sin nada que registrar es un error', index(error, 'no encontró') > 0, error)
  end subroutine run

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

end program test_modules
