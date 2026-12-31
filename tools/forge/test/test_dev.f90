!> `forge dev`: la huella de archivos y el ciclo de vida del proceso de la app.
program test_dev
  use, intrinsic :: iso_c_binding, only: c_long_long
  use forge_dev, only: app_alive, fingerprint, package_name, sleep_ms, spawn_app, stop_app
  implicit none

  integer :: passed = 0, failed = 0

  call run()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine run()
    character(len=*), parameter :: DIR = 'prueba_dev_tmp'
    integer(c_long_long) :: before
    integer :: pid, code
    logical :: alive

    call execute_command_line('rm -rf '//DIR//' && mkdir -p '//DIR//'/src '//DIR//'/build '//DIR//'/.git')
    call put(DIR//'/fpm.toml', 'name = "mi_app"'//achar(10)//'version = "0.1.0"'//achar(10))
    call record('el nombre sale de fpm.toml', package_name(DIR) == 'mi_app', package_name(DIR))
    call record('sin fpm.toml no hay nombre', package_name(DIR//'/src') == '', '')

    call put(DIR//'/src/a.f90f', 'x')
    before = fingerprint(DIR)
    call record('con archivos la huella no es cero', before /= 0, '')
    call record('sin cambios, la misma huella', fingerprint(DIR) == before, '')

    call sleep_ms(20)     ! que cambie la fecha aunque el sistema de archivos sea grueso
    call put(DIR//'/src/a.f90f', 'xy')
    call record('editar cambia la huella', fingerprint(DIR) /= before, '')
    before = fingerprint(DIR)
    call put(DIR//'/src/b.sql', 'select 1;')
    call record('una migración nueva cambia la huella', fingerprint(DIR) /= before, '')
    before = fingerprint(DIR)
    call put(DIR//'/src/notas.txt', 'no importa')
    call put(DIR//'/build/x.f90', 'compilado')
    call put(DIR//'/.git/y.f90', 'oculto')
    call record('lo que no se vigila no cambia la huella', fingerprint(DIR) == before, '')
    call execute_command_line('rm '//DIR//'/src/b.sql')
    call record('borrar cambia la huella', fingerprint(DIR) /= before, '')

    call put(DIR//'/app.sh', '#!/bin/sh'//achar(10)//'exec sleep 30'//achar(10))
    call execute_command_line('chmod +x '//DIR//'/app.sh')
    pid = spawn_app(DIR, './app.sh')
    call record('lanza el proceso', pid > 0, '')
    alive = app_alive(pid, code)
    call record('sigue vivo', alive, '')
    call stop_app(pid)
    alive = app_alive(pid, code)
    call record('stop_app lo detiene', .not. alive, '')

    call execute_command_line('rm -rf '//DIR)
  end subroutine run

  subroutine put(path, text)
    character(len=*), intent(in) :: path, text
    integer :: unit
    open (newunit=unit, file=path, access='stream', form='unformatted', action='write', status='replace')
    write (unit) text
    close (unit)
  end subroutine put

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

end program test_dev
