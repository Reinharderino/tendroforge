!> `forge dev`: traduce, compila y corre la app, y vuelve a hacerlo cada vez que cambia un archivo.
!>
!>     forge dev [directorio]
!>
!> Vigila los `.f90f`, `.f90`, `.sql`, `.toml` y `schema.snapshot` bajo el directorio (sin `build/` ni lo oculto), y al
!> detectar un cambio: traduce los `.f90f`, compila con `fpm install --prefix build/dev` y, solo si compiló, reemplaza la app.
!> Si algo falla, la versión anterior sigue sirviendo y el error queda a la vista. Ctrl-C detiene la app y sale.
!>
!> Vigila con una huella cada 400 ms, sin inotify: es portátil y basta para una app.
module forge_dev
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, c_null_char
  use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
  implicit none
  private
  public :: run_dev, package_name, translate_i, fingerprint, spawn_app, app_alive, stop_app, sleep_ms

  integer, parameter :: POLL_MS = 400, STOP_GRACE_MS = 6000

  interface
    integer(c_long_long) function forge_fingerprint(root) bind(C)
      import :: c_char, c_long_long
      character(kind=c_char), intent(in) :: root(*)
    end function forge_fingerprint
    subroutine forge_trap_interrupt() bind(C)
    end subroutine forge_trap_interrupt
    integer(c_int) function forge_interrupted() bind(C)
      import :: c_int
    end function forge_interrupted
    subroutine forge_sleep_ms(milliseconds) bind(C)
      import :: c_int
      integer(c_int), value :: milliseconds
    end subroutine forge_sleep_ms
    integer(c_int) function forge_spawn(directory, program) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: directory(*), program(*)
    end function forge_spawn
    integer(c_int) function forge_alive(pid, status) bind(C)
      import :: c_int
      integer(c_int), value :: pid
      integer(c_int), intent(out) :: status
    end function forge_alive
    subroutine forge_stop(pid, grace_ms) bind(C)
      import :: c_int
      integer(c_int), value :: pid, grace_ms
    end subroutine forge_stop
    integer(c_int) function setenv(name, value, overwrite) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: name(*), value(*)
      integer(c_int), value :: overwrite
    end function setenv
  end interface

  abstract interface
    !> Traduce los .f90f de la app. `ok` es falso si algo falló (el error ya se mostró).
    subroutine translate_i(ok)
      logical, intent(out) :: ok
    end subroutine translate_i
  end interface

contains

  !> El `name` de `fpm.toml`, o vacío si no hay.
  function package_name(directory) result(name)
    character(len=*), intent(in) :: directory
    character(len=:), allocatable :: name
    character(len=512) :: line
    integer :: unit, status, first, last

    name = ''
    open (newunit=unit, file=directory//'/fpm.toml', action='read', status='old', iostat=status)
    if (status /= 0) return
    do
      read (unit, '(a)', iostat=status) line
      if (status /= 0) exit
      if (index(adjustl(line), 'name') /= 1) cycle
      first = index(line, '"')
      last = index(line, '"', back=.true.)
      if (first > 0 .and. last > first) then
        name = line(first + 1:last - 1)
        exit
      end if
    end do
    close (unit)
  end function package_name

  integer(c_long_long) function fingerprint(directory)
    character(len=*), intent(in) :: directory
    fingerprint = forge_fingerprint(directory//c_null_char)
  end function fingerprint

  integer function spawn_app(directory, program) result(pid)
    character(len=*), intent(in) :: directory, program
    pid = forge_spawn(directory//c_null_char, program//c_null_char)
  end function spawn_app

  !> `code` vale el de salida si terminó.
  logical function app_alive(pid, code)
    integer, intent(in) :: pid
    integer, intent(out) :: code
    integer(c_int) :: status
    app_alive = forge_alive(int(pid, c_int), status) /= 0
    code = status
  end function app_alive

  subroutine stop_app(pid)
    integer, intent(in) :: pid
    call forge_stop(int(pid, c_int), STOP_GRACE_MS)
  end subroutine stop_app

  subroutine sleep_ms(milliseconds)
    integer, intent(in) :: milliseconds
    call forge_sleep_ms(int(milliseconds, c_int))
  end subroutine sleep_ms

  !> Rodea con comillas simples para el shell; un `'` dentro se escapa.
  function quoted(text) result(safe)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: safe
    integer :: i

    safe = ''''
    do i = 1, len(text)
      if (text(i:i) == '''') then
        safe = safe//'''\'''''
      else
        safe = safe//text(i:i)
      end if
    end do
    safe = safe//''''
  end function quoted

  subroutine say(message)
    character(len=*), intent(in) :: message
    write (output_unit, '(a)') '[dev] '//message
    flush (output_unit)
  end subroutine say

  !> Bloquea hasta Ctrl-C. `translate` es la parte de forge que escribe los .f90 (la comparte con `forge build`).
  subroutine run_dev(directory, translate)
    character(len=*), intent(in) :: directory
    procedure(translate_i) :: translate
    character(len=:), allocatable :: name, binary
    integer(c_long_long) :: seen
    integer :: pid, code

    name = package_name(directory)
    if (len(name) == 0) then
      write (error_unit, '(a)') 'forge: '//directory//'/fpm.toml no existe o no tiene name: ¿es el directorio de la app?'
      stop 1, quiet=.true.
    end if
    binary = directory//'/build/dev/bin/'//name
    call forge_trap_interrupt()
    call use_framework_assets(directory)
    pid = -1
    call say('vigilando '//directory//' (Ctrl-C para salir)')
    call rebuild()
    seen = fingerprint(directory)
    do while (forge_interrupted() == 0)
      call sleep_ms(POLL_MS)
      if (forge_interrupted() /= 0) exit
      if (pid > 0) then
        if (.not. app_alive(pid, code)) then
          call say('la app terminó (código '//number_text(code)//'); espero un cambio para volver a levantarla')
          pid = -1
        end if
      end if
      if (fingerprint(directory) == seen) cycle
      call rebuild()
      seen = fingerprint(directory)   ! incluye lo que forge acaba de escribir
    end do
    if (pid > 0) call stop_app(pid)
    call say('detenido')

  contains

    subroutine rebuild()
      logical :: ok
      integer :: status

      call say('traduciendo y compilando...')
      call translate(ok)
      if (.not. ok) then
        call say('la traducción falló; sigue la versión anterior')
        return
      end if
      call execute_command_line('cd '//quoted(directory)//' && fpm install --prefix build/dev --flag "-g -fcheck=all"', &
                                exitstat=status)
      if (status /= 0) then
        call say('la compilación falló; sigue la versión anterior')
        return
      end if
      if (pid > 0) call stop_app(pid)
      pid = spawn_app(directory, 'build/dev/bin/'//name)
      if (pid < 0) then
        call say('no se pudo lanzar '//binary)
      else
        call say('app en marcha (pid '//number_text(pid)//')')
      end if
    end subroutine rebuild

  end subroutine run_dev

  !> Sin ASSETS_DIR, las páginas usan fuentes del sistema: si el framework está a mano, lo apunta.
  subroutine use_framework_assets(directory)
    character(len=*), intent(in) :: directory
    character(len=256) :: current
    logical :: exists
    integer :: length, status

    call get_environment_variable('ASSETS_DIR', current, length, status)
    if (status == 0 .and. length > 0) return
    inquire (file=directory//'/build/dependencies/tendroforge/assets/tf.css', exist=exists)
    if (.not. exists) return
    if (setenv('ASSETS_DIR'//c_null_char, 'build/dependencies/tendroforge/assets'//c_null_char, 0_c_int) /= 0) return
    call say('ASSETS_DIR=build/dependencies/tendroforge/assets')
  end subroutine use_framework_assets

  function number_text(number) result(text)
    integer, intent(in) :: number
    character(len=:), allocatable :: text
    character(len=16) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function number_text

end module forge_dev
