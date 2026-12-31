!> `forge new app`: nombres válidos, archivos creados y nunca pisa un directorio existente.
program test_new
  use forge_new, only: new_app, valid_app_name
  implicit none

  integer :: passed = 0, failed = 0

  call run()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine run()
    character(len=*), parameter :: APP = 'prueba_nueva_app'
    character(len=:), allocatable :: error, text
    character(len=*), parameter :: FILES(*) = [character(len=40) :: '/fpm.toml', '/app/main.f90', '/src/app.f90f', &
      '/src/prueba_nueva_app_http.f90f', '/test/test_prueba_nueva_app.f90', '/README.md', &
      '/Dockerfile', '/.dockerignore', '/.gitignore', '/migrations/.gitkeep']
    logical :: exists
    integer :: i

    call record('nombre simple', valid_app_name('tienda'), '')
    call record('nombre con _ y dígitos', valid_app_name('mi_app2'), '')
    call record('mayúsculas no', .not. valid_app_name('Tienda'), '')
    call record('empieza con dígito no', .not. valid_app_name('2app'), '')
    call record('con guion no', .not. valid_app_name('mi-app'), '')
    call record('vacío no', .not. valid_app_name(''), '')
    call record('muy largo no', .not. valid_app_name(repeat('a', 31)), '')

    call execute_command_line('rm -rf '//APP)
    call new_app(APP, '', error)
    call record('crea la app', len(error) == 0, error)
    do i = 1, size(FILES)
      inquire (file=APP//trim(FILES(i)), exist=exists)
      call record('existe '//trim(FILES(i)), exists, '')
    end do
    call read_text(APP//'/fpm.toml', text)
    call record('dependencia de GitHub por defecto', index(text, 'git = "https://github.com/Reinharderino') > 0, text)
    call record('el nombre va en el paquete', index(text, 'name = "'//APP//'"') > 0, text)
    call read_text(APP//'/src/'//APP//'_http.f90f', text)
    call record('el módulo lleva el nombre', index(text, 'register_'//APP//'(app)') > 0 .and. index(text, '{{n}}') == 0, text)

    call new_app(APP, '', error)
    call record('no pisa un directorio que existe', index(error, 'ya existe') > 0, error)
    call new_app('Mala', '', error)
    call record('rechaza un nombre inválido', index(error, 'no válido') > 0, error)
    call execute_command_line('rm -rf '//APP)

    call new_app(APP, '../tendroforge', error)
    call read_text(APP//'/fpm.toml', text)
    call record('--path usa una dependencia local', index(text, 'tendroforge = { path = "../tendroforge" }') > 0, text)
    call execute_command_line('rm -rf '//APP)
  end subroutine run

  subroutine read_text(path, text)
    character(len=*), intent(in) :: path
    character(len=:), allocatable, intent(out) :: text
    integer :: unit, bytes
    open (newunit=unit, file=path, access='stream', form='unformatted', action='read', status='old')
    inquire (unit=unit, size=bytes)
    allocate (character(len=bytes) :: text)
    read (unit) text
    close (unit)
  end subroutine read_text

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

end program test_new
