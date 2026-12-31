!> `forge new app nombre`: el esqueleto mínimo de una app que ya compila, corre y tiene su prueba.
!>
!> Las plantillas usan `{{n}}` para el nombre. Lo único que hace falta saber de la app es que sus módulos se
!> descubren solos: un archivo `src/app.f90f` con `modules app_modules` y el `main` no vuelve a cambiar.
module forge_new
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
  use forge_text, only: NL, is_identifier
  implicit none
  private
  public :: new_app, valid_app_name

  integer, parameter :: MAX_NAME = 30

  interface
    integer(c_int) function forge_make_directory(path) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*)
    end function forge_make_directory
  end interface

contains

  !> Minúsculas, dígitos y `_`, empezando con una letra: sirve de nombre de paquete, de módulo y de directorio.
  pure logical function valid_app_name(name)
    character(len=*), intent(in) :: name
    valid_app_name = len(name) > 0 .and. len(name) <= MAX_NAME
    if (.not. valid_app_name) return
    valid_app_name = is_identifier(name) .and. verify(name, 'abcdefghijklmnopqrstuvwxyz0123456789_') == 0
    if (valid_app_name) valid_app_name = verify(name(1:1), 'abcdefghijklmnopqrstuvwxyz') == 0
  end function valid_app_name

  !> Crea `./nombre`. `framework` es la ruta al repositorio de TendroForge, o vacío para usar el de GitHub.
  !> `error` vuelve vacío si todo salió bien.
  subroutine new_app(name, framework, error)
    character(len=*), intent(in) :: name, framework
    character(len=:), allocatable, intent(out) :: error
    character(len=:), allocatable :: dependency

    error = ''
    if (.not. valid_app_name(name)) then
      error = 'nombre no válido: '//name//' (minúsculas, dígitos y _, empezando con una letra; máximo 30)'
      return
    end if
    select case (make_directory(name))
    case (1)
      error = name//' ya existe: forge no toca directorios existentes'
      return
    case (-1)
      error = 'no se pudo crear '//name
      return
    end select
    if (len(framework) > 0) then
      dependency = '{ path = "'//framework//'" }'
    else
      dependency = '{ git = "https://github.com/Reinharderino/tendroforge.git" }'
    end if

    call folder(name//'/app')
    call folder(name//'/src')
    call folder(name//'/test')
    call folder(name//'/migrations')
    call put(name//'/fpm.toml', 'name = "{{n}}"'//NL//'version = "0.1.0"'//NL// &
             'description = "Monolito modular construido con TendroForge"'//NL//NL// &
             '[build]'//NL//'auto-executables = true'//NL//'auto-tests = true'//NL//NL// &
             '[dependencies]'//NL//'tendroforge = '//dependency//NL//NL// &
             '[fortran]'//NL//'implicit-typing = false'//NL//'implicit-external = false'//NL//'source-form = "free"'//NL, name)
    call put(name//'/.gitignore', 'build/'//NL, name)
    call put(name//'/migrations/.gitkeep', '', name)
    call put(name//'/app/main.f90', MAIN(), name)
    call put(name//'/src/app.f90f', APP_MODULES(), name)
    call put(name//'/src/'//name//'_http.f90f', HTTP_MODULE(), name)
    call put(name//'/test/test_'//name//'.f90', TEST_PROGRAM(), name)
    call put(name//'/README.md', README(), name)
    if (len(error) > 0) return
  end subroutine new_app

  integer function make_directory(path) result(status)
    character(len=*), intent(in) :: path
    status = forge_make_directory(path//c_null_char)
  end function make_directory

  subroutine folder(path)
    character(len=*), intent(in) :: path
    integer :: status
    status = make_directory(path)
    if (status < 0) error stop 'forge: no se pudo crear '//path
  end subroutine folder

  !> Escribe `template` con `{{n}}` reemplazado por `name`.
  subroutine put(path, template, name)
    character(len=*), intent(in) :: path, template, name
    character(len=:), allocatable :: text
    integer :: unit, status, at

    text = template
    do
      at = index(text, '{{n}}')
      if (at == 0) exit
      text = text(:at - 1)//name//text(at + 5:)
    end do
    open (newunit=unit, file=path, access='stream', form='unformatted', action='write', status='replace', iostat=status)
    if (status /= 0) error stop 'forge: no se pudo escribir '//path
    write (unit) text
    close (unit)
  end subroutine put

  ! ---- plantillas ----

  function MAIN() result(text)
    character(len=:), allocatable :: text
    text = '!> Raíz de composición: el host trae los servicios del framework y `wire_modules`, que escribe forge,'//NL// &
           '!> las rutas y servicios de src/. Un módulo nuevo no cambia este archivo.'//NL// &
           'program main'//NL// &
           '  use tendroforge, only: host_t'//NL// &
           '  use app_modules, only: wire_modules'//NL// &
           '  implicit none'//NL// &
           '  type(host_t), target :: host'//NL//NL// &
           '  call host%defaults()      ! cors, base, sesiones, sondas... según las variables de entorno'//NL// &
           '  call wire_modules(host)'//NL// &
           '  call host%run()'//NL// &
           'end program main'//NL
  end function MAIN

  function APP_MODULES() result(text)
    character(len=:), allocatable :: text
    text = '!> Une la app con el host: forge escribe aquí cada register_x(app) y cada servicio de src/.'//NL// &
           'modules app_modules'//NL
  end function APP_MODULES

  function HTTP_MODULE() result(text)
    character(len=:), allocatable :: text
    text = '!> La primera ruta de la app. Reemplázala o bórrala: `modules` encuentra cada `register_x(app)`.'//NL// &
           'module {{n}}_http'//NL// &
           '  use tendroforge, only: app_t'//NL// &
           '  implicit none'//NL// &
           '  private'//NL// &
           '  public :: register_{{n}}'//NL//NL// &
           'contains'//NL//NL// &
           '  subroutine register_{{n}}(app)'//NL// &
           '    type(app_t), intent(inout) :: app'//NL// &
           '    call app%get(''/api/hola'', show_hola, summary=''Saluda.'', &'//NL// &
           '                 response_example=''{"mensaje": "Hola desde {{n}}"}'')'//NL// &
           '  end subroutine register_{{n}}'//NL//NL// &
           '  handler show_hola'//NL// &
           '    call response%json(mensaje=''Hola desde {{n}}'')'//NL// &
           '  end handler show_hola'//NL//NL// &
           'end module {{n}}_http'//NL
  end function HTTP_MODULE

  function TEST_PROGRAM() result(text)
    character(len=:), allocatable :: text
    text = '!> La ruta de ejemplo, sin red: la app atiende la petición directamente.'//NL// &
           'program test_{{n}}'//NL// &
           '  use tendroforge, only: app_t, request_t, response_t'//NL// &
           '  use tendroforge_http, only: new_request'//NL// &
           '  use {{n}}_http, only: register_{{n}}'//NL// &
           '  implicit none'//NL//NL// &
           '  call run()'//NL// &
           '  print ''(a)'', ''{{n}}: correcto'''//NL//NL// &
           'contains'//NL//NL// &
           '  !> En una subrutina: valgrind cuenta como fuga los allocatable del programa principal.'//NL// &
           '  subroutine run()'//NL// &
           '    type(app_t) :: app'//NL// &
           '    type(request_t) :: request'//NL// &
           '    type(response_t) :: response'//NL//NL// &
           '    call register_{{n}}(app)'//NL// &
           '    request = new_request(''GET'', ''/api/hola'')'//NL// &
           '    call app%handle(request, response)'//NL// &
           '    if (response%status /= 200) error stop ''/api/hola debe responder 200'''//NL// &
           '    if (index(response%body, ''Hola desde {{n}}'') == 0) error stop ''falta el saludo'''//NL// &
           '  end subroutine run'//NL//NL// &
           'end program test_{{n}}'//NL
  end function TEST_PROGRAM

  function README() result(text)
    character(len=:), allocatable :: text
    text = '# {{n}}'//NL//NL// &
           'Monolito modular con [TendroForge](https://github.com/Reinharderino/tendroforge).'//NL//NL// &
           '```sh'//NL// &
           'forge build .   # cada .f90f -> su .f90'//NL// &
           'fpm test        # la prueba de ejemplo'//NL// &
           'fpm run          # http://localhost:8080/api/hola'//NL// &
           '```'//NL//NL// &
           '`forge` se compila desde `tools/forge` del framework: `fpm run forge -- build <esta carpeta>`.'//NL//NL// &
           'Rutas nuevas: un módulo con `register_x(app)` bajo `src/`; `modules app_modules`'//NL// &
           '(en `src/app.f90f`) lo encuentra solo.'//NL// &
           'Una tabla: una migración en `migrations/`, `forge schema`, y un bloque `entity` en un `.f90f`.'//NL//NL// &
           'Las fuentes y el tema del framework salen de `ASSETS_DIR` (por defecto `assets/`); sin ellos las páginas usan'//NL// &
           'las fuentes del sistema. Copia o apunta a la carpeta `assets/` de TendroForge si usas `/admin` o `pages`.'//NL
  end function README

end module forge_new
