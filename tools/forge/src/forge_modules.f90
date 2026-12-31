!> La palabra `modules` de un .f90f: la lista de módulos de la app la escribe forge, no el `main`.
!>
!>     modules app_modules
!>
!> se traduce a un módulo `app_modules` con `wire_modules(host)`, que registra las rutas de cada
!> `register_x(app)` y agrega cada tipo que extiende `service_t`, entre todos los archivos bajo el
!> directorio del que la declara. Cambia un módulo de lugar o agrega uno nuevo y `forge build` lo sigue;
!> si olvidas el `modules`, la CI avisa porque el generado queda desfasado.
module forge_modules
  use forge_text, only: NL, is_identifier, next_word
  use forge_types, only: project_t
  implicit none
  private
  public :: is_modules, translate_modules, MODULES_WORDS

  !> docs/GLOSARIO.md debe documentarla: lo exige test_glossary.
  character(len=*), parameter :: MODULES_WORDS = 'modules'

contains

  !> `modules nombre`, sin nada más: ninguna sentencia de Fortran tiene esa forma.
  logical function is_modules(code)
    character(len=*), intent(in) :: code
    integer :: position

    is_modules = .false.
    position = 1
    if (next_word(code, position) /= 'modules') return
    if (position > len(code)) return
    if (code(position:position) /= ' ') return
    is_modules = is_identifier(trim(adjustl(code(position:))))
  end function is_modules

  !> `source` es la ruta del .f90f: manda qué directorio se recorre.
  subroutine translate_modules(project, source, code, generated, message)
    type(project_t), intent(in) :: project
    character(len=*), intent(in) :: source, code
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: name, directory, routes, services, uses, calls
    integer :: position, slash

    position = 1
    name = next_word(code, position)  ! la palabra `modules`
    name = trim(adjustl(code(position:)))
    slash = index(source, '/', back=.true.)
    directory = ''
    if (slash > 0) directory = source(:slash - 1)
    routes = project%registrations(directory)
    services = project%services(directory)
    message = ''
    generated = ''
    if (len(routes) + len(services) == 0) then
      message = 'modules no encontró ningún register_x(app) ni servicio bajo '//directory
      if (len(directory) == 0) message = message//'.'
      return
    end if

    uses = ''
    calls = ''
    call each_line(routes, add_route)
    call each_line(services, add_service)
    generated = 'module '//name//NL// &
                '  use tendroforge, only: host_t'//NL// &
                uses// &
                '  implicit none'//NL// &
                '  private'//NL// &
                '  public :: wire_modules'//NL// &
                'contains'//NL//NL// &
                '  !> Lo escribe `forge build`: las rutas y servicios de los módulos de esta app.'//NL// &
                '  subroutine wire_modules(host)'//NL// &
                '    type(host_t), intent(inout) :: host'//NL// &
                calls// &
                '  end subroutine wire_modules'//NL// &
                'end module '//name//NL

  contains

    subroutine add_route(module, procedure)
      character(len=*), intent(in) :: module, procedure
      uses = uses//'  use '//module//', only: '//procedure//NL
      calls = calls//'    call '//procedure//'(host%app)'//NL
    end subroutine add_route

    subroutine add_service(module, type_name)
      character(len=*), intent(in) :: module, type_name
      uses = uses//'  use '//module//', only: '//type_name//NL
      calls = calls//'    call host%use('//type_name//'())'//NL
    end subroutine add_service

  end subroutine translate_modules

  !> Llama a `process(izquierda, derecha)` por cada línea `izquierda=derecha`.
  subroutine each_line(lines, process)
    character(len=*), intent(in) :: lines
    interface
      subroutine process(left, right)
        character(len=*), intent(in) :: left, right
      end subroutine process
    end interface
    integer :: start, finish, equals

    start = 1
    do while (start <= len(lines))
      finish = start + index(lines(start:), NL) - 2
      equals = start + index(lines(start:finish), '=') - 1
      call process(lines(start:equals - 1), lines(equals + 1:finish))
      start = finish + 2
    end do
  end subroutine each_line

end module forge_modules
