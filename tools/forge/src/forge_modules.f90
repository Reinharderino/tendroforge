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
    call collect(routes, .true., uses, calls)
    call collect(services, .false., uses, calls)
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

  end subroutine translate_modules

  !> Por cada línea `modulo=nombre` agrega su `use` y su llamada. Una ruta se registra con `register_x(host%app)`; un
  !> servicio, con `host%use(tipo())`. Sin procedimientos como argumento: gfortran los lleva en un trampolín de pila.
  subroutine collect(lines, routes, uses, calls)
    character(len=*), intent(in) :: lines
    logical, intent(in) :: routes
    character(len=:), allocatable, intent(inout) :: uses, calls
    integer :: start, finish, equals

    start = 1
    do while (start <= len(lines))
      finish = start + index(lines(start:), NL) - 2
      equals = start + index(lines(start:finish), '=') - 1
      associate (module => lines(start:equals - 1), name => lines(equals + 1:finish))
        uses = uses//'  use '//module//', only: '//name//NL
        if (routes) then
          calls = calls//'    call '//name//'(host%app)'//NL
        else
          calls = calls//'    call host%use('//name//'())'//NL
        end if
      end associate
      start = finish + 2
    end do
  end subroutine collect

end module forge_modules
