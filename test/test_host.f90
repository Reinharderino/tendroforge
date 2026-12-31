module host_probe
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_host, only: service_t
  implicit none
  private
  public :: probe_t, seen

  !> Anota su letra al configurarse.
  type, extends(service_t) :: probe_t
    integer :: at = 0
    character(len=1) :: tag = ' '
    logical :: broken = .false.
  contains
    procedure :: phase => probe_phase
    procedure :: configure => probe_configure
  end type probe_t

  character(len=:), allocatable :: seen

contains

  integer function probe_phase(self) result(phase)
    class(probe_t), intent(in) :: self
    phase = self%at
  end function probe_phase

  subroutine probe_configure(self, app, config, error)
    class(probe_t), intent(in) :: self
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    type(error_t), allocatable, intent(out) :: error
    if (config%port < 0 .or. size(app%routes_info()) < 0) return  ! usa los argumentos; la prueba no los necesita
    seen = seen//self%tag
    if (self%broken) call fail(error, 'probe.broken', 'roto')
  end subroutine probe_configure
end module host_probe

!> El host configura por fase, no por orden de registro; un error detiene el arranque.
program test_host
  use checks, only: check, check_text, finish
  use host_probe, only: probe_t, seen
  use tendroforge_error, only: error_t
  use tendroforge_host, only: host_t, PHASE_EDGE, PHASE_FINAL, PHASE_ROUTES
  implicit none
  call test_ordering()
  call finish()

contains

  !> En una subrutina: valgrind cuenta como fuga los allocatable del programa principal.
  subroutine test_ordering()
    type(host_t) :: host, failing
    type(error_t), allocatable :: error

    seen = ''
    ! Registrados al revés de su fase, y dos en la misma: deben salir A C c D, con C antes que c.
    call host%init(error)
    call check('init sin error', .not. allocated(error))
    call host%use(probe_t(at=PHASE_FINAL, tag='D'))
    call host%use(probe_t(at=PHASE_ROUTES, tag='C'))
    call host%use(probe_t(at=PHASE_ROUTES, tag='c'))
    call host%use(probe_t(at=PHASE_EDGE, tag='A'))
    call host%configure(error)
    call check('configure sin error', .not. allocated(error))
    call check_text('orden por fase, estable dentro de la fase', seen, 'ACcD')

    seen = ''
    call failing%init(error)
    call failing%use(probe_t(at=PHASE_FINAL, tag='Z'))
    call failing%use(probe_t(at=PHASE_EDGE, tag='X', broken=.true.))
    call failing%configure(error)
    call check('un servicio roto devuelve su error', allocated(error))
    call check_text('y los siguientes no corren', seen, 'X')
  end subroutine test_ordering
end program test_host
