!> Arranque de una app, como `WebApplication.CreateBuilder()` de .NET o `express()` de Node.
!>
!>     type(host_t), target :: host
!>     call host%defaults()               ! cors, base de datos, sesiones, oidc, clientes de API, assets, health, admin
!>     call register_productos(host%app)  ! las rutas de la app, en cualquier orden respecto de los servicios
!>     call host%run()                    ! configura los servicios por fase, sirve, y termina con `stop 1` si algo falla
!>
!> Cada servicio implementa `service_t` y declara su `phase`: el orden de arranque es una propiedad del
!> servicio, no algo que cada `main` deba recordar. `run` configura en orden de fase (y, dentro de una fase,
!> en orden de registro) *después* de que la app registró sus rutas; por eso `api_docs` y `admin` ven todas.
module tendroforge_host
  use tendroforge_admin, only: use_admin
  use tendroforge_admin_panel, only: use_admin_panel
  use tendroforge_api_clients, only: use_api_clients
  use tendroforge_api_docs, only: use_api_docs
  use tendroforge_app, only: app_t
  use tendroforge_assets, only: use_assets
  use tendroforge_auth, only: use_sessions
  use tendroforge_config, only: config_t, load_config
  use tendroforge_cors, only: use_cors
  use tendroforge_database, only: use_database
  use tendroforge_error, only: error_t
  use tendroforge_health, only: register_health
  use tendroforge_log, only: log_error
  use tendroforge_oidc, only: use_oidc
  use tendroforge_server, only: run_server
  implicit none
  private
  public :: host_t, service_t, PHASE_EDGE, PHASE_DATA, PHASE_IDENTITY, PHASE_ROUTES, PHASE_DOCS, PHASE_FINAL

  !> Antes que todo middleware: CORS también cubre lo que corte otro.
  integer, parameter :: PHASE_EDGE = 10
  !> Base y migraciones, una vez en el maestro y antes del fork.
  integer, parameter :: PHASE_DATA = 20
  !> Sesiones, OIDC, clientes de API: dependen de la base.
  integer, parameter :: PHASE_IDENTITY = 30
  !> Rutas propias del framework (assets, health).
  integer, parameter :: PHASE_ROUTES = 50
  !> Ven todas las rutas ya registradas: panel y documentación.
  integer, parameter :: PHASE_DOCS = 80
  !> Sincroniza permisos y rol admin con las rutas completas.
  integer, parameter :: PHASE_FINAL = 90

  !> Contrato de un servicio. Un servicio nuevo extiende esto y se agrega con `host%use`.
  type, abstract :: service_t
  contains
    procedure(phase_i), deferred :: phase
    procedure(configure_i), deferred :: configure
  end type service_t

  abstract interface
    integer function phase_i(self)
      import :: service_t
      class(service_t), intent(in) :: self
    end function phase_i

    !> Registra rutas y middleware en `app`. Un `error` detiene el arranque.
    subroutine configure_i(self, app, config, error)
      import :: service_t, app_t, config_t, error_t
      class(service_t), intent(in) :: self
      type(app_t), intent(inout) :: app
      type(config_t), intent(in) :: config
      type(error_t), allocatable, intent(out) :: error
    end subroutine configure_i
  end interface

  type :: slot_t
    class(service_t), allocatable :: item
  end type slot_t

  type :: host_t
    type(app_t) :: app
    type(config_t) :: config
    type(slot_t), allocatable, private :: services(:)
    logical, private :: loaded = .false.
  contains
    procedure :: init
    procedure :: use
    procedure :: defaults
    procedure :: configure
    procedure :: run
    procedure, private :: add
  end type host_t

  integer, parameter :: CORS = 1, DATABASE = 2, SESSIONS = 3, OIDC = 4, API_CLIENTS = 5, ASSETS = 6, HEALTH = 7, &
                        ADMIN_PANEL = 8, API_DOCS = 9, ADMIN = 10

  !> Los servicios del framework: uno solo, con la fase y la llamada de cada uno.
  type, extends(service_t) :: builtin_t
    integer :: which = 0
  contains
    procedure :: phase => builtin_phase
    procedure :: configure => builtin_configure
  end type builtin_t

contains

  !> Lee la configuración del entorno. `run` lo hace solo si no se llamó antes.
  subroutine init(self, error)
    class(host_t), intent(inout) :: self
    type(error_t), allocatable, intent(out) :: error

    call load_config(self%config, error)
    self%loaded = .not. allocated(error)
  end subroutine init

  !> Agrega un servicio propio; se configura en `run`, según su fase.
  subroutine use(self, service)
    class(host_t), intent(inout) :: self
    class(service_t), intent(in) :: service
    call self%add(service)
  end subroutine use

  !> Lo estándar: todos los servicios del framework. Los que no tienen configuración (sin DATABASE_URL, sin
  !> CORS_ORIGINS...) no hacen nada.
  subroutine defaults(self)
    class(host_t), intent(inout) :: self
    integer :: which

    do which = CORS, ADMIN
      call self%add(builtin_t(which=which))
    end do
  end subroutine defaults

  !> Configura los servicios por fase. Es la primera mitad de `run`; aparte para probarla sin abrir un puerto.
  subroutine configure(self, error)
    class(host_t), intent(inout) :: self
    type(error_t), allocatable, intent(out) :: error
    integer :: i

    if (.not. self%loaded) call self%init(error)
    if (allocated(error) .or. .not. allocated(self%services)) return
    call sort_by_phase(self%services)
    do i = 1, size(self%services)
      call self%services(i)%item%configure(self%app, self%config, error)
      if (allocated(error)) return
    end do
  end subroutine configure

  !> Configura y sirve hasta SIGTERM. Si algo falla lo registra y termina con `stop 1`.
  subroutine run(self)
    class(host_t), intent(inout), target :: self
    type(error_t), allocatable :: error

    call self%configure(error)
    if (.not. allocated(error)) call run_server(self%app, self%config, error)
    if (allocated(error)) then
      call log_error(error%code//': '//error%message)
      stop 1, quiet=.true.
    end if
  end subroutine run

  subroutine add(self, service)
    class(host_t), intent(inout) :: self
    class(service_t), intent(in) :: service
    type(slot_t), allocatable :: grown(:)
    integer :: n, i

    n = 0
    if (allocated(self%services)) n = size(self%services)
    allocate (grown(n + 1))
    do i = 1, n
      call move_alloc(self%services(i)%item, grown(i)%item)
    end do
    allocate (grown(n + 1)%item, source=service)
    call move_alloc(grown, self%services)
  end subroutine add

  !> Inserción estable: servicios de la misma fase conservan el orden en que se agregaron.
  subroutine sort_by_phase(services)
    type(slot_t), intent(inout) :: services(:)
    type(slot_t) :: held
    integer :: i, j

    do i = 2, size(services)
      call move_alloc(services(i)%item, held%item)
      j = i - 1
      do while (j >= 1)
        if (services(j)%item%phase() <= held%item%phase()) exit
        call move_alloc(services(j)%item, services(j + 1)%item)
        j = j - 1
      end do
      call move_alloc(held%item, services(j + 1)%item)
    end do
  end subroutine sort_by_phase

  integer function builtin_phase(self) result(phase)
    class(builtin_t), intent(in) :: self

    select case (self%which)
    case (CORS)
      phase = PHASE_EDGE
    case (DATABASE)
      phase = PHASE_DATA
    case (SESSIONS, OIDC, API_CLIENTS)
      phase = PHASE_IDENTITY
    case (ASSETS, HEALTH)
      phase = PHASE_ROUTES
    case (ADMIN_PANEL, API_DOCS)
      phase = PHASE_DOCS
    case default
      phase = PHASE_FINAL
    end select
  end function builtin_phase

  subroutine builtin_configure(self, app, config, error)
    class(builtin_t), intent(in) :: self
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    type(error_t), allocatable, intent(out) :: error

    select case (self%which)
    case (CORS)
      call use_cors(app, config)
    case (DATABASE)
      call use_database(app, config, error)
    case (SESSIONS)
      call use_sessions(app, config)
    case (OIDC)
      call use_oidc(app, config)
    case (API_CLIENTS)
      call use_api_clients(app, config)
    case (ASSETS)
      call use_assets(app, config)
    case (HEALTH)
      call register_health(app)
    case (ADMIN_PANEL)
      call use_admin_panel(app, config)
    case (API_DOCS)
      call use_api_docs(app)
    case (ADMIN)
      call use_admin(app, config, error)
    end select
  end subroutine builtin_configure

end module tendroforge_host
