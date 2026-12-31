!> Sondas para el orquestador. `live` solo dice que el proceso responde; `ready`, además, que sus
!> dependencias (la base de datos, por ejemplo) están disponibles.
module tendroforge_health
  use tendroforge_app, only: app_t
  use tendroforge_http, only: request_t, response_t
  implicit none
  private
  public :: register_health, is_health_path, add_readiness_check, readiness_check_i, service_ready

  character(len=*), parameter :: LIVE_PATH = '/health/live'
  character(len=*), parameter :: READY_PATH = '/health/ready'

  abstract interface
    !> Devuelve falso si la dependencia no está disponible.
    logical function readiness_check_i()
    end function readiness_check_i
  end interface

  type :: check_t
    procedure(readiness_check_i), pointer, nopass :: run => null()
  end type check_t

  ! Una lista por proceso, como el resto del estado de las sondas.
  type(check_t), allocatable, save :: checks(:)

contains

  !> ¿Pasan todas las comprobaciones de `/health/ready`? Lo usa la portada para mostrar el estado.
  logical function service_ready()
    integer :: i

    service_ready = .true.
    if (.not. allocated(checks)) return
    do i = 1, size(checks)
      if (.not. checks(i)%run()) service_ready = .false.
    end do
  end function service_ready

  subroutine register_health(app)
    type(app_t), intent(inout) :: app
    call app%get(LIVE_PATH, show_live, summary='El proceso responde.', response_example='{"status": "ok"}')
    call app%get(READY_PATH, show_ready, summary='Listo para atender: pasan las comprobaciones registradas.', &
                 response_example='{"status": "ok"}')
  end subroutine register_health

  !> Lo usan los módulos que traen una dependencia, como `use_database`.
  subroutine add_readiness_check(check)
    procedure(readiness_check_i) :: check
    type(check_t) :: entry

    entry%run => check
    if (.not. allocated(checks)) allocate (checks(0))
    checks = [checks, entry]
  end subroutine add_readiness_check

  pure logical function is_health_path(path)
    character(len=*), intent(in) :: path
    is_health_path = path == LIVE_PATH .or. path == READY_PATH
  end function is_health_path

  subroutine show_live(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%json('{"status":"ok"}')
  end subroutine show_live

  subroutine show_ready(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response

    if (.not. service_ready()) then
      call response%problem(503, 'Una dependencia no está disponible')
      return
    end if
    if (request%method /= '') call response%json('{"status":"ok"}')
  end subroutine show_ready

end module tendroforge_health
