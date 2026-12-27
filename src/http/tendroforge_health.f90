!> Sondas para el orquestador.
module tendroforge_health
  use tendroforge_app, only: app_t
  use tendroforge_http, only: request_t, response_t
  implicit none
  private
  public :: register_health, is_health_path

  character(len=*), parameter :: LIVE_PATH = '/health/live'
  character(len=*), parameter :: READY_PATH = '/health/ready'

contains

  ! upgrade: /health/ready comprobará PostgreSQL cuando exista el cliente de base de datos.
  subroutine register_health(app)
    type(app_t), intent(inout) :: app
    call app%get(LIVE_PATH, show_ok)
    call app%get(READY_PATH, show_ok)
  end subroutine register_health

  pure logical function is_health_path(path)
    character(len=*), intent(in) :: path
    is_health_path = path == LIVE_PATH .or. path == READY_PATH
  end function is_health_path

  subroutine show_ok(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%json('{"status":"ok"}')
  end subroutine show_ok

end module tendroforge_health
