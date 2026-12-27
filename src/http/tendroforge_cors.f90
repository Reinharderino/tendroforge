!> CORS: deja que un frontend servido desde otro origen (React, Vue, Svelte...) llame a la API desde
!> el navegador. Lo configuran las variables CORS_*; sin orígenes, no hace nada.
!>
!> Nunca rechaza una petición: con un origen no permitido solo omite las cabeceras y es el navegador
!> el que bloquea la respuesta. Así no rompe formularios del mismo sitio, que también envían Origin.
module tendroforge_cors
  use tendroforge_app, only: app_t, next_t
  use tendroforge_config, only: config_t
  use tendroforge_http, only: request_t, response_t
  use tendroforge_text, only: string_t, to_text
  implicit none
  private
  public :: use_cors

  character(len=*), parameter :: EXPOSED_HEADERS = 'X-Request-Id'

  ! upgrade: una política por proceso, porque el middleware no recibe contexto; pasarla al app_t si
  ! algún día un proceso sirve varias apps con políticas distintas.
  type(string_t), allocatable, save :: allowed_origins(:)
  logical, save :: any_origin = .false., with_credentials = .false.
  character(len=:), allocatable, save :: allowed_headers, max_age

contains

  !> Regístralo antes que cualquier otro middleware: así también lleva CORS una respuesta cortada
  !> por otro (un 401, por ejemplo), y el frontend ve el error real en vez de un fallo de red.
  subroutine use_cors(app, config)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    integer :: i

    if (.not. allocated(config%cors_origins)) return
    if (size(config%cors_origins) == 0) return
    allowed_origins = config%cors_origins
    any_origin = .false.
    do i = 1, size(allowed_origins)
      if (allowed_origins(i)%text == '*') any_origin = .true.
    end do
    with_credentials = config%cors_credentials
    allowed_headers = ''
    if (allocated(config%cors_headers)) allowed_headers = config%cors_headers
    max_age = to_text(config%cors_max_age_s)
    call app%use(apply_cors)
  end subroutine use_cors

  recursive subroutine apply_cors(request, response, next)
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    class(next_t), intent(in) :: next
    character(len=:), allocatable :: origin
    logical :: preflight

    origin = request%header('origin')
    preflight = request%method == 'OPTIONS' .and. len(request%header('access-control-request-method')) > 0
    call next%run(request, response)
    if (len(origin) == 0) return

    call response%add_header('Vary', 'Origin')  ! la respuesta depende del origen: que no la mezclen las cachés
    if (.not. is_allowed(origin)) return
    if (any_origin .and. .not. with_credentials) then
      call response%add_header('Access-Control-Allow-Origin', '*')
    else
      call response%add_header('Access-Control-Allow-Origin', origin)
    end if
    if (with_credentials) call response%add_header('Access-Control-Allow-Credentials', 'true')
    if (preflight .and. response%status == 204) then
      ! Los métodos salen del Allow del OPTIONS automático: nunca se anuncia uno que no existe.
      call response%add_header('Access-Control-Allow-Methods', response%headers%get('Allow'))
      if (len(allowed_headers) > 0) call response%add_header('Access-Control-Allow-Headers', allowed_headers)
      call response%add_header('Access-Control-Max-Age', max_age)
    else
      call response%add_header('Access-Control-Expose-Headers', EXPOSED_HEADERS)
    end if
  end subroutine apply_cors

  !> Comparación exacta, también en el largo: Fortran ignora los espacios finales.
  logical function is_allowed(origin)
    character(len=*), intent(in) :: origin
    integer :: i

    is_allowed = any_origin
    if (is_allowed) return
    do i = 1, size(allowed_origins)
      if (len(allowed_origins(i)%text) /= len(origin)) cycle
      if (allowed_origins(i)%text == origin) then
        is_allowed = .true.
        return
      end if
    end do
  end function is_allowed

end module tendroforge_cors
