!> API JSON de cuentas: lo que usaría un frontend en React o Vue. El registro abierto (POST /api/users)
!> solo existe con ALLOW_SIGNUP=true; una app de negocio crearía las cuentas desde un panel.
module accounts_http
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, create_user, csrf_token, current_user_id, error_t, json_string, json_t, login, &
                         logout, request_t, response_t, to_text, AUTHENTICATED
  implicit none
  private
  public :: register_accounts

contains

  subroutine register_accounts(app)
    type(app_t), intent(inout) :: app
    character(len=8) :: allow_signup
    call get_environment_variable('ALLOW_SIGNUP', allow_signup)
    if (allow_signup == 'true') call app%post('/api/users', sign_up, summary='Crea una cuenta.', &
      request_example='{"email": "ana@example.com", "password": "una clave larga"}', response_example='{"id": 1}')
    call app%post('/api/session', sign_in, summary='Abre sesión: deja la cookie de sesión y responde 204.', &
                  request_example='{"email": "ana@example.com", "password": "una clave larga"}')
    call app%delete('/api/session', sign_out, permission=AUTHENTICATED, &
                    summary='Cierra la sesión. Exige X-CSRF-Token.')
    call app%get('/api/me', show_me, permission=AUTHENTICATED, summary='La cuenta de la sesión y su token CSRF.', &
                 response_example='{"id": 1, "csrf": "..."}')
  end subroutine register_accounts

  !> {"email": "...", "password": "..."}
  subroutine read_credentials(request, response, email, password, ok)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=:), allocatable, intent(out) :: email, password
    logical, intent(out) :: ok
    type(json_t) :: body
    type(error_t), allocatable :: error

    call request%read_json(body, error)
    if (.not. allocated(error)) call body%get_text('/email', email, error)
    if (.not. allocated(error)) call body%get_text('/password', password, error)
    ok = .not. allocated(error)
    if (ok) return
    select case (error%code)
    case ('json.content_type'); call response%problem(415, error%message)
    case ('json.invalid', 'json.too_deep'); call response%problem(400, error%message)
    case default; call response%problem(422, error%message)
    end select
  end subroutine read_credentials

  subroutine sign_up(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=:), allocatable :: email, password
    type(error_t), allocatable :: error
    integer(int64) :: user_id
    logical :: ok

    call read_credentials(request, response, email, password, ok)
    if (.not. ok) return
    call create_user(email, password, user_id, error)
    if (.not. allocated(error)) then
      call response%json('{"id":'//to_text(int(user_id))//'}', 201)
      return
    end if
    select case (error%code)
    case ('auth.email_taken'); call response%problem(409, error%message)
    case ('auth.invalid_email', 'auth.weak_password'); call response%problem(422, error%message)
    case default; call response%problem(503, 'No se pudo crear la cuenta')
    end select
  end subroutine sign_up

  subroutine sign_in(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=:), allocatable :: email, password
    type(error_t), allocatable :: error
    logical :: ok

    call read_credentials(request, response, email, password, ok)
    if (.not. ok) return
    call login(request, response, email, password, error)
    if (.not. allocated(error)) then
      response%status = 204
      return
    end if
    select case (error%code)
    case ('auth.invalid_credentials'); call response%problem(401, error%message)
    case ('auth.throttled'); call response%problem(429, error%message)
    case default; call response%problem(503, 'No se pudo iniciar sesión')
    end select
  end subroutine sign_in

  subroutine sign_out(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call logout(request, response)
    response%status = 204
  end subroutine sign_out

  !> El frontend guarda el token CSRF y lo manda en X-CSRF-Token en cada POST, PUT, PATCH o DELETE.
  subroutine show_me(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call response%json('{"id":'//to_text(int(current_user_id(request)))//',"csrf":'// &
                       json_string(csrf_token(request))//'}')
  end subroutine show_me

end module accounts_http
