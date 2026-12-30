! GENERADO por forge build desde accounts_http.f90f. No editar: cambia el .f90f.
# 1 "accounts_http.f90f"
!> API JSON de cuentas: lo que usaría un frontend en React o Vue. El registro abierto (POST /api/users)
!> solo existe con ALLOW_SIGNUP=true; una app de negocio crearía las cuentas desde un panel.
module accounts_http
# 7 "accounts_http.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, fields_t, to_text
  use tendroforge, only: json_member, json_new
# 4 "accounts_http.f90f"
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, create_user, csrf_token, current_user_id, login, logout, AUTHENTICATED
  implicit none
  private
  public :: register_accounts

# 17 "accounts_http.f90"
  type, extends(json_object_t) :: credentials_t
    character(len=:), allocatable :: email
    character(len=:), allocatable :: password
  contains
    procedure :: from_json => credentials_t_from_json
    procedure :: from_fields => credentials_t_from_fields
    procedure :: write_json => credentials_t_write_json
  end type credentials_t
# 13 "accounts_http.f90f"

contains
# 29 "accounts_http.f90"
  recursive subroutine credentials_t_from_json(self, json, node, path, error)
    class(credentials_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_text(node, path, 'email', self%email, error, .true.)
    call json%read_text(node, path, 'password', self%password, error, .true.)
  end subroutine credentials_t_from_json

  subroutine credentials_t_from_fields(self, fields, error)
    class(credentials_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_text('email', self%email, error, .true.)
    call fields%read_text('password', self%password, error, .true.)
  end subroutine credentials_t_from_fields

  recursive subroutine credentials_t_write_json(self, out)
    class(credentials_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('email', self%email)
    call out%member_text('password', self%password)
    call out%raw('}')
  end subroutine credentials_t_write_json

# 15 "accounts_http.f90f"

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

# 76 "accounts_http.f90"
  subroutine sign_up(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 31 "accounts_http.f90f"
    type(credentials_t) :: credentials
    integer(int64) :: user_id

# 34 "accounts_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 34 "accounts_http.f90f"
      call request%read_json(credentials, error=tf_error)
      if (allocated(tf_error)) then
# 34 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 35 "accounts_http.f90f"
# 35 "accounts_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 35 "accounts_http.f90f"
      call create_user(credentials%email, credentials%password, user_id, error=tf_error)
      if (allocated(tf_error)) then
# 35 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 36 "accounts_http.f90f"
# 36 "accounts_http.f90f"
    call response%json(json_new(json_member('id', user_id)), 201)
# 37 "accounts_http.f90f"
# 114 "accounts_http.f90"
  end subroutine sign_up
# 38 "accounts_http.f90f"

# 118 "accounts_http.f90"
  subroutine sign_in(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 40 "accounts_http.f90f"
    type(credentials_t) :: credentials

# 42 "accounts_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 42 "accounts_http.f90f"
      call request%read_json(credentials, error=tf_error)
      if (allocated(tf_error)) then
# 42 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 43 "accounts_http.f90f"
# 43 "accounts_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 43 "accounts_http.f90f"
      call login(request, response, credentials%email, credentials%password, error=tf_error)
      if (allocated(tf_error)) then
# 43 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 44 "accounts_http.f90f"
    response%status = 204
# 153 "accounts_http.f90"
  end subroutine sign_in
# 46 "accounts_http.f90f"

# 157 "accounts_http.f90"
  subroutine sign_out(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 48 "accounts_http.f90f"
    call logout(request, response)
    response%status = 204
# 165 "accounts_http.f90"
  end subroutine sign_out
# 51 "accounts_http.f90f"

  !> El frontend guarda el token CSRF y lo manda en X-CSRF-Token en cada POST, PUT, PATCH o DELETE.
# 170 "accounts_http.f90"
  subroutine show_me(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 54 "accounts_http.f90f"
# 54 "accounts_http.f90f"
    call response%json(json_new(json_member('id', current_user_id(request))//json_member('csrf', &
        csrf_token(request))))
# 55 "accounts_http.f90f"
# 180 "accounts_http.f90"
  end subroutine show_me
# 56 "accounts_http.f90f"

end module accounts_http
