! GENERADO por forge build desde accounts_http.f90f. No editar: cambia el .f90f.
# 1 "accounts_http.f90f"
!> API JSON de cuentas: lo que usaría un frontend en React o Vue. El registro abierto (POST /api/users)
!> solo existe con ALLOW_SIGNUP=true; una app de negocio crearía las cuentas desde un panel.
module accounts_http
# 7 "accounts_http.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, to_text
# 4 "accounts_http.f90f"
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, create_user, csrf_token, current_user_id, login, logout, AUTHENTICATED
  implicit none
  private
  public :: register_accounts

# 16 "accounts_http.f90"
  type, extends(json_object_t) :: credentials_t
    character(len=:), allocatable :: email
    character(len=:), allocatable :: password
  contains
    procedure :: from_json => credentials_t_from_json
    procedure :: write_json => credentials_t_write_json
  end type credentials_t
# 13 "accounts_http.f90f"

# 26 "accounts_http.f90"
  type, extends(json_object_t) :: created_t
    integer(int64) :: id
  contains
    procedure :: from_json => created_t_from_json
    procedure :: write_json => created_t_write_json
  end type created_t
# 17 "accounts_http.f90f"

# 35 "accounts_http.f90"
  type, extends(json_object_t) :: me_t
    integer(int64) :: id
    character(len=:), allocatable :: csrf
  contains
    procedure :: from_json => me_t_from_json
    procedure :: write_json => me_t_write_json
  end type me_t
# 22 "accounts_http.f90f"

contains
# 46 "accounts_http.f90"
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

  recursive subroutine credentials_t_write_json(self, out)
    class(credentials_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('email', self%email)
    call out%member_text('password', self%password)
    call out%raw('}')
  end subroutine credentials_t_write_json

  recursive subroutine created_t_from_json(self, json, node, path, error)
    class(created_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_int64(node, path, 'id', self%id, error, required=.true.)
  end subroutine created_t_from_json

  recursive subroutine created_t_write_json(self, out)
    class(created_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_int64('id', self%id)
    call out%raw('}')
  end subroutine created_t_write_json

  recursive subroutine me_t_from_json(self, json, node, path, error)
    class(me_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_int64(node, path, 'id', self%id, error, required=.true.)
    call json%read_text(node, path, 'csrf', self%csrf, error, .true.)
  end subroutine me_t_from_json

  recursive subroutine me_t_write_json(self, out)
    class(me_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_int64('id', self%id)
    call out%member_text('csrf', self%csrf)
    call out%raw('}')
  end subroutine me_t_write_json

# 24 "accounts_http.f90f"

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

# 127 "accounts_http.f90"
  subroutine sign_up(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 40 "accounts_http.f90f"
    type(credentials_t) :: credentials
    type(created_t) :: user

    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 43 "accounts_http.f90f"
      call request%read_json(credentials, error=tf_error)
      if (allocated(tf_error)) then
# 43 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 44 "accounts_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 44 "accounts_http.f90f"
      call create_user(credentials%email, credentials%password, user%id, error=tf_error)
      if (allocated(tf_error)) then
# 44 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 45 "accounts_http.f90f"
    call response%json(user, 201)
# 161 "accounts_http.f90"
  end subroutine sign_up
# 47 "accounts_http.f90f"

# 165 "accounts_http.f90"
  subroutine sign_in(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 49 "accounts_http.f90f"
    type(credentials_t) :: credentials

    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 51 "accounts_http.f90f"
      call request%read_json(credentials, error=tf_error)
      if (allocated(tf_error)) then
# 51 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 52 "accounts_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 52 "accounts_http.f90f"
      call login(request, response, credentials%email, credentials%password, error=tf_error)
      if (allocated(tf_error)) then
# 52 "accounts_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 53 "accounts_http.f90f"
    response%status = 204
# 198 "accounts_http.f90"
  end subroutine sign_in
# 55 "accounts_http.f90f"

# 202 "accounts_http.f90"
  subroutine sign_out(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 57 "accounts_http.f90f"
    call logout(request, response)
    response%status = 204
# 210 "accounts_http.f90"
  end subroutine sign_out
# 60 "accounts_http.f90f"

  !> El frontend guarda el token CSRF y lo manda en X-CSRF-Token en cada POST, PUT, PATCH o DELETE.
# 215 "accounts_http.f90"
  subroutine show_me(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 63 "accounts_http.f90f"
    type(me_t) :: me

    me%id = current_user_id(request)
    me%csrf = csrf_token(request)
    call response%json(me)
# 226 "accounts_http.f90"
  end subroutine show_me
# 69 "accounts_http.f90f"

end module accounts_http
