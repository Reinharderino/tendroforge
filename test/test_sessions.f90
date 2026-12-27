!> Usuarios, login, sesiones y CSRF contra PostgreSQL (DATABASE_URL), en un esquema propio.
program test_sessions
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t
  use tendroforge_auth, only: change_password, create_user, csrf_token, current_user_id, login, logout, &
                              use_sessions, SESSION_COOKIE
  use tendroforge_config, only: config_t, load_config
  use tendroforge_crypto, only: sha256_hex
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_text, only: to_text
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_sesiones_test'
  character(len=*), parameter :: EMAIL = 'ana@example.com', PASSWORD = 'una contraseña larga de verdad'
  !> Mismo formato, otros parámetros: generado con la CLI de referencia de Argon2.
  character(len=*), parameter :: OLD_HASH = &
    '$argon2id$v=19$m=65536,t=3,p=1$c2FsdmllamExMjM0NTY3OA$2aA2+LQYRQOFPXsgLn/XCu9RFS9fWLA9I0cNReJHLX0'
  character(len=*), parameter :: OLD_PASSWORD = 'contraseña vieja y larga'

  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error
  integer(int64) :: ana
  character(len=:), allocatable :: last_csrf  !< token CSRF que vio el último handler

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_sessions necesita DATABASE_URL'
  config%database_url = with_schema(config%database_url)
  config%migrations_dir = '/no/existe'
  config%database_migrate = .false.
  call use_database(app, config, error)
  call db_execute('drop schema if exists '//SCHEMA//' cascade', error=error)
  call db_execute('create schema '//SCHEMA, error=error)
  if (allocated(error)) error stop 'esquema'
  config%database_migrate = .true.
  call use_database(app, config, error)  ! ahora sí: crea el esquema del framework
  if (allocated(error)) error stop 'migraciones'
  call use_sessions(app, config)
  call app%get('/yo', who_am_i)
  call app%post('/accion', act)

  call test_users()
  call test_login_and_session()
  call test_csrf_and_origin()
  call test_logout_and_rotation()
  call test_expiry_and_disabled()
  call test_throttling()
  call test_rehash()
  call test_change_password()
  deallocate (last_csrf)  ! gfortran no libera los allocatable del programa principal al terminar
  call finish()

contains

  function with_schema(url) result(text)
    character(len=*), intent(in) :: url
    character(len=:), allocatable :: text
    if (index(url, '?') > 0) then
      text = url//'&options=-csearch_path%3D'//SCHEMA
    else
      text = url//'?options=-csearch_path%3D'//SCHEMA
    end if
  end function with_schema

  logical function failed_with(error, code)
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: code
    failed_with = allocated(error)
    if (failed_with) failed_with = error%code == code
  end function failed_with

  integer function count_of(sql)
    character(len=*), intent(in) :: sql
    type(result_t) :: result
    type(error_t), allocatable :: error
    call db_query(sql, result=result, error=error)
    count_of = -1
    if (.not. allocated(error)) count_of = result%as_int(1, 'n')
  end function count_of

  subroutine who_am_i(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    last_csrf = csrf_token(request)
    call response%text(to_text(int(current_user_id(request))))
  end subroutine who_am_i

  subroutine act(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%text('hecho')
  end subroutine act

  !> Valor de la cookie de sesión en un Set-Cookie, o ''.
  function session_from(response) result(token)
    type(response_t), intent(in) :: response
    character(len=:), allocatable :: token, header
    integer :: i, start, finish

    token = ''
    do i = 1, response%headers%count()
      if (response%headers%name_at(i) /= 'Set-Cookie') cycle
      header = response%headers%value_at(i)
      if (index(header, SESSION_COOKIE//'=') /= 1) cycle
      start = len(SESSION_COOKIE) + 2
      finish = index(header, ';') - 1
      token = header(start:finish)
    end do
  end function session_from

  function set_cookie_of(response) result(header)
    type(response_t), intent(in) :: response
    character(len=:), allocatable :: header
    integer :: i
    header = ''
    do i = 1, response%headers%count()
      if (response%headers%name_at(i) == 'Set-Cookie') header = response%headers%value_at(i)
    end do
  end function set_cookie_of

  subroutine sign_in(email_text, password_text, response, error, old_token)
    character(len=*), intent(in) :: email_text, password_text
    type(response_t), intent(out) :: response
    type(error_t), allocatable, intent(out) :: error
    character(len=*), intent(in), optional :: old_token
    type(request_t) :: request
    request = new_request('POST', '/login')
    request%client_ip = '203.0.113.7'
    if (present(old_token)) call request%add_header('Cookie', 'otra=1; '//SESSION_COOKIE//'='//old_token)
    call login(request, response, email_text, password_text, error)
  end subroutine sign_in

  subroutine send(method, path, token, response, csrf, origin, form)
    character(len=*), intent(in) :: method, path, token
    type(response_t), intent(out) :: response
    character(len=*), intent(in), optional :: csrf, origin, form
    type(request_t) :: request

    if (present(form)) then
      request = new_request(method, path, form)
      call request%add_header('Content-Type', 'application/x-www-form-urlencoded')
    else
      request = new_request(method, path)
    end if
    call request%add_header('Host', 'app.example.com')
    if (len(token) > 0) call request%add_header('Cookie', SESSION_COOKIE//'='//token)
    if (present(csrf)) call request%add_header('X-CSRF-Token', csrf)
    if (present(origin)) call request%add_header('Origin', origin)
    call app%handle(request, response)
  end subroutine send

  subroutine test_users()
    type(error_t), allocatable :: error
    integer(int64) :: other

    call create_user(EMAIL, PASSWORD, ana, error)
    call check('crea un usuario', .not. allocated(error) .and. ana > 0)
    call create_user('ANA@Example.com', PASSWORD, other, error)
    call check('el email no distingue mayusculas', failed_with(error, 'auth.email_taken'))
    call create_user('beto@example.com', 'corta', other, error)
    call check('contrasena corta', failed_with(error, 'auth.weak_password'))
    call create_user('sin-arroba', PASSWORD, other, error)
    call check('email invalido', failed_with(error, 'auth.invalid_email'))
    call check('guarda Argon2id, nunca la contrasena', count_of("select count(*) as n from tf_users "// &
               "where password_hash like '$argon2id$%' and position('larga' in password_hash) = 0") == 1)
  end subroutine test_users

  subroutine test_login_and_session()
    type(response_t) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token, cookie

    call sign_in(EMAIL, 'otra contraseña cualquiera', response, error)
    call check('contrasena equivocada', failed_with(error, 'auth.invalid_credentials'))
    call check('sin cookie si falla', len(session_from(response)) == 0)
    call sign_in('nadie@example.com', PASSWORD, response, error)
    call check('usuario inexistente: mismo error', failed_with(error, 'auth.invalid_credentials'))

    call sign_in('Ana@Example.com', PASSWORD, response, error)
    call check('login correcto', .not. allocated(error))
    token = session_from(response)
    cookie = set_cookie_of(response)
    call check('token de 256 bits', len(token) == 43)
    call check('cookie HttpOnly', index(cookie, '; HttpOnly') > 0)
    call check('cookie Secure', index(cookie, '; Secure') > 0)
    call check('cookie SameSite=Lax', index(cookie, '; SameSite=Lax') > 0)
    call check('cookie en toda la app', index(cookie, '; Path=/') > 0)
    call check('la base guarda el hash del token, no el token', &
               count_of("select count(*) as n from tf_sessions where token_hash = '"//sha256_hex(token)//"'") == 1 &
               .and. count_of("select count(*) as n from tf_sessions where token_hash = '"//token//"'") == 0)

    call send('GET', '/yo', token, response)
    call check_text('la cookie identifica al usuario', response%body, to_text(int(ana)))
    call send('GET', '/yo', '', response)
    call check_text('sin cookie es anonimo', response%body, '0')
    call send('GET', '/yo', 'token-inventado', response)
    call check_text('cookie desconocida es anonima', response%body, '0')
  end subroutine test_login_and_session

  subroutine test_csrf_and_origin()
    type(response_t) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token, csrf

    call sign_in(EMAIL, PASSWORD, response, error)
    token = session_from(response)
    csrf = session_csrf(token)
    call check('el handler ve un token CSRF', len(csrf) == 43)

    call send('POST', '/accion', token, response)
    call check('POST con sesion sin token CSRF es 403', response%status == 403)
    call send('POST', '/accion', token, response, csrf='x'//csrf(2:))
    call check('token CSRF equivocado es 403', response%status == 403)
    call send('POST', '/accion', token, response, csrf=csrf)
    call check('token CSRF en cabecera', response%status == 200)
    call send('POST', '/accion', token, response, form='_csrf='//csrf//'&x=1')
    call check('token CSRF en formulario', response%status == 200)
    call send('POST', '/accion', token, response, csrf=csrf, origin='https://evil.example')
    call check('Origin de otro sitio es 403 aunque traiga token', response%status == 403)
    call send('POST', '/accion', token, response, csrf=csrf, origin='https://app.example.com')
    call check('Origin del mismo sitio pasa', response%status == 200)
    call send('POST', '/accion', '', response, origin='https://evil.example')
    call check('POST anonimo de otro sitio es 403 (CSRF de login)', response%status == 403)
    call send('POST', '/accion', '', response)
    call check('POST anonimo del mismo sitio pasa', response%status == 200)
    call send('GET', '/yo', token, response, origin='https://evil.example')
    call check('GET no se bloquea', response%status == 200)
  end subroutine test_csrf_and_origin

  !> Lee el token CSRF de la sesión tal como lo ve un handler.
  function session_csrf(token) result(value)
    character(len=*), intent(in) :: token
    character(len=:), allocatable :: value
    type(request_t) :: request
    type(response_t) :: response
    request = new_request('GET', '/yo')
    call request%add_header('Cookie', SESSION_COOKIE//'='//token)
    call app%handle(request, response)
    value = last_csrf
  end function session_csrf

  subroutine test_logout_and_rotation()
    type(response_t) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: first, second
    type(request_t) :: request

    call sign_in(EMAIL, PASSWORD, response, error)
    first = session_from(response)
    call sign_in(EMAIL, PASSWORD, response, error, old_token=first)
    second = session_from(response)
    call check('un login nuevo cambia el token', first /= second)
    call send('GET', '/yo', first, response)
    call check_text('y borra la sesion anterior (fijacion de sesion)', response%body, '0')

    request = new_request('POST', '/logout')
    call request%add_header('Cookie', SESSION_COOKIE//'='//second)
    call logout(request, response)
    call check('logout borra la cookie', index(set_cookie_of(response), 'Max-Age=0') > 0)
    call send('GET', '/yo', second, response)
    call check_text('y la sesion deja de valer en el servidor', response%body, '0')
  end subroutine test_logout_and_rotation

  subroutine test_expiry_and_disabled()
    type(response_t) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token

    call sign_in(EMAIL, PASSWORD, response, error)
    token = session_from(response)
    call db_execute("update tf_sessions set last_seen_at = now() - interval '2 hours' where token_hash = '"// &
                    sha256_hex(token)//"'", error=error)
    call send('GET', '/yo', token, response)
    call check_text('vence por inactividad', response%body, '0')

    call sign_in(EMAIL, PASSWORD, response, error)
    token = session_from(response)
    call db_execute("update tf_sessions set expires_at = now() - interval '1 second' where token_hash = '"// &
                    sha256_hex(token)//"'", error=error)
    call send('GET', '/yo', token, response)
    call check_text('vence por edad maxima', response%body, '0')

    call sign_in(EMAIL, PASSWORD, response, error)
    token = session_from(response)
    call db_execute('update tf_users set disabled = true where id = '//to_text(int(ana)), error=error)
    call send('GET', '/yo', token, response)
    call check_text('un usuario deshabilitado pierde la sesion al instante', response%body, '0')
    call sign_in(EMAIL, PASSWORD, response, error)
    call check('y no puede entrar', failed_with(error, 'auth.invalid_credentials'))
    call db_execute('update tf_users set disabled = false where id = '//to_text(int(ana)), error=error)
  end subroutine test_expiry_and_disabled

  subroutine test_throttling()
    type(response_t) :: response
    type(error_t), allocatable :: error
    integer :: i

    do i = 1, 5
      call sign_in(EMAIL, 'equivocada numero '//to_text(i)//' larga', response, error)
    end do
    call sign_in(EMAIL, PASSWORD, response, error)
    call check('tras 5 fallos la cuenta se bloquea aunque la contrasena sea correcta', &
               failed_with(error, 'auth.throttled'))
    do i = 1, 6
      call sign_in('fantasma@example.com', 'equivocada numero '//to_text(i)//' larga', response, error)
    end do
    call check('el bloqueo aplica a emails inexistentes (no revela cuentas)', failed_with(error, 'auth.throttled'))
    call db_execute('delete from tf_login_failures', error=error)
    call sign_in(EMAIL, PASSWORD, response, error)
    call check('pasado el bloqueo vuelve a entrar', .not. allocated(error))
  end subroutine test_throttling

  subroutine test_rehash()
    type(response_t) :: response
    type(error_t), allocatable :: error
    type(sql_params_t) :: params

    call params%add(OLD_HASH)
    call db_execute("update tf_users set password_hash = $1 where id = "//to_text(int(ana)), params, error)
    call sign_in(EMAIL, OLD_PASSWORD, response, error)
    call check('entra con un hash de parametros viejos', .not. allocated(error))
    call check('y lo rehace con los actuales', count_of("select count(*) as n from tf_users where id = "// &
               to_text(int(ana))//" and password_hash like '$argon2id$v=19$m=19456,t=2,p=1$%'") == 1)
  end subroutine test_rehash

  subroutine test_change_password()
    type(response_t) :: response
    type(error_t), allocatable :: error
    type(request_t) :: request
    character(len=:), allocatable :: first, other, renewed
    character(len=*), parameter :: NEW = 'la nueva contraseña también larga'

    call sign_in(EMAIL, OLD_PASSWORD, response, error)
    first = session_from(response)
    call sign_in(EMAIL, OLD_PASSWORD, response, error)
    other = session_from(response)

    request = new_request('POST', '/clave')
    call change_password(request, response, OLD_PASSWORD, NEW, error)
    call check('sin sesion no se puede cambiar', failed_with(error, 'auth.not_signed_in'))

    request%user_id = ana
    call request%add_header('Cookie', SESSION_COOKIE//'='//first)
    call change_password(request, response, 'no es la actual pero es larga', NEW, error)
    call check('exige la contrasena actual', failed_with(error, 'auth.invalid_credentials'))
    call change_password(request, response, OLD_PASSWORD, 'corta', error)
    call check('la nueva tambien debe ser larga', failed_with(error, 'auth.weak_password'))
    call change_password(request, response, OLD_PASSWORD, NEW, error)
    call check('cambia la contrasena', .not. allocated(error))
    renewed = session_from(response)
    call check('abre una sesion nueva para este navegador', len(renewed) == 43 .and. renewed /= first)
    call send('GET', '/yo', other, response)
    call check_text('cierra las demas sesiones', response%body, '0')
    call send('GET', '/yo', renewed, response)
    call check_text('la sesion nueva vale', response%body, to_text(int(ana)))
    call sign_in(EMAIL, OLD_PASSWORD, response, error)
    call check('la vieja ya no entra', failed_with(error, 'auth.invalid_credentials'))
    call sign_in(EMAIL, NEW, response, error)
    call check('la nueva entra', .not. allocated(error))
  end subroutine test_change_password

end program test_sessions
