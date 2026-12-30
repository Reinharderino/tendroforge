!> Usuarios, login, sesiones y CSRF.
!>
!>     call use_sessions(app, config)              ! en main, después de use_cors y use_database
!>     call login(request, response, email, password, error)
!>     if (has_permission(request, 'productos.editar')) ...
!>
!> La sesión es un token aleatorio de 256 bits en la cookie `__Host-tf_session` (HttpOnly, Secure,
!> SameSite=Lax); la base guarda solo su SHA-256. Vence por inactividad y por edad máxima, y se
!> invalida al instante con logout, revoke_sessions o deshabilitando al usuario.
!>
!> En POST, PUT, PATCH y DELETE:
!> - con sesión, se exige el token CSRF de la sesión (cabecera X-CSRF-Token o campo _csrf), comparado
!>   en tiempo constante;
!> - siempre, un Origin de otro sitio que no esté en CORS_ORIGINS se rechaza. Cubre también el CSRF de
!>   login, donde todavía no hay sesión ni token.
!>
!> Login: mismo error y mismo tiempo exista o no la cuenta; límite de fallos por email (aunque no
!> exista, para no revelar cuáles existen) y por IP; rotación del token en cada login, contra la
!> fijación de sesión; rehash automático si cambian los parámetros de Argon2id.
module tendroforge_auth
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_app, only: app_t, next_t
  use tendroforge_audit, only: audit
  use tendroforge_config, only: config_t
  use tendroforge_crypto, only: hash_password, needs_rehash, random_token, secure_equals, sha256_hex, &
                                verify_password
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: request_t, response_t
  use tendroforge_log, only: log_error
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: is_valid_utf8, string_t, to_lower, to_text
  implicit none
  private
  public :: use_sessions, create_user, login, logout, revoke_sessions, current_user_id, csrf_token, &
            has_permission, define_role, grant_permission, assign_role, remove_role, start_session, change_password, &
            is_throttled, record_failure, clear_failures, matches_decoy, SESSION_COOKIE, &
            MIN_PASSWORD_LENGTH

  character(len=*), parameter :: SESSION_COOKIE = '__Host-tf_session'
  integer, parameter :: MIN_PASSWORD_LENGTH = 12        !< caracteres, no bytes (NIST 800-63B)
  integer, parameter :: MAX_PASSWORD_BYTES = 1024
  integer, parameter :: EMAIL_FAILURE_LIMIT = 5, IP_FAILURE_LIMIT = 20
  integer, parameter :: FAILURE_WINDOW_S = 900, LOCK_S = 900
  integer, parameter :: TOUCH_AFTER_S = 60
  integer, parameter :: MAX_NAME = 100
  character(len=*), parameter :: NAME_CHARACTERS = 'abcdefghijklmnopqrstuvwxyz0123456789._:-'              !< last_seen_at se actualiza como mucho una vez por minuto

  ! Configuración del proceso, fijada por use_sessions. El middleware no recibe contexto.
  integer, save :: idle_timeout_s = 3600, max_age_s = 43200
  type(string_t), allocatable, save :: trusted_origins(:)
  !> Hash de una contraseña que nadie conoce: se verifica contra él cuando la cuenta no existe, para que
  !> el tiempo de respuesta no revele qué emails están registrados.
  character(len=:), allocatable, save :: decoy_hash

contains

  subroutine use_sessions(app, config)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    type(error_t), allocatable :: error
    integer :: i

    ! Sin base de datos no hay dónde guardar sesiones: no se registra nada, como en use_database.
    if (.not. allocated(config%database_url)) return
    if (len(config%database_url) == 0) return
    idle_timeout_s = config%session_idle_timeout_s
    max_age_s = config%session_max_age_s
    if (allocated(trusted_origins)) deallocate (trusted_origins)
    allocate (trusted_origins(0))
    if (allocated(config%cors_origins)) then
      deallocate (trusted_origins)
      allocate (trusted_origins(size(config%cors_origins)))
      do i = 1, size(config%cors_origins)
        trusted_origins(i)%text = config%cors_origins(i)%text
      end do
    end if
    call hash_password(random_token(), decoy_hash, error)
    if (allocated(error)) error stop 'tendroforge: no se pudo preparar el hash señuelo'
    call app%use(authenticate)
  end subroutine use_sessions

  pure integer(int64) function current_user_id(request)
    type(request_t), intent(in) :: request
    current_user_id = request%user_id
  end function current_user_id

  !> Para incluirlo en formularios (`_csrf`) o entregarlo a un frontend (cabecera X-CSRF-Token).
  function csrf_token(request) result(token)
    type(request_t), intent(in) :: request
    character(len=:), allocatable :: token
    token = ''
    if (allocated(request%csrf_token)) token = request%csrf_token
  end function csrf_token

  !> Vale para usuarios con sesión y para clientes de API con token Bearer.
  logical function has_permission(request, permission)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: permission
    has_permission = .false.
    if (request%user_id <= 0 .and. request%client_id <= 0) return
    if (.not. allocated(request%permissions) .or. len(permission) == 0) return
    has_permission = index(request%permissions, ' '//permission//' ') > 0
  end function has_permission

  ! ---- Usuarios ----

  subroutine create_user(email, password, user_id, error)
    character(len=*), intent(in) :: email, password
    integer(int64), intent(out) :: user_id
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: encoded
    type(sql_params_t) :: params
    type(result_t) :: result

    user_id = 0
    if (.not. is_email(email)) then
      call fail(error, 'auth.invalid_email', 'El email no es válido')
      return
    end if
    call check_password(password, error)
    if (allocated(error)) return
    call hash_password(password, encoded, error)
    if (allocated(error)) return
    call params%add(trim(email))
    call params%add(encoded)
    call db_query('INSERT INTO tf_users (email, password_hash) VALUES ($1, $2) RETURNING id', params, result, error)
    if (allocated(error)) then
      if (error%code == 'db.unique_violation') call fail(error, 'auth.email_taken', 'Ese email ya está registrado')
      return
    end if
    user_id = result%as_int64(1, 'id')
  end subroutine create_user

  subroutine check_password(password, error)
    character(len=*), intent(in) :: password
    type(error_t), allocatable, intent(out) :: error
    if (len(password) > MAX_PASSWORD_BYTES .or. .not. is_valid_utf8(password)) then
      call fail(error, 'auth.weak_password', 'La contraseña no es válida')
    else if (character_count(password) < MIN_PASSWORD_LENGTH) then
      call fail(error, 'auth.weak_password', 'La contraseña debe tener al menos '//to_text(MIN_PASSWORD_LENGTH)// &
                ' caracteres')
    end if
  end subroutine check_password

  !> Caracteres UTF-8: cuenta los bytes que no son de continuación (10xxxxxx).
  pure integer function character_count(text)
    character(len=*), intent(in) :: text
    integer :: i
    character_count = 0
    do i = 1, len(text)
      if (iand(ichar(text(i:i)), 192) /= 128) character_count = character_count + 1
    end do
  end function character_count

  !> Validación de forma, no de existencia: un @ con algo a cada lado, sin espacios ni controles.
  pure logical function is_email(email)
    character(len=*), intent(in) :: email
    integer :: at, i

    is_email = .false.
    if (len_trim(email) < 3 .or. len_trim(email) > 254) return
    at = index(email, '@')
    if (at <= 1 .or. at >= len_trim(email) .or. at > 65) return
    if (index(email(at + 1:), '@') > 0) return
    do i = 1, len_trim(email)
      if (ichar(email(i:i)) <= 32 .or. ichar(email(i:i)) == 127) return
    end do
    is_email = index(email(at + 1:len_trim(email)), '.') > 0
  end function is_email

  ! ---- Roles y permisos ----
  ! Los permisos son nombres libres que la app define en sus rutas (`productos.editar`); un rol los
  ! agrupa y se asigna a usuarios. Todo es idempotente: sirve para sembrar roles al arrancar.

  subroutine define_role(role, error)
    character(len=*), intent(in) :: role
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    if (.not. is_name(role, error)) return
    call params%add(role)
    call db_execute('INSERT INTO tf_roles (name) VALUES ($1) ON CONFLICT (name) DO NOTHING', params, error)
  end subroutine define_role

  subroutine grant_permission(role, permission, error)
    character(len=*), intent(in) :: role, permission
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params, catalog
    integer :: affected

    if (.not. is_name(role, error)) return
    if (.not. is_name(permission, error)) return
    call catalog%add(permission)
    call db_execute('INSERT INTO tf_permissions (name) VALUES ($1) ON CONFLICT DO NOTHING', catalog, error)
    if (allocated(error)) return
    call params%add(role)
    call params%add(permission)
    call db_execute('INSERT INTO tf_role_permissions (role_id, permission) SELECT id, $2 FROM tf_roles '// &
                    'WHERE name = $1 ON CONFLICT DO NOTHING', params, error, affected)
    if (.not. allocated(error)) call require_role(role, error)
  end subroutine grant_permission

  !> Vale desde la siguiente petición del usuario: los permisos se leen con la sesión. Con `expires_at`
  !> (ISO 8601, como 2027-01-31T18:00:00Z) el rol vence solo; volver a asignarlo cambia el vencimiento.
  subroutine assign_role(user_id, role, error, expires_at, granted_by)
    integer(int64), intent(in) :: user_id
    character(len=*), intent(in) :: role
    type(error_t), allocatable, intent(out) :: error
    character(len=*), intent(in), optional :: expires_at
    integer(int64), intent(in), optional :: granted_by
    type(sql_params_t) :: params

    if (.not. is_name(role, error)) return
    call require_role(role, error)
    if (allocated(error)) return
    call params%add(user_id)
    call params%add(role)
    if (present(expires_at)) then
      if (len(expires_at) > 0) then
        call params%add(expires_at)
      else
        call params%add_null()
      end if
    else
      call params%add_null()
    end if
    if (present(granted_by)) then
      call params%add(granted_by)
    else
      call params%add_null()
    end if
    call db_execute('INSERT INTO tf_user_roles (user_id, role_id, expires_at, granted_by) '// &
                    'SELECT $1, id, $3::timestamptz, $4 FROM tf_roles WHERE name = $2 '// &
                    'ON CONFLICT (user_id, role_id) DO UPDATE SET expires_at = EXCLUDED.expires_at, '// &
                    'granted_by = EXCLUDED.granted_by, granted_at = now()', params, error)
    if (allocated(error)) then
      if (error%code == 'db.invalid_value') call fail(error, 'auth.invalid_date', 'La fecha de vencimiento no es válida')
    end if
  end subroutine assign_role

  subroutine remove_role(user_id, role, error)
    integer(int64), intent(in) :: user_id
    character(len=*), intent(in) :: role
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    call params%add(user_id)
    call params%add(role)
    call db_execute('DELETE FROM tf_user_roles WHERE user_id = $1 AND role_id = '// &
                    '(SELECT id FROM tf_roles WHERE name = $2)', params, error)
  end subroutine remove_role

  subroutine require_role(role, error)
    character(len=*), intent(in) :: role
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    type(result_t) :: result
    call params%add(role)
    call db_query('SELECT count(*) AS n FROM tf_roles WHERE name = $1', params, result, error)
    if (allocated(error)) return
    if (result%as_int(1, 'n') == 0) call fail(error, 'auth.unknown_role', 'No existe el rol "'//role//'"')
  end subroutine require_role

  !> Minúsculas, dígitos y . _ : - : sin espacios, que separan los permisos de una sesión.
  logical function is_name(name, error)
    character(len=*), intent(in) :: name
    type(error_t), allocatable, intent(out) :: error
    is_name = len(name) > 0 .and. len(name) <= MAX_NAME .and. verify(name, NAME_CHARACTERS) == 0
    if (.not. is_name) call fail(error, 'auth.invalid_name', 'Nombre de rol o permiso inválido: "'//name//'"')
  end function is_name

  ! ---- Login ----

  !> Si funciona, deja en `response` la cookie de una sesión nueva. Errores: auth.invalid_credentials
  !> (sin distinguir cuenta inexistente, contraseña equivocada o cuenta deshabilitada), auth.throttled
  !> (demasiados fallos recientes) o db.*.
  subroutine login(request, response, email, password, error)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: email, password
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params, rehash
    type(result_t) :: account
    character(len=:), allocatable :: email_key, ip_key, stored, encoded
    integer(int64) :: user_id
    logical :: usable, matches

    email_key = 'email:'//to_lower(trim(email))
    ip_key = 'ip:'//request%client_ip
    if (is_throttled(email_key, ip_key, error)) then
      if (.not. allocated(error)) then
        call fail(error, 'auth.throttled', 'Demasiados intentos; espera unos minutos')
        call audit(request, 'auth.login_throttled', 'email', to_lower(trim(email)))
      end if
      return
    end if

    call params%add(trim(email))
    call db_query('SELECT id, password_hash, disabled FROM tf_users WHERE lower(email) = lower($1)', params, &
                  account, error)
    if (allocated(error)) return
    usable = account%rows() == 1
    if (usable) usable = .not. account%is_null(1, 'password_hash') .and. .not. account%as_logical(1, 'disabled')
    if (usable .and. len(password) <= MAX_PASSWORD_BYTES) then
      stored = account%as_text(1, 'password_hash')
      matches = verify_password(password, stored)
    else
      matches = verify_password(password, decoy_hash)  ! mismo trabajo, mismo tiempo
      matches = .false.
    end if
    if (.not. matches) then
      call record_failure(email_key, EMAIL_FAILURE_LIMIT)
      if (len(request%client_ip) > 0) call record_failure(ip_key, IP_FAILURE_LIMIT)
      call fail(error, 'auth.invalid_credentials', 'Email o contraseña incorrectos')
      call audit(request, 'auth.login_failed', 'email', to_lower(trim(email)))
      return
    end if

    user_id = account%as_int64(1, 'id')
    call clear_failures(email_key)
    if (needs_rehash(stored)) then
      call hash_password(password, encoded, error)
      if (.not. allocated(error)) then
        call rehash%add(encoded)
        call rehash%add(user_id)
        call db_execute('UPDATE tf_users SET password_hash = $1 WHERE id = $2', rehash, error)
      end if
      if (allocated(error)) call log_error('could not rehash password of user '//to_text(int(user_id)))
      if (allocated(error)) deallocate (error)
    end if
    call start_session(request, response, user_id, error)
    if (.not. allocated(error)) call audit(request, 'auth.login', 'user', to_text(int(user_id)))
  end subroutine login

  !> Cambia la contraseña de quien tiene la sesión. Exige la actual (una sesión robada no basta), cierra
  !> todas las sesiones del usuario y abre una nueva para este navegador. Errores: auth.not_signed_in,
  !> auth.invalid_credentials (la actual no coincide), auth.throttled, auth.weak_password o db.*.
  subroutine change_password(request, response, current_password, new_password, error)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: current_password, new_password
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params, update
    type(result_t) :: account
    character(len=:), allocatable :: encoded, key

    if (request%user_id <= 0) then
      call fail(error, 'auth.not_signed_in', 'Hace falta iniciar sesión')
      return
    end if
    key = 'user:'//to_text(int(request%user_id))
    if (is_throttled(key, key, error)) then
      if (.not. allocated(error)) call fail(error, 'auth.throttled', 'Demasiados intentos; espera unos minutos')
      return
    end if
    call params%add(request%user_id)
    call db_query('SELECT password_hash FROM tf_users WHERE id = $1', params, account, error)
    if (allocated(error)) return
    if (account%rows() /= 1) then
      call fail(error, 'auth.not_signed_in', 'Hace falta iniciar sesión')
      return
    end if
    if (account%is_null(1, 'password_hash')) then
      call fail(error, 'auth.invalid_credentials', 'Esta cuenta entra con un proveedor externo')
      return
    end if
    if (.not. verify_password(current_password, account%as_text(1, 'password_hash'))) then
      call record_failure(key, EMAIL_FAILURE_LIMIT)
      call fail(error, 'auth.invalid_credentials', 'La contraseña actual no es correcta')
      return
    end if
    call check_password(new_password, error)
    if (allocated(error)) return
    call hash_password(new_password, encoded, error)
    if (allocated(error)) return
    call update%add(encoded)
    call update%add(request%user_id)
    call db_execute('UPDATE tf_users SET password_hash = $1 WHERE id = $2', update, error)
    if (allocated(error)) return
    call clear_failures(key)
    call revoke_sessions(request%user_id, error)
    if (.not. allocated(error)) call start_session(request, response, request%user_id, error)
    if (.not. allocated(error)) call audit(request, 'auth.password_changed', 'user', to_text(int(request%user_id)))
  end subroutine change_password

  !> Crea una sesión nueva y borra la que traía la petición: el token cambia en cada login. La usa login
  !> y también el login con OIDC, una vez que el proveedor confirmó la identidad.
  subroutine start_session(request, response, user_id, error)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64), intent(in) :: user_id
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    character(len=:), allocatable :: token

    call forget_session(request%cookie(SESSION_COOKIE))
    call db_execute('DELETE FROM tf_sessions WHERE expires_at < now()', error=error)
    if (allocated(error)) return
    token = random_token()
    call params%add(sha256_hex(token))
    call params%add(user_id)
    call params%add(random_token())
    call params%add(max_age_s)
    call db_execute('INSERT INTO tf_sessions (token_hash, user_id, csrf_token, expires_at) '// &
                    'VALUES ($1, $2, $3, now() + make_interval(secs => $4))', params, error)
    if (allocated(error)) return
    call response%set_cookie(SESSION_COOKIE, token, max_age_s)
  end subroutine start_session

  subroutine logout(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%user_id > 0) call audit(request, 'auth.logout', 'user', to_text(int(request%user_id)))
    call forget_session(request%cookie(SESSION_COOKIE))
    call response%clear_cookie(SESSION_COOKIE)
  end subroutine logout

  !> Cierra todas las sesiones de un usuario: tras cambiar la contraseña o ante una cuenta comprometida.
  subroutine revoke_sessions(user_id, error)
    integer(int64), intent(in) :: user_id
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    call params%add(user_id)
    call db_execute('DELETE FROM tf_sessions WHERE user_id = $1', params, error)
  end subroutine revoke_sessions

  subroutine forget_session(token)
    character(len=*), intent(in) :: token
    type(sql_params_t) :: params
    type(error_t), allocatable :: error
    if (len(token) == 0) return
    call params%add(sha256_hex(token))
    call db_execute('DELETE FROM tf_sessions WHERE token_hash = $1', params, error)
    if (allocated(error)) call log_error('could not delete a session: '//error%code)
  end subroutine forget_session

  logical function is_throttled(email_key, ip_key, error)
    character(len=*), intent(in) :: email_key, ip_key
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    type(result_t) :: result

    call params%add(email_key)
    call params%add(ip_key)
    call db_query('SELECT count(*) AS n FROM tf_login_failures WHERE key IN ($1, $2) AND locked_until > now()', &
                  params, result, error)
    is_throttled = allocated(error)
    if (.not. is_throttled) is_throttled = result%as_int(1, 'n') > 0
  end function is_throttled

  !> Verifica contra el hash señuelo: mismo trabajo que una verificación real, siempre falso. Para que el
  !> tiempo de respuesta no revele si una cuenta o un cliente existe.
  logical function matches_decoy(secret)
    character(len=*), intent(in) :: secret
    matches_decoy = verify_password(secret, decoy_hash)
    matches_decoy = .false.
  end function matches_decoy

  !> Cuenta fallos en una ventana; al llegar al límite, bloquea la clave por LOCK_S segundos.
  subroutine record_failure(key, limit)
    character(len=*), intent(in) :: key
    integer, intent(in) :: limit
    type(sql_params_t) :: params
    type(error_t), allocatable :: error

    call params%add(key)
    call params%add(FAILURE_WINDOW_S)
    call params%add(limit)
    call params%add(LOCK_S)
    call db_execute( &
      'INSERT INTO tf_login_failures AS f (key, failures, window_start) VALUES ($1, 1, now()) '// &
      'ON CONFLICT (key) DO UPDATE SET '// &
      'failures = CASE WHEN f.window_start < now() - make_interval(secs => $2) THEN 1 ELSE f.failures + 1 END, '// &
      'window_start = CASE WHEN f.window_start < now() - make_interval(secs => $2) THEN now() '// &
      'ELSE f.window_start END, '// &
      'locked_until = CASE WHEN (CASE WHEN f.window_start < now() - make_interval(secs => $2) THEN 1 '// &
      'ELSE f.failures + 1 END) >= $3 THEN now() + make_interval(secs => $4) ELSE f.locked_until END', &
      params, error)
    if (allocated(error)) call log_error('could not record a login failure: '//error%code)
  end subroutine record_failure

  subroutine clear_failures(key)
    character(len=*), intent(in) :: key
    type(sql_params_t) :: params
    type(error_t), allocatable :: error
    call params%add(key)
    call db_execute('DELETE FROM tf_login_failures WHERE key = $1', params, error)
  end subroutine clear_failures

  ! ---- Middleware ----

  recursive subroutine authenticate(request, response, next)
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    class(next_t), intent(in) :: next
    character(len=:), allocatable :: token
    logical :: unsafe

    ! Un token Bearer (cliente de API) reemplaza a la cookie. No viaja solo con el navegador, así que
    ! no hay CSRF que prevenir: ni token CSRF ni chequeo de Origin.
    if (index(request%header('authorization'), 'Bearer ') == 1) then
      call load_api_token(request, request%header('authorization'))
      if (request%client_id <= 0) then
        call response%add_header('WWW-Authenticate', 'Bearer error="invalid_token"')
        call response%problem(401, 'El token no es válido o venció')
        return
      end if
      call next%run(request, response)
      return
    end if

    token = request%cookie(SESSION_COOKIE)
    if (len(token) > 0) call load_session(request, token)

    unsafe = request%method == 'POST' .or. request%method == 'PUT' .or. request%method == 'PATCH' .or. &
             request%method == 'DELETE'
    if (unsafe) then
      if (.not. is_trusted_origin(request)) then
        call response%problem(403, 'Origen no permitido')
        return
      end if
      if (request%user_id > 0) then
        if (.not. secure_equals(submitted_csrf(request), request%csrf_token)) then
          call response%problem(403, 'Falta el token CSRF o no es válido')
          return
        end if
      end if
    end if

    call next%run(request, response)
    ! Una cookie que ya no corresponde a ninguna sesión se borra del navegador.
    if (len(token) > 0 .and. request%user_id == 0) call response%clear_cookie(SESSION_COOKIE)
  end subroutine authenticate

  subroutine load_session(request, token)
    type(request_t), intent(inout) :: request
    character(len=*), intent(in) :: token
    type(sql_params_t) :: params, touch
    type(result_t) :: session
    type(error_t), allocatable :: error

    call params%add(sha256_hex(token))
    call params%add(idle_timeout_s)
    call db_query( &
      'SELECT s.user_id, s.csrf_token, s.last_seen_at < now() - interval '''//to_text(TOUCH_AFTER_S)// &
      ' seconds'' AS stale, coalesce((SELECT string_agg(DISTINCT rp.permission, '' '') FROM tf_user_roles ur '// &
      'JOIN tf_role_permissions rp ON rp.role_id = ur.role_id WHERE ur.user_id = s.user_id '// &
      'AND (ur.expires_at IS NULL OR ur.expires_at > now())), '''') AS permissions '// &
      'FROM tf_sessions s JOIN tf_users u ON u.id = s.user_id '// &
      'WHERE s.token_hash = $1 AND s.expires_at > now() AND s.last_seen_at > now() - make_interval(secs => $2) '// &
      'AND NOT u.disabled', params, session, error)
    if (allocated(error)) then
      call log_error('could not load session: '//error%code)
      return
    end if
    if (session%rows() /= 1) return
    request%user_id = session%as_int64(1, 'user_id')
    request%csrf_token = session%as_text(1, 'csrf_token')
    request%permissions = ' '//session%as_text(1, 'permissions')//' '
    if (session%as_logical(1, 'stale')) then
      call touch%add(sha256_hex(token))
      call db_execute('UPDATE tf_sessions SET last_seen_at = now() WHERE token_hash = $1', touch, error)
    end if
  end subroutine load_session

  subroutine load_api_token(request, header)
    type(request_t), intent(inout) :: request
    character(len=*), intent(in) :: header
    type(sql_params_t) :: params
    type(result_t) :: found
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token

    token = trim(adjustl(header(8:)))
    if (len(token) == 0) return
    call params%add(sha256_hex(token))
    call db_query( &
      'SELECT t.client_id, coalesce((SELECT string_agg(DISTINCT rp.permission, '' '') FROM tf_api_client_roles cr '// &
      'JOIN tf_role_permissions rp ON rp.role_id = cr.role_id WHERE cr.client_id = t.client_id '// &
      'AND (cr.expires_at IS NULL OR cr.expires_at > now())), '''') AS permissions '// &
      'FROM tf_api_tokens t JOIN tf_api_clients c ON c.id = t.client_id '// &
      'WHERE t.token_hash = $1 AND t.expires_at > now() AND NOT c.disabled', params, found, error)
    if (allocated(error)) then
      call log_error('could not load API token: '//error%code)
      return
    end if
    if (found%rows() /= 1) return
    request%client_id = found%as_int64(1, 'client_id')
    request%permissions = ' '//found%as_text(1, 'permissions')//' '
  end subroutine load_api_token

  function submitted_csrf(request) result(token)
    type(request_t), intent(in) :: request
    character(len=:), allocatable :: token
    type(pair_list_t) :: form
    logical :: ok

    token = request%header('x-csrf-token')
    if (len(token) > 0) return
    call request%read_form(form, ok)
    if (ok) token = form%get('_csrf')
  end function submitted_csrf

  !> Sin Origin (clientes que no son navegadores) se acepta: el token CSRF sigue protegiendo las
  !> sesiones. Con Origin, debe ser este mismo sitio (comparado con Host) o uno de CORS_ORIGINS.
  logical function is_trusted_origin(request)
    type(request_t), intent(in) :: request
    character(len=:), allocatable :: origin, authority
    integer :: scheme_end, i

    origin = to_lower(request%header('origin'))
    is_trusted_origin = len(origin) == 0
    if (is_trusted_origin) return
    scheme_end = index(origin, '://')
    if (scheme_end > 0) then
      authority = origin(scheme_end + 3:)
      is_trusted_origin = authority == to_lower(request%header('host')) .and. &
                          len(authority) == len(request%header('host'))
      if (is_trusted_origin) return
    end if
    do i = 1, size(trusted_origins)
      if (trusted_origins(i)%text == '*') cycle  ! el comodín de CORS no da confianza para escribir
      if (len(trusted_origins(i)%text) /= len(origin)) cycle
      if (trusted_origins(i)%text == origin) then
        is_trusted_origin = .true.
        return
      end if
    end do
  end function is_trusted_origin

end module tendroforge_auth
