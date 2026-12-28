!> Login con OpenID Connect (Google, Microsoft Entra, Keycloak, Auth0...): Authorization Code con PKCE.
!>
!>     GET /auth/oidc/{proveedor}/login?return_to=/panel   -> redirige al proveedor
!>     GET /auth/oidc/{proveedor}/callback                 -> vuelve, abre la sesión y redirige a return_to
!>
!> - state (contra CSRF en el retorno), nonce (contra la repetición del ID token) y PKCE S256 (contra el
!>   robo del código). El state se guarda hasheado, vale una sola vez y vence a los 10 minutos.
!> - El ID token llega directo del token endpoint por TLS verificado: OIDC Core 3.1.3.7 admite esa vía
!>   en lugar de verificar la firma. Se comprueban iss, aud, azp, exp, iat y nonce.
!> - Una identidad nueva se vincula a una cuenta existente con el mismo email solo si el proveedor dice
!>   email_verified: true. Crear cuentas nuevas por esta vía exige OIDC_SIGNUP=true.
!> - return_to solo admite rutas de esta misma app: nada de redirecciones abiertas.
module tendroforge_oidc
  use, intrinsic :: iso_c_binding, only: c_long, c_ptr, c_null_ptr
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_app, only: app_t
  use tendroforge_audit, only: audit
  use tendroforge_auth, only: start_session
  use tendroforge_config, only: config_t
  use tendroforge_crypto, only: base64url_decode, decrypt_secret, encrypt_secret, pkce_challenge, random_token, &
                                secure_equals, sha256_hex, KEY_BYTES
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_fetch, only: fetch, is_allowed_url
  use tendroforge_http, only: request_t, response_t
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_log, only: log_error, log_info
  use tendroforge_text, only: json_string, to_text
  use tendroforge_url, only: percent_encode
  implicit none
  private
  public :: use_oidc, validate_id_token, safe_return_path, save_oidc_provider, delete_oidc_provider, &
            load_oidc_provider

  integer, parameter :: STATE_LIFETIME_S = 600
  integer, parameter :: CLOCK_SKEW_S = 300
  integer, parameter :: MAX_RETURN_PATH = 2048

  type :: provider_t
    character(len=:), allocatable :: name, issuer, client_id, client_secret
    character(len=:), allocatable :: authorization_endpoint, token_endpoint  !< vacíos hasta el discovery
    logical :: from_env = .false.  !< los del entorno no se releen; los de la base, en cada login
  end type provider_t

  ! Configuración del proceso. El discovery se hace en cada worker la primera vez que se necesita.
  type(provider_t), allocatable, save :: providers(:)
  character(len=:), allocatable, save :: public_url, app_key
  logical, save :: signup = .false.

  interface
    integer(c_long) function c_time(timer) bind(C, name='time')
      import :: c_long, c_ptr
      type(c_ptr), value :: timer
    end function c_time
  end interface

contains

  subroutine use_oidc(app, config)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    integer :: i

    logical :: from_database

    from_database = .false.
    if (allocated(config%database_url)) from_database = len(config%database_url) > 0
    if (.not. allocated(config%oidc)) return
    if (size(config%oidc) == 0 .and. .not. from_database) return
    if (allocated(providers)) deallocate (providers)
    allocate (providers(size(config%oidc)))
    do i = 1, size(providers)
      providers(i)%name = config%oidc(i)%name
      providers(i)%issuer = config%oidc(i)%issuer
      providers(i)%client_id = config%oidc(i)%client_id
      providers(i)%client_secret = config%oidc(i)%client_secret
      providers(i)%authorization_endpoint = ''
      providers(i)%token_endpoint = ''
      providers(i)%from_env = .true.
    end do
    public_url = ''
    if (allocated(config%public_url)) public_url = config%public_url
    app_key = ''
    if (allocated(config%app_secret_key)) app_key = config%app_secret_key
    signup = config%oidc_signup
    call app%get('/auth/oidc/{provider}/login', begin_login, &
                 summary='Redirige al proveedor OIDC. return_to: ruta local a la que volver tras el login.')
    call app%get('/auth/oidc/{provider}/callback', finish_login, &
                 summary='Vuelta desde el proveedor: valida el código, abre sesión y redirige a return_to.')
  end subroutine use_oidc

  integer function cached_index(name)
    character(len=*), intent(in) :: name
    integer :: i
    cached_index = 0
    if (.not. allocated(providers)) return
    do i = 1, size(providers)
      if (providers(i)%name == name .and. len(providers(i)%name) == len(name)) cached_index = i
    end do
  end function cached_index

  !> Índice del proveedor en la caché del worker, o 0. Los del entorno se usan tal cual; los de la base
  !> se releen en cada login, así un cambio de secreto o un proveedor deshabilitado valen al instante.
  integer function provider_index(name)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: issuer, client_id, secret
    type(error_t), allocatable :: error
    type(provider_t), allocatable :: grown(:)
    logical :: enabled, found
    integer :: i

    provider_index = cached_index(name)
    if (provider_index > 0) then
      if (providers(provider_index)%from_env) return
    end if
    call load_oidc_provider(name, issuer, client_id, secret, enabled, found, error)
    if (allocated(error)) call log_error('oidc '//name//': '//error%code//': '//error%message)
    if (allocated(error) .or. .not. found .or. .not. enabled) then
      provider_index = 0
      return
    end if
    if (provider_index == 0) then
      ! Crecer sin `[providers, nuevo]`: gfortran pierde memoria con ese constructor.
      allocate (grown(size(providers) + 1))
      do i = 1, size(providers)
        call move_alloc(providers(i)%name, grown(i)%name)
        call move_alloc(providers(i)%issuer, grown(i)%issuer)
        call move_alloc(providers(i)%client_id, grown(i)%client_id)
        call move_alloc(providers(i)%client_secret, grown(i)%client_secret)
        call move_alloc(providers(i)%authorization_endpoint, grown(i)%authorization_endpoint)
        call move_alloc(providers(i)%token_endpoint, grown(i)%token_endpoint)
        grown(i)%from_env = providers(i)%from_env
      end do
      call move_alloc(grown, providers)
      provider_index = size(providers)
      providers(provider_index)%name = name
      providers(provider_index)%issuer = ''
    end if
    associate (provider => providers(provider_index))
      if (provider%issuer /= issuer .or. len(provider%issuer) /= len(issuer)) then
        provider%authorization_endpoint = ''  ! otro issuer: hay que repetir el discovery
        provider%token_endpoint = ''
      end if
      provider%issuer = issuer
      provider%client_id = client_id
      provider%client_secret = secret
      provider%from_env = .false.
    end associate
  end function provider_index

  ! ---- Proveedores administrados desde la base ----

  logical function is_env_provider(name)
    character(len=*), intent(in) :: name
    integer :: i
    is_env_provider = .false.
    if (.not. allocated(providers)) return
    do i = 1, size(providers)
      if (providers(i)%from_env .and. providers(i)%name == name .and. len(providers(i)%name) == len(name)) &
        is_env_provider = .true.
    end do
  end function is_env_provider

  !> Crea o actualiza un proveedor. El secreto se guarda cifrado con APP_SECRET_KEY, atado al nombre.
  !> Con `client_secret` vacío al actualizar, se conserva el anterior.
  subroutine save_oidc_provider(name, issuer, client_id, client_secret, enabled, error)
    character(len=*), intent(in) :: name, issuer, client_id, client_secret
    logical, intent(in) :: enabled
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    integer :: affected

    if (len(name) == 0 .or. len(name) > 40 .or. verify(name, 'abcdefghijklmnopqrstuvwxyz0123456789_') /= 0) then
      call fail(error, 'oidc.invalid_name', 'El nombre admite minúsculas, dígitos y guion bajo (hasta 40)')
    else if (is_env_provider(name)) then
      call fail(error, 'oidc.reserved_name', 'Ese proveedor está definido en las variables de entorno')
    else if (.not. is_allowed_url(issuer)) then
      call fail(error, 'oidc.invalid_issuer', 'El issuer debe ser una URL https')
    else if (len_trim(client_id) == 0) then
      call fail(error, 'oidc.invalid_client', 'Falta el client id')
    else if (len(app_key) /= KEY_BYTES) then
      call fail(error, 'crypto.no_key', 'Falta APP_SECRET_KEY: sin ella no se pueden guardar secretos')
    end if
    if (allocated(error)) return

    call params%add(name)
    call params%add(issuer)
    call params%add(trim(client_id))
    call params%add(enabled)
    if (len(client_secret) > 0) then
      call params%add(encrypt_secret(client_secret, 'oidc:'//name, app_key))
      call db_execute('INSERT INTO tf_oidc_providers (name, issuer, client_id, enabled, client_secret_encrypted) '// &
                      'VALUES ($1, $2, $3, $4, $5) ON CONFLICT (name) DO UPDATE SET issuer = EXCLUDED.issuer, '// &
                      'client_id = EXCLUDED.client_id, enabled = EXCLUDED.enabled, '// &
                      'client_secret_encrypted = EXCLUDED.client_secret_encrypted, updated_at = now()', params, error)
    else
      call db_execute('UPDATE tf_oidc_providers SET issuer = $2, client_id = $3, enabled = $4, updated_at = now() '// &
                      'WHERE name = $1', params, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'oidc.secret_required', 'Un proveedor nuevo necesita su client secret')
      end if
    end if
  end subroutine save_oidc_provider

  subroutine delete_oidc_provider(name, error)
    character(len=*), intent(in) :: name
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    call params%add(name)
    call db_execute('DELETE FROM tf_oidc_providers WHERE name = $1', params, error)
  end subroutine delete_oidc_provider

  !> Lee un proveedor de la base con su secreto descifrado.
  subroutine load_oidc_provider(name, issuer, client_id, client_secret, enabled, found, error)
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: issuer, client_id, client_secret
    logical, intent(out) :: enabled, found
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    type(result_t) :: row

    issuer = ''
    client_id = ''
    client_secret = ''
    enabled = .false.
    found = .false.
    call params%add(name)
    call db_query('SELECT issuer, client_id, client_secret_encrypted, enabled FROM tf_oidc_providers WHERE name = $1', &
                  params, row, error)
    if (allocated(error)) return
    if (row%rows() /= 1) return
    found = .true.
    issuer = row%as_text(1, 'issuer')
    client_id = row%as_text(1, 'client_id')
    enabled = row%as_logical(1, 'enabled')
    call decrypt_secret(row%as_text(1, 'client_secret_encrypted'), 'oidc:'//name, app_key, client_secret, error)
  end subroutine load_oidc_provider

  function redirect_uri(provider) result(uri)
    type(provider_t), intent(in) :: provider
    character(len=:), allocatable :: uri
    uri = public_url//'/auth/oidc/'//provider%name//'/callback'
  end function redirect_uri

  !> Lee /.well-known/openid-configuration una vez por worker. El issuer publicado debe ser idéntico al
  !> configurado (OIDC Discovery 4.3): si no, alguien sirve la configuración de otro.
  subroutine discover(provider, error)
    type(provider_t), intent(inout) :: provider
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: body, issuer, authorization, token
    type(json_t) :: document
    integer :: status

    if (len(provider%token_endpoint) > 0) return
    call fetch(provider%issuer//'/.well-known/openid-configuration', status, body, error)
    if (allocated(error)) return
    if (status /= 200) then
      call fail(error, 'oidc.discovery', 'El discovery de '//provider%name//' respondió '//to_text(status))
      return
    end if
    call json_parse(body, document, error)
    if (.not. allocated(error)) call document%get_text('/issuer', issuer, error)
    if (.not. allocated(error)) call document%get_text('/authorization_endpoint', authorization, error)
    if (.not. allocated(error)) call document%get_text('/token_endpoint', token, error)
    if (allocated(error)) then
      call fail(error, 'oidc.discovery', 'El discovery de '//provider%name//' no es válido: '//error%message)
      return
    end if
    if (issuer /= provider%issuer .or. len(issuer) /= len(provider%issuer)) then
      call fail(error, 'oidc.discovery', 'El issuer publicado por '//provider%name//' no coincide con el configurado')
      return
    end if
    if (.not. is_allowed_url(authorization) .or. .not. is_allowed_url(token)) then
      call fail(error, 'oidc.discovery', 'Los endpoints de '//provider%name//' deben ser https')
      return
    end if
    provider%authorization_endpoint = authorization
    provider%token_endpoint = token
  end subroutine discover

  subroutine begin_login(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(sql_params_t) :: params
    character(len=:), allocatable :: state, nonce, verifier, location, separator
    integer :: p

    p = provider_index(request%param('provider'))
    if (p == 0) then
      call response%problem(404, 'Proveedor de login desconocido')
      return
    end if
    if (len(public_url) == 0) then
      call response%problem(503, 'Falta PUBLIC_URL: sin ella no se puede armar la URL de retorno')
      return
    end if
    call discover(providers(p), error)
    if (allocated(error)) then
      call log_error(error%code//': '//error%message)
      call response%problem(502, 'El proveedor de login no está disponible')
      return
    end if

    state = random_token()
    nonce = random_token()
    verifier = random_token()  ! 43 caracteres: el mínimo de RFC 7636
    call db_execute('DELETE FROM tf_oidc_states WHERE expires_at < now()', error=error)
    call params%add(sha256_hex(state))
    call params%add(providers(p)%name)
    call params%add(nonce)
    call params%add(verifier)
    call params%add(safe_return_path(request%query%get('return_to')))
    call params%add(STATE_LIFETIME_S)
    if (.not. allocated(error)) call db_execute('INSERT INTO tf_oidc_states (state_hash, provider, nonce, '// &
      'code_verifier, return_to, expires_at) VALUES ($1, $2, $3, $4, $5, now() + make_interval(secs => $6))', &
      params, error)
    if (allocated(error)) then
      call log_error(error%code//': '//error%message)
      call response%problem(503, 'No se pudo iniciar el login')
      return
    end if

    separator = '?'
    if (index(providers(p)%authorization_endpoint, '?') > 0) separator = '&'
    location = providers(p)%authorization_endpoint//separator// &
      'response_type=code&client_id='//percent_encode(providers(p)%client_id)// &
      '&redirect_uri='//percent_encode(redirect_uri(providers(p)))// &
      '&scope=openid%20email%20profile&state='//state//'&nonce='//nonce// &
      '&code_challenge='//pkce_challenge(verifier)//'&code_challenge_method=S256'
    call response%redirect(location)
  end subroutine begin_login

  subroutine finish_login(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(sql_params_t) :: params
    type(result_t) :: pending
    type(json_t) :: tokens, claims
    character(len=:), allocatable :: body, id_token, form, return_to
    integer :: p, status
    integer(int64) :: user_id

    p = provider_index(request%param('provider'))
    if (p == 0) then
      call response%problem(404, 'Proveedor de login desconocido')
      return
    end if
    if (request%query%has('error')) then
      call response%problem(400, 'El proveedor no autorizó el login: '//request%query%get('error'))
      return
    end if
    if (len(request%query%get('state')) == 0 .or. len(request%query%get('code')) == 0) then
      call response%problem(400, 'Faltan state o code')
      return
    end if

    ! El state se consume al leerlo: un retorno repetido o falsificado no encuentra nada.
    call params%add(sha256_hex(request%query%get('state')))
    call params%add(providers(p)%name)
    call db_query('DELETE FROM tf_oidc_states WHERE state_hash = $1 AND provider = $2 AND expires_at > now() '// &
                  'RETURNING nonce, code_verifier, return_to', params, pending, error)
    if (allocated(error)) then
      call response%problem(503, 'No se pudo completar el login')
      return
    end if
    if (pending%rows() /= 1) then
      call response%problem(400, 'El login venció o ya se usó; vuelve a empezar')
      return
    end if
    return_to = pending%as_text(1, 'return_to')

    call discover(providers(p), error)
    if (.not. allocated(error)) then
      form = 'grant_type=authorization_code&code='//percent_encode(request%query%get('code'))// &
             '&redirect_uri='//percent_encode(redirect_uri(providers(p)))// &
             '&client_id='//percent_encode(providers(p)%client_id)// &
             '&client_secret='//percent_encode(providers(p)%client_secret)// &
             '&code_verifier='//percent_encode(pending%as_text(1, 'code_verifier'))
      call fetch(providers(p)%token_endpoint, status, body, error, form=form)
    end if
    if (.not. allocated(error)) then
      if (status /= 200) call fail(error, 'oidc.token', 'El token endpoint respondió '//to_text(status))
    end if
    if (.not. allocated(error)) call json_parse(body, tokens, error)
    if (.not. allocated(error)) call tokens%get_text('/id_token', id_token, error)
    if (allocated(error)) then
      call log_error('oidc '//providers(p)%name//': '//error%code//': '//error%message)
      call response%problem(502, 'El proveedor no completó el login')
      return
    end if

    call validate_id_token(id_token, providers(p)%issuer, providers(p)%client_id, pending%as_text(1, 'nonce'), &
                           int(c_time(c_null_ptr), int64), claims, error)
    if (allocated(error)) then
      call log_error('oidc '//providers(p)%name//': '//error%code//': '//error%message)
      call response%problem(401, 'El proveedor entregó una identidad no válida')
      return
    end if

    call resolve_user(providers(p)%name, claims, user_id, error)
    if (allocated(error)) then
      if (error%code == 'oidc.no_account') then
        call audit(request, 'auth.oidc_denied', 'provider', providers(p)%name, '{"reason":'// &
                   json_string(error%message)//'}')
        call response%problem(403, error%message)
      else
        call log_error('oidc '//providers(p)%name//': '//error%code//': '//error%message)
        call response%problem(503, 'No se pudo completar el login')
      end if
      return
    end if
    call start_session(request, response, user_id, error)
    if (allocated(error)) then
      call response%problem(503, 'No se pudo abrir la sesión')
      return
    end if
    call log_info('oidc login via '//providers(p)%name//', user '//to_text(int(user_id)))
    call audit(request, 'auth.oidc_login', 'user', to_text(int(user_id)), '{"provider":'// &
               json_string(providers(p)%name)//'}')
    call response%redirect(return_to)
  end subroutine finish_login

  !> Identidad conocida -> su usuario. Si no, email verificado que coincide -> se vincula. Si no, y
  !> OIDC_SIGNUP=true con email verificado -> cuenta nueva sin contraseña. Si no, oidc.no_account.
  subroutine resolve_user(provider, claims, user_id, error)
    character(len=*), intent(in) :: provider
    type(json_t), intent(in) :: claims
    integer(int64), intent(out) :: user_id
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: identity, by_email, link
    type(result_t) :: found
    character(len=:), allocatable :: subject, email
    logical :: verified

    user_id = 0
    call claims%get_text('/sub', subject, error)
    if (allocated(error)) return
    call identity%add(provider)
    call identity%add(subject)
    call db_query('SELECT i.user_id, u.disabled FROM tf_identities i JOIN tf_users u ON u.id = i.user_id '// &
                  'WHERE i.provider = $1 AND i.subject = $2', identity, found, error)
    if (allocated(error)) return
    if (found%rows() == 1) then
      if (found%as_logical(1, 'disabled')) then
        call fail(error, 'oidc.no_account', 'La cuenta está deshabilitada')
      else
        user_id = found%as_int64(1, 'user_id')
      end if
      return
    end if

    verified = .false.
    email = ''
    if (claims%type_of('/email') == 'string') call claims%get_text('/email', email, error)
    if (claims%type_of('/email_verified') == 'boolean') call claims%get_logical('/email_verified', verified, error)
    if (allocated(error)) return
    if (.not. verified .or. len(email) == 0) then
      call fail(error, 'oidc.no_account', 'El proveedor no confirmó un email verificado para esta cuenta')
      return
    end if

    call by_email%add(email)
    call db_query('SELECT id, disabled FROM tf_users WHERE lower(email) = lower($1)', by_email, found, error)
    if (allocated(error)) return
    if (found%rows() == 1) then
      if (found%as_logical(1, 'disabled')) then
        call fail(error, 'oidc.no_account', 'La cuenta está deshabilitada')
        return
      end if
      user_id = found%as_int64(1, 'id')
    else if (signup) then
      call db_query('INSERT INTO tf_users (email) VALUES ($1) RETURNING id', by_email, found, error)
      if (allocated(error)) return
      user_id = found%as_int64(1, 'id')
    else
      call fail(error, 'oidc.no_account', 'No hay una cuenta para '//email//'; pide que te den acceso')
      return
    end if
    call link%add(provider)
    call link%add(subject)
    call link%add(user_id)
    call db_execute('INSERT INTO tf_identities (provider, subject, user_id) VALUES ($1, $2, $3)', link, error)
  end subroutine resolve_user

  !> Comprueba los claims del ID token (no la firma: ver la cabecera del módulo) y los devuelve.
  subroutine validate_id_token(id_token, issuer, client_id, nonce, now, claims, error)
    character(len=*), intent(in) :: id_token, issuer, client_id, nonce
    integer(int64), intent(in) :: now
    type(json_t), intent(out) :: claims
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: payload, value
    integer(int64) :: moment
    integer :: first_dot, second_dot, i
    logical :: audience_ok

    first_dot = index(id_token, '.')
    second_dot = 0
    if (first_dot > 0) second_dot = first_dot + index(id_token(first_dot + 1:), '.')
    if (first_dot <= 1 .or. second_dot <= first_dot + 1) then
      call fail(error, 'oidc.invalid_token', 'El ID token no tiene la forma cabecera.datos.firma')
      return
    end if
    call base64url_decode(id_token(first_dot + 1:second_dot - 1), payload, error)
    if (.not. allocated(error)) call json_parse(payload, claims, error)
    if (allocated(error)) then
      call fail(error, 'oidc.invalid_token', 'Los datos del ID token no se pueden leer')
      return
    end if

    call claims%get_text('/iss', value, error)
    if (allocated(error) .or. value /= issuer .or. len(value) /= len(issuer)) then
      call fail(error, 'oidc.invalid_token', 'El emisor del ID token no es el esperado')
      return
    end if

    audience_ok = .false.
    if (claims%type_of('/aud') == 'string') then
      call claims%get_text('/aud', value, error)
      audience_ok = value == client_id .and. len(value) == len(client_id)
    else if (claims%type_of('/aud') == 'array') then
      do i = 0, claims%count('/aud') - 1
        if (claims%type_of('/aud/'//to_text(i)) /= 'string') cycle
        call claims%get_text('/aud/'//to_text(i), value, error)
        if (value == client_id .and. len(value) == len(client_id)) audience_ok = .true.
      end do
      ! Con varias audiencias, azp debe nombrar a esta app (OIDC Core 3.1.3.7, punto 4).
      if (audience_ok .and. claims%count('/aud') > 1) then
        call claims%get_text('/azp', value, error)
        audience_ok = .not. allocated(error)
        if (audience_ok) audience_ok = value == client_id .and. len(value) == len(client_id)
      end if
    end if
    if (allocated(error)) deallocate (error)
    if (.not. audience_ok) then
      call fail(error, 'oidc.invalid_token', 'El ID token no está dirigido a esta app')
      return
    end if

    call claims%get_int64('/exp', moment, error)
    if (allocated(error) .or. moment <= now) then
      call fail(error, 'oidc.invalid_token', 'El ID token venció')
      return
    end if
    call claims%get_int64('/iat', moment, error)
    if (allocated(error) .or. moment > now + CLOCK_SKEW_S) then
      call fail(error, 'oidc.invalid_token', 'El ID token tiene una fecha de emisión inválida')
      return
    end if
    call claims%get_text('/nonce', value, error)
    if (allocated(error)) then
      call fail(error, 'oidc.invalid_token', 'El ID token no trae nonce')
      return
    end if
    if (.not. secure_equals(value, nonce)) then
      call fail(error, 'oidc.invalid_token', 'El nonce del ID token no coincide')
      return
    end if
    call claims%get_text('/sub', value, error)
    if (allocated(error) .or. len(value) == 0) call fail(error, 'oidc.invalid_token', 'El ID token no trae sub')
  end subroutine validate_id_token

  !> Solo rutas de esta app: empiezan con una barra y no con dos (//otro.sitio) ni con barra invertida.
  pure function safe_return_path(path) result(safe)
    character(len=*), intent(in) :: path
    character(len=:), allocatable :: safe
    integer :: i
    logical :: ok

    ok = len(path) >= 1 .and. len(path) <= MAX_RETURN_PATH
    if (ok) ok = path(1:1) == '/'
    if (ok .and. len(path) >= 2) ok = path(2:2) /= '/' .and. path(2:2) /= '\'
    if (ok) then
      do i = 1, len(path)
        if (ichar(path(i:i)) < 33 .or. ichar(path(i:i)) == 127) ok = .false.
      end do
    end if
    if (ok) then
      safe = path
    else
      safe = '/'
    end if
  end function safe_return_path

end module tendroforge_oidc
