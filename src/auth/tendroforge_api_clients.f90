!> Clientes de API: integraciones sin usuario humano (un ERP, un script, otro servicio), con OAuth2
!> client credentials (RFC 6749, sección 4.4).
!>
!>     POST /oauth/token   grant_type=client_credentials, credenciales en HTTP Basic o en el cuerpo
!>     -> {"access_token": "...", "token_type": "Bearer", "expires_in": 3600}
!>
!> El secreto se guarda con Argon2id y se muestra una sola vez al crear o rotar. El token dura una hora
!> y se guarda hasheado, como las sesiones. Los permisos vienen de los roles del cliente, que también
!> pueden vencer. Rotar el secreto o deshabilitar el cliente revoca sus tokens al instante.
module tendroforge_api_clients
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_app, only: app_t
  use tendroforge_audit, only: audit
  use tendroforge_auth, only: clear_failures, is_throttled, matches_decoy, record_failure
  use tendroforge_config, only: config_t
  use tendroforge_crypto, only: base64_decode, base64url_encode, hash_password, random_bytes, random_token, &
                                sha256_hex, verify_password
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: request_t, response_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: json_string, to_text
  use tendroforge_url, only: percent_decode
  implicit none
  private
  public :: use_api_clients, create_api_client, rotate_client_secret, disable_api_client, assign_client_role, &
            remove_client_role

  integer, parameter :: TOKEN_LIFETIME_S = 3600
  integer, parameter :: CLIENT_FAILURE_LIMIT = 5, IP_FAILURE_LIMIT = 20
  character(len=*), parameter :: CLIENT_PREFIX = 'tfc_'

contains

  subroutine use_api_clients(app, config)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    if (.not. allocated(config%database_url)) return
    if (len(config%database_url) == 0) return
    call app%post('/oauth/token', issue_token, summary='OAuth2 client credentials: formulario grant_type='// &
                  'client_credentials con las credenciales en HTTP Basic o en el cuerpo.', &
                  response_example='{"access_token": "...", "token_type": "Bearer", "expires_in": 3600}')
  end subroutine use_api_clients

  ! ---- Gestión ----

  !> Devuelve el client_id y el secreto en claro: es la única vez que el secreto se puede ver.
  subroutine create_api_client(name, client_id, secret, record_id, error, created_by)
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: client_id, secret
    integer(int64), intent(out) :: record_id
    type(error_t), allocatable, intent(out) :: error
    integer(int64), intent(in), optional :: created_by
    type(sql_params_t) :: params
    type(result_t) :: result
    character(len=:), allocatable :: encoded

    record_id = 0
    client_id = CLIENT_PREFIX//base64url_encode(random_bytes(16))
    secret = random_token()
    if (len_trim(name) == 0 .or. len(name) > 100) then
      call fail(error, 'api.invalid_name', 'El nombre debe tener entre 1 y 100 caracteres')
      return
    end if
    call hash_password(secret, encoded, error)
    if (allocated(error)) return
    call params%add(trim(name))
    call params%add(client_id)
    call params%add(encoded)
    if (present(created_by)) then
      call params%add(created_by)
    else
      call params%add_null()
    end if
    call db_query('INSERT INTO tf_api_clients (name, client_id, secret_hash, created_by) VALUES ($1, $2, $3, $4) '// &
                  'RETURNING id', params, result, error)
    if (allocated(error)) then
      if (error%code == 'db.unique_violation') call fail(error, 'api.name_taken', 'Ya hay un cliente con ese nombre')
      return
    end if
    record_id = result%as_int64(1, 'id')
  end subroutine create_api_client

  subroutine rotate_client_secret(record_id, secret, error)
    integer(int64), intent(in) :: record_id
    character(len=:), allocatable, intent(out) :: secret
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    character(len=:), allocatable :: encoded
    integer :: affected

    secret = random_token()
    call hash_password(secret, encoded, error)
    if (allocated(error)) return
    call params%add(encoded)
    call params%add(record_id)
    call db_execute('UPDATE tf_api_clients SET secret_hash = $1 WHERE id = $2', params, error, affected)
    if (allocated(error)) return
    if (affected /= 1) then
      call fail(error, 'api.unknown_client', 'El cliente no existe')
      return
    end if
    call revoke_tokens(record_id, error)
  end subroutine rotate_client_secret

  subroutine disable_api_client(record_id, error)
    integer(int64), intent(in) :: record_id
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    call params%add(record_id)
    call db_execute('UPDATE tf_api_clients SET disabled = true WHERE id = $1', params, error)
    if (.not. allocated(error)) call revoke_tokens(record_id, error)
  end subroutine disable_api_client

  subroutine revoke_tokens(record_id, error)
    integer(int64), intent(in) :: record_id
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    call params%add(record_id)
    call db_execute('DELETE FROM tf_api_tokens WHERE client_id = $1', params, error)
  end subroutine revoke_tokens

  !> Como assign_role, pero para un cliente. Con `expires_at` (ISO 8601) el rol vence solo.
  subroutine assign_client_role(record_id, role, error, expires_at)
    integer(int64), intent(in) :: record_id
    character(len=*), intent(in) :: role
    type(error_t), allocatable, intent(out) :: error
    character(len=*), intent(in), optional :: expires_at
    type(sql_params_t) :: params
    integer :: affected

    call params%add(record_id)
    call params%add(role)
    if (present(expires_at)) then
      call params%add(expires_at)
    else
      call params%add_null()
    end if
    call db_execute('INSERT INTO tf_api_client_roles (client_id, role_id, expires_at) '// &
                    'SELECT $1, id, $3::timestamptz FROM tf_roles WHERE name = $2 '// &
                    'ON CONFLICT (client_id, role_id) DO UPDATE SET expires_at = EXCLUDED.expires_at', &
                    params, error, affected)
    if (allocated(error)) then
      if (error%code == 'db.invalid_value') call fail(error, 'auth.invalid_date', 'La fecha de vencimiento no es válida')
      return
    end if
    if (affected == 0) call fail(error, 'auth.unknown_role', 'No existe el rol "'//role//'"')
  end subroutine assign_client_role

  subroutine remove_client_role(record_id, role, error)
    integer(int64), intent(in) :: record_id
    character(len=*), intent(in) :: role
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    call params%add(record_id)
    call params%add(role)
    call db_execute('DELETE FROM tf_api_client_roles WHERE client_id = $1 AND role_id = '// &
                    '(SELECT id FROM tf_roles WHERE name = $2)', params, error)
  end subroutine remove_client_role

  ! ---- Token endpoint ----

  subroutine issue_token(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(sql_params_t) :: params, insert, touch
    type(result_t) :: client
    type(error_t), allocatable :: error
    type(request_t) :: as_client
    character(len=:), allocatable :: client_id, secret, token, client_key, ip_key
    integer(int64) :: record_id
    logical :: ok, valid

    call request%read_form(form, ok)
    if (.not. ok) then
      call oauth_error(response, 400, 'invalid_request', 'Se esperaba un formulario')
      return
    end if
    if (.not. form%has('grant_type')) then
      call oauth_error(response, 400, 'invalid_request', 'Falta grant_type')
      return
    end if
    if (form%get('grant_type') /= 'client_credentials' .or. len(form%get('grant_type')) /= 18) then
      call oauth_error(response, 400, 'unsupported_grant_type', 'Solo se admite client_credentials')
      return
    end if
    call read_client_credentials(request, form, client_id, secret, ok)
    if (.not. ok) then
      call oauth_error(response, 400, 'invalid_request', 'Credenciales del cliente en más de un lugar')
      return
    end if
    if (len(client_id) == 0 .or. len(secret) == 0) then
      call deny(response)
      return
    end if

    client_key = 'client:'//client_id
    ip_key = 'ip:'//request%client_ip
    if (is_throttled(client_key, ip_key, error)) then
      call oauth_error(response, 429, 'invalid_client', 'Demasiados intentos; espera unos minutos')
      return
    end if
    call params%add(client_id)
    call db_query('SELECT id, secret_hash, disabled FROM tf_api_clients WHERE client_id = $1', params, client, error)
    if (allocated(error)) then
      call oauth_error(response, 503, 'temporarily_unavailable', 'No se pudo validar el cliente')
      return
    end if
    if (client%rows() == 1) then
      valid = .not. client%as_logical(1, 'disabled') .and. verify_password(secret, client%as_text(1, 'secret_hash'))
    else
      valid = matches_decoy(secret)  ! mismo tiempo exista o no el cliente
    end if
    if (.not. valid) then
      call record_failure(client_key, CLIENT_FAILURE_LIMIT)
      if (len(request%client_ip) > 0) call record_failure(ip_key, IP_FAILURE_LIMIT)
      call audit(request, 'api.token_denied', 'api_client', client_id)
      call deny(response)
      return
    end if

    record_id = client%as_int64(1, 'id')
    call clear_failures(client_key)
    token = random_token()
    call db_execute('DELETE FROM tf_api_tokens WHERE expires_at < now()', error=error)
    call insert%add(sha256_hex(token))
    call insert%add(record_id)
    call insert%add(TOKEN_LIFETIME_S)
    if (.not. allocated(error)) call db_execute('INSERT INTO tf_api_tokens (token_hash, client_id, expires_at) '// &
      'VALUES ($1, $2, now() + make_interval(secs => $3))', insert, error)
    if (allocated(error)) then
      call oauth_error(response, 503, 'temporarily_unavailable', 'No se pudo emitir el token')
      return
    end if
    call touch%add(record_id)
    call db_execute('UPDATE tf_api_clients SET last_used_at = now() WHERE id = $1', touch, error)
    as_client = request
    as_client%client_id = record_id
    call audit(as_client, 'api.token_issued', 'api_client', to_text(int(record_id)))
    call response%json('{"access_token":'//json_string(token)//',"token_type":"Bearer","expires_in":'// &
                       to_text(TOKEN_LIFETIME_S)//'}')
    call no_store(response)
  end subroutine issue_token

  !> HTTP Basic (obligatorio según el RFC) o client_id y client_secret en el cuerpo, pero no ambos.
  subroutine read_client_credentials(request, form, client_id, secret, ok)
    type(request_t), intent(in) :: request
    type(pair_list_t), intent(in) :: form
    character(len=:), allocatable, intent(out) :: client_id, secret
    logical, intent(out) :: ok
    character(len=:), allocatable :: header, decoded
    type(error_t), allocatable :: error
    integer :: colon
    logical :: decoded_ok

    client_id = ''
    secret = ''
    ok = .true.
    header = request%header('authorization')
    if (index(header, 'Basic ') == 1) then
      if (form%has('client_id') .or. form%has('client_secret')) then
        ok = .false.
        return
      end if
      call base64_decode(trim(adjustl(header(7:))), decoded, error)
      if (allocated(error)) return
      colon = index(decoded, ':')
      if (colon == 0) return
      ! RFC 6749, sección 2.3.1: cada parte va codificada como formulario antes del base64.
      call percent_decode(decoded(:colon - 1), client_id, decoded_ok, plus_as_space=.true.)
      if (decoded_ok) call percent_decode(decoded(colon + 1:), secret, decoded_ok, plus_as_space=.true.)
      if (.not. decoded_ok) then
        client_id = ''
        secret = ''
      end if
    else
      client_id = form%get('client_id')
      secret = form%get('client_secret')
    end if
  end subroutine read_client_credentials

  subroutine deny(response)
    type(response_t), intent(inout) :: response
    call response%add_header('WWW-Authenticate', 'Basic realm="oauth"')
    call oauth_error(response, 401, 'invalid_client', 'Credenciales del cliente inválidas')
  end subroutine deny

  !> Formato de error de RFC 6749, sección 5.2.
  subroutine oauth_error(response, status, code, description)
    type(response_t), intent(inout) :: response
    integer, intent(in) :: status
    character(len=*), intent(in) :: code, description
    call response%json('{"error":'//json_string(code)//',"error_description":'//json_string(description)//'}', status)
    call no_store(response)
  end subroutine oauth_error

  subroutine no_store(response)
    type(response_t), intent(inout) :: response
    call response%add_header('Cache-Control', 'no-store')
    call response%add_header('Pragma', 'no-cache')
  end subroutine no_store

end module tendroforge_api_clients
