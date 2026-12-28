!> Clientes de API con OAuth2 client credentials, contra PostgreSQL (DATABASE_URL), en un esquema propio.
program test_api_clients
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, check_text, finish
  use tendroforge_api_clients, only: assign_client_role, create_api_client, disable_api_client, rotate_client_secret, &
                                     use_api_clients
  use tendroforge_app, only: app_t, AUTHENTICATED
  use tendroforge_auth, only: define_role, grant_permission, use_sessions
  use tendroforge_config, only: config_t, load_config
  use tendroforge_crypto, only: sha256_hex
  use tendroforge_database, only: db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_text, only: to_text
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_clientes_test'
  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error
  character(len=:), allocatable :: client_id, secret
  integer(int64) :: record

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_api_clients necesita DATABASE_URL'
  if (index(config%database_url, '?') > 0) then
    config%database_url = config%database_url//'&options=-csearch_path%3D'//SCHEMA
  else
    config%database_url = config%database_url//'?options=-csearch_path%3D'//SCHEMA
  end if
  config%migrations_dir = '/no/existe'
  config%database_migrate = .false.
  call use_database(app, config, error)
  call db_execute('drop schema if exists '//SCHEMA//' cascade', error=error)
  call db_execute('create schema '//SCHEMA, error=error)
  config%database_migrate = .true.
  call use_database(app, config, error)
  if (allocated(error)) error stop 'migraciones'
  call use_sessions(app, config)
  call use_api_clients(app, config)
  call app%get('/inventario', show, permission='inventario.leer')
  call app%post('/inventario', show, permission='inventario.leer')
  call app%get('/quien', show, permission=AUTHENTICATED)

  call test_create()
  call test_token_endpoint()
  call test_bearer()
  call test_rotation_and_disable()
  deallocate (client_id, secret)
  call finish()

contains

  subroutine show(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call response%text('cliente '//to_text(int(request%client_id)))
  end subroutine show

  integer function count_of(sql)
    character(len=*), intent(in) :: sql
    type(result_t) :: result
    type(error_t), allocatable :: error
    call db_query(sql, result=result, error=error)
    count_of = -1
    if (.not. allocated(error)) count_of = result%as_int(1, 'n')
  end function count_of

  function basic(id, pass) result(header)
    use tendroforge_crypto, only: base64url_encode
    character(len=*), intent(in) :: id, pass
    character(len=:), allocatable :: header, encoded
    integer :: i
    encoded = base64url_encode(id//':'//pass)
    do i = 1, len(encoded)  ! base64 estándar: + y / en vez de - y _, con relleno
      if (encoded(i:i) == '-') encoded(i:i) = '+'
      if (encoded(i:i) == '_') encoded(i:i) = '/'
    end do
    header = 'Basic '//encoded//repeat('=', mod(4 - mod(len(encoded), 4), 4))
  end function basic

  subroutine ask_token(response, authorization, form)
    type(response_t), intent(out) :: response
    character(len=*), intent(in) :: authorization, form
    type(request_t) :: request
    request = new_request('POST', '/oauth/token', form)
    request%client_ip = '198.51.100.20'
    call request%add_header('Content-Type', 'application/x-www-form-urlencoded')
    if (len(authorization) > 0) call request%add_header('Authorization', authorization)
    call app%handle(request, response)
  end subroutine ask_token

  function token_from(response) result(token)
    type(response_t), intent(in) :: response
    character(len=:), allocatable :: token
    type(json_t) :: body
    type(error_t), allocatable :: error
    token = ''
    call json_parse(response%body, body, error)
    if (.not. allocated(error)) call body%get_text('/access_token', token, error)
  end function token_from

  function oauth_error(response) result(code)
    type(response_t), intent(in) :: response
    character(len=:), allocatable :: code
    type(json_t) :: body
    type(error_t), allocatable :: error
    code = ''
    call json_parse(response%body, body, error)
    if (.not. allocated(error)) call body%get_text('/error', code, error)
  end function oauth_error

  integer function call_with(method, token)
    character(len=*), intent(in) :: method, token
    type(request_t) :: request
    type(response_t) :: response
    request = new_request(method, '/inventario')
    call request%add_header('Authorization', 'Bearer '//token)
    call request%add_header('Origin', 'https://otro-servicio.example')
    call app%handle(request, response)
    call_with = response%status
  end function call_with

  subroutine test_create()
    type(error_t), allocatable :: error
    character(len=:), allocatable :: other_id, other_secret
    integer(int64) :: other

    call create_api_client('erp-nocturno', client_id, secret, record, error)
    call check('crea un cliente', .not. allocated(error) .and. record > 0)
    call check('client_id con prefijo reconocible', index(client_id, 'tfc_') == 1 .and. len(client_id) == 26)
    call check('secreto de 256 bits', len(secret) == 43)
    call check('guarda el secreto con Argon2id, nunca en claro', count_of("select count(*) as n from tf_api_clients "// &
               "where secret_hash like '$argon2id$%' and position('"//secret//"' in secret_hash) = 0") == 1)
    call create_api_client('erp-nocturno', other_id, other_secret, other, error)
    call check('nombre repetido', allocated(error))
    if (allocated(error)) call check('con codigo propio', error%code == 'api.name_taken')
    call define_role('lector-inventario', error)
    call grant_permission('lector-inventario', 'inventario.leer', error)
  end subroutine test_create

  subroutine test_token_endpoint()
    type(response_t) :: response
    character(len=:), allocatable :: token
    integer :: i

    call ask_token(response, basic(client_id, secret), 'grant_type=client_credentials')
    token = token_from(response)
    call check('emite un token con Basic', response%status == 200 .and. len(token) == 43)
    call check('tipo Bearer y vencimiento', index(response%body, '"token_type":"Bearer"') > 0 .and. &
               index(response%body, '"expires_in":3600') > 0)
    call check_text('sin cache', response%headers%get('Cache-Control'), 'no-store')
    call check('la base guarda el hash del token', count_of("select count(*) as n from tf_api_tokens where "// &
               "token_hash = '"//sha256_hex(token)//"'") == 1)
    call ask_token(response, '', 'grant_type=client_credentials&client_id='//client_id//'&client_secret='//secret)
    call check('acepta las credenciales en el cuerpo', response%status == 200)
    call check('queda auditado', count_of("select count(*) as n from tf_audit_log where action = 'api.token_issued' "// &
               "and actor_client_id = "//to_text(int(record))) == 2)

    call ask_token(response, basic(client_id, 'x'//secret(2:)), 'grant_type=client_credentials')
    call check('secreto equivocado: 401 invalid_client', response%status == 401 .and. oauth_error(response) == 'invalid_client')
    call check('con WWW-Authenticate', index(response%headers%get('WWW-Authenticate'), 'Basic') == 1)
    call ask_token(response, basic('tfc_noexiste0000000000000', secret), 'grant_type=client_credentials')
    call check('cliente inexistente: mismo error', response%status == 401 .and. oauth_error(response) == 'invalid_client')
    call ask_token(response, basic(client_id, secret), 'grant_type=password')
    call check('otro grant: unsupported_grant_type', response%status == 400 .and. &
               oauth_error(response) == 'unsupported_grant_type')
    call ask_token(response, '', 'grant_type=client_credentials')
    call check('sin credenciales: invalid_client', response%status == 401)

    do i = 1, 5
      call ask_token(response, basic(client_id, 'equivocado'//to_text(i)), 'grant_type=client_credentials')
    end do
    call ask_token(response, basic(client_id, secret), 'grant_type=client_credentials')
    call check('tras 5 fallos el cliente se bloquea', response%status == 429)
    call db_execute('delete from tf_login_failures', error=error)
  end subroutine test_token_endpoint

  subroutine test_bearer()
    type(response_t) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token

    call ask_token(response, basic(client_id, secret), 'grant_type=client_credentials')
    token = token_from(response)
    call check('sin rol, 403', call_with('GET', token) == 403)
    call assign_client_role(record, 'lector-inventario', error)
    call check('con el rol del cliente, 200', call_with('GET', token) == 200)
    call check('POST con Bearer no exige CSRF ni Origin propio', call_with('POST', token) == 200)
    call check('token inventado: 401', call_with('GET', 'inventado') == 401)
    call assign_client_role(record, 'lector-inventario', error, expires_at='2000-01-01T00:00:00Z')
    call check('el rol del cliente tambien vence', call_with('GET', token) == 403)
    call assign_client_role(record, 'lector-inventario', error)
    call db_execute("update tf_api_tokens set expires_at = now() - interval '1 second' where token_hash = '"// &
                    sha256_hex(token)//"'", error=error)
    call check('token vencido: 401', call_with('GET', token) == 401)
  end subroutine test_bearer

  subroutine test_rotation_and_disable()
    type(response_t) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token, renewed

    call ask_token(response, basic(client_id, secret), 'grant_type=client_credentials')
    token = token_from(response)
    call rotate_client_secret(record, renewed, error)
    call check('rota el secreto', .not. allocated(error) .and. len(renewed) == 43 .and. renewed /= secret)
    call check('rotar revoca los tokens vigentes', call_with('GET', token) == 401)
    call ask_token(response, basic(client_id, secret), 'grant_type=client_credentials')
    call check('el secreto viejo ya no vale', response%status == 401)
    call ask_token(response, basic(client_id, renewed), 'grant_type=client_credentials')
    token = token_from(response)
    call check('el nuevo si', response%status == 200)
    call disable_api_client(record, error)
    call check('deshabilitar corta los tokens al instante', call_with('GET', token) == 401)
    call ask_token(response, basic(client_id, renewed), 'grant_type=client_credentials')
    call check('y no emite nuevos', response%status == 401)
    secret = renewed
  end subroutine test_rotation_and_disable

end program test_api_clients
