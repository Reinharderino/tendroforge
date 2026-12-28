!> Proveedor OIDC falso para las pruebas, hecho con el propio framework. Debe correr con WORKERS=1:
!> guarda los códigos emitidos en memoria del único worker.
!>
!>   GET  /.well-known/openid-configuration
!>   GET  /authorize?...   simula que el usuario acepta; responde {"location": "<redirect_uri>?code=&state="}
!>                         y admite test_email, test_verified y test_nonce para probar casos raros
!>   POST /token           verifica cliente, código de un solo uso, redirect_uri y PKCE S256
program fake_oidc
  use, intrinsic :: iso_c_binding, only: c_long_long
  use tendroforge, only: app_t, config_t, error_t, json_string, load_config, log_error, pair_list_t, request_t, &
                         response_t, run_server, to_text
  use tendroforge_crypto, only: base64url_encode, pkce_challenge, random_token
  implicit none

  interface
    integer(c_long_long) function e2e_epoch() bind(C)
      import :: c_long_long
    end function e2e_epoch
  end interface

  type(app_t), target :: app
  type(config_t) :: config
  type(error_t), allocatable :: error
  type(pair_list_t) :: codes, spent
  character(len=:), allocatable :: issuer, client_id, client_secret

  call load_config(config, error)
  if (allocated(error)) then
    call log_error(error%message)
    stop 1, quiet=.true.
  end if
  issuer = 'http://127.0.0.1:'//to_text(config%port)
  client_id = environment('FAKE_CLIENT_ID')
  client_secret = environment('FAKE_CLIENT_SECRET')
  call app%get('/.well-known/openid-configuration', discovery)
  call app%get('/authorize', authorize)
  call app%post('/token', token)
  call run_server(app, config, error)
  if (allocated(error)) stop 1, quiet=.true.

contains

  function environment(name) result(value)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    integer :: length
    call get_environment_variable(name, length=length)
    allocate (character(len=length) :: value)
    if (length > 0) call get_environment_variable(name, value)
  end function environment

  subroutine discovery(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%json('{"issuer":'//json_string(issuer)//',"authorization_endpoint":'// &
      json_string(issuer//'/authorize')//',"token_endpoint":'//json_string(issuer//'/token')//'}')
  end subroutine discovery

  !> Un código por aceptación: "challenge|nonce|redirect_uri|email|verified".
  subroutine authorize(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=:), allocatable :: code, email, verified, nonce

    email = 'ana@example.com'
    if (request%query%has('test_email')) email = request%query%get('test_email')
    verified = 'true'
    if (request%query%has('test_verified')) verified = request%query%get('test_verified')
    nonce = request%query%get('nonce')
    if (request%query%has('test_nonce')) nonce = request%query%get('test_nonce')
    code = random_token()
    call codes%add(code, request%query%get('code_challenge')//'|'//nonce//'|'// &
                   request%query%get('redirect_uri')//'|'//email//'|'//verified)
    call response%json('{"location":'//json_string(request%query%get('redirect_uri')//'?code='//code// &
                       '&state='//request%query%get('state'))//'}')
  end subroutine authorize

  subroutine token(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    character(len=:), allocatable :: record, challenge, nonce, redirect, email, verified, claims, rest
    integer(c_long_long) :: now
    logical :: ok

    call request%read_form(form, ok)
    record = ''
    if (ok .and. codes%has(form%get('code')) .and. .not. spent%has(form%get('code'))) record = codes%get(form%get('code'))
    if (len(record) == 0 .or. form%get('client_id') /= client_id .or. form%get('client_secret') /= client_secret) then
      call response%json('{"error":"invalid_grant"}', 400)
      return
    end if
    call spent%add(form%get('code'), '')
    rest = record
    challenge = take(rest)
    nonce = take(rest)
    redirect = take(rest)
    email = take(rest)
    verified = rest
    if (pkce_challenge(form%get('code_verifier')) /= challenge .or. form%get('redirect_uri') /= redirect) then
      call response%json('{"error":"invalid_grant"}', 400)
      return
    end if
    now = e2e_epoch()
    claims = '{"iss":'//json_string(issuer)//',"sub":'//json_string('fake-'//email)//',"aud":'// &
             json_string(client_id)//',"exp":'//to_text(int(now + 300))//',"iat":'//to_text(int(now))// &
             ',"nonce":'//json_string(nonce)//',"email":'//json_string(email)//',"email_verified":'//verified//'}'
    call response%json('{"id_token":'//json_string(base64url_encode('{"alg":"RS256"}')//'.'// &
                       base64url_encode(claims)//'.firma')//',"access_token":"x","token_type":"Bearer"}')
  end subroutine token

  !> Saca el primer campo de "a|b|c".
  function take(rest) result(field)
    character(len=:), allocatable, intent(inout) :: rest
    character(len=:), allocatable :: field
    integer :: bar
    bar = index(rest, '|')
    field = rest(:bar - 1)
    rest = rest(bar + 1:)
  end function take

end program fake_oidc
