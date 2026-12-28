!> Secretos cifrados (AES-256-GCM) y proveedores OIDC guardados en la base, contra PostgreSQL.
program test_oidc_admin
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t
  use tendroforge_auth, only: use_sessions
  use tendroforge_config, only: config_t, load_config
  use tendroforge_crypto, only: aes_gcm_seal, decrypt_secret, encrypt_secret
  use tendroforge_database, only: db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_oidc, only: delete_oidc_provider, load_oidc_provider, save_oidc_provider, use_oidc
  implicit none

  interface
    integer(c_int) function setenv(name, value, overwrite) bind(C)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: name(*), value(*)
      integer(c_int), value :: overwrite
    end function setenv
  end interface

  character(len=*), parameter :: SCHEMA = 'tf_oidc_admin_test'
  character(len=*), parameter :: KEY_B64 = 'q83vEjRWeJCrze8SNFZ4kKvN7xI0VniQq83vEjRWeJA='
  type(app_t) :: app, scratch  !< scratch: registrar las rutas dos veces en la misma app es un error
  type(config_t) :: config
  type(error_t), allocatable :: error

  call test_vectors()
  call test_secrets()
  call test_key_config()

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_oidc_admin necesita DATABASE_URL'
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
  call test_database_providers()
  call finish()

contains

  function hex(bytes) result(text)
    character(len=*), intent(in) :: bytes
    character(len=2*len(bytes)) :: text
    character(len=*), parameter :: DIGITS = '0123456789abcdef'
    integer :: i, b
    do i = 1, len(bytes)
      b = ichar(bytes(i:i))
      text(2*i - 1:2*i) = DIGITS(b/16 + 1:b/16 + 1)//DIGITS(mod(b, 16) + 1:mod(b, 16) + 1)
    end do
  end function hex

  logical function failed_with(error, code)
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: code
    failed_with = allocated(error)
    if (failed_with) failed_with = error%code == code
  end function failed_with

  !> Casos 13 y 14 de la especificación de GCM (McGrew y Viega): clave y nonce en cero.
  subroutine test_vectors()
    character(len=32) :: key
    character(len=12) :: nonce
    character(len=16) :: zeros
    key = repeat(char(0), 32)
    nonce = repeat(char(0), 12)
    zeros = repeat(char(0), 16)
    call check_text('GCM caso 13: solo tag', hex(aes_gcm_seal(key, nonce, '', '')), '530f8afbc74536b9a963b4f1c4cb738b')
    call check_text('GCM caso 14: 16 bytes', hex(aes_gcm_seal(key, nonce, '', zeros)), &
                    'cea7403d4d606b6e074ec5d3baf39d18'//'d0d1c8a799996bf0265b98b5d48ab919')
  end subroutine test_vectors

  subroutine test_secrets()
    character(len=32) :: key, other_key
    character(len=:), allocatable :: token, again, plain, tampered
    type(error_t), allocatable :: error

    key = repeat('k', 32)
    other_key = repeat('x', 32)
    token = encrypt_secret('client-secret-de-google', 'oidc:google', key)
    again = encrypt_secret('client-secret-de-google', 'oidc:google', key)
    call check('formato versionado', index(token, 'v1:') == 1)
    call check('nonce nuevo en cada cifrado', token /= again)
    call check('el secreto no aparece en claro', index(token, 'google') == 0)
    call decrypt_secret(token, 'oidc:google', key, plain, error)
    call check_text('ida y vuelta', plain, 'client-secret-de-google')
    call decrypt_secret(token, 'oidc:entra', key, plain, error)
    call check('otro AAD (otra fila) no descifra', failed_with(error, 'crypto.decrypt'))
    call decrypt_secret(token, 'oidc:google', other_key, plain, error)
    call check('otra clave no descifra', failed_with(error, 'crypto.decrypt'))
    tampered = token
    tampered(len(token) - 3:len(token) - 3) = merge('A', 'B', token(len(token) - 3:len(token) - 3) /= 'A')
    call decrypt_secret(tampered, 'oidc:google', key, plain, error)
    call check('un byte alterado se detecta', failed_with(error, 'crypto.decrypt'))
    call decrypt_secret('en claro', 'oidc:google', key, plain, error)
    call check('texto sin formato', failed_with(error, 'crypto.decrypt'))
  end subroutine test_secrets

  subroutine test_key_config()
    type(config_t) :: parsed
    type(error_t), allocatable :: error
    if (setenv('APP_SECRET_KEY'//c_null_char, KEY_B64//c_null_char, 1_c_int) /= 0) error stop 'setenv'
    call load_config(parsed, error)
    call check('APP_SECRET_KEY en base64 estandar', .not. allocated(error) .and. len(parsed%app_secret_key) == 32)
    if (setenv('APP_SECRET_KEY'//c_null_char, 'muy-corta'//c_null_char, 1_c_int) /= 0) error stop 'setenv'
    call load_config(parsed, error)
    call check('clave de otro largo no arranca', failed_with(error, 'config.invalid'))
    if (setenv('APP_SECRET_KEY'//c_null_char, KEY_B64//c_null_char, 1_c_int) /= 0) error stop 'setenv'
  end subroutine test_key_config

  integer function login_status(provider)
    character(len=*), intent(in) :: provider
    type(request_t) :: request
    type(response_t) :: response
    request = new_request('GET', '/auth/oidc/'//provider//'/login')
    call app%handle(request, response)
    login_status = response%status
  end function login_status

  subroutine test_database_providers()
    type(error_t), allocatable :: error
    type(result_t) :: row
    character(len=:), allocatable :: issuer, client_id, secret
    logical :: enabled, found
    character(len=:), allocatable :: key

    key = config%app_secret_key
    config%app_secret_key = ''
    config%public_url = 'https://app.example.com'
    deallocate (config%oidc)
    allocate (config%oidc(1))
    config%oidc(1)%name = 'google'
    config%oidc(1)%issuer = 'https://accounts.google.com'
    config%oidc(1)%client_id = 'id-google'
    config%oidc(1)%client_secret = 'secreto-google'
    call use_oidc(scratch, config)
    call save_oidc_provider('keycloak', 'http://127.0.0.1:1/realms/demo', 'tendro', 'secreto-keycloak', .true., error)
    call check('sin APP_SECRET_KEY no se guardan secretos', failed_with(error, 'crypto.no_key'))

    config%app_secret_key = key
    call use_oidc(app, config)
    call save_oidc_provider('keycloak', 'http://127.0.0.1:1/realms/demo', 'tendro', 'secreto-keycloak', .false., error)
    call check('guarda un proveedor', .not. allocated(error))
    call db_query("select client_secret_encrypted from tf_oidc_providers where name = 'keycloak'", result=row, &
                  error=error)
    call check('en la base el secreto va cifrado', row%rows() == 1)
    if (row%rows() == 1) call check('sin el secreto en claro', index(row%as_text(1, 'client_secret_encrypted'), &
                                    'secreto') == 0 .and. index(row%as_text(1, 'client_secret_encrypted'), 'v1:') == 1)
    call load_oidc_provider('keycloak', issuer, client_id, secret, enabled, found, error)
    call check_text('lo lee descifrado', secret, 'secreto-keycloak')
    call check('deshabilitado: el login no existe', login_status('keycloak') == 404)

    call save_oidc_provider('keycloak', 'http://127.0.0.1:1/realms/demo', 'tendro', '', .true., error)
    call load_oidc_provider('keycloak', issuer, client_id, secret, enabled, found, error)
    call check('actualizar sin secreto conserva el anterior', .not. allocated(error) .and. enabled .and. &
               secret == 'secreto-keycloak')
    call check('habilitado: el login lo encuentra (y su discovery falla aqui)', login_status('keycloak') == 502)

    call save_oidc_provider('google', 'https://accounts.google.com', 'x', 'y', .true., error)
    call check('un nombre del entorno esta reservado', failed_with(error, 'oidc.reserved_name'))
    call save_oidc_provider('nuevo', 'https://login.example.com', 'x', '', .true., error)
    call check('uno nuevo necesita secreto', failed_with(error, 'oidc.secret_required'))
    call save_oidc_provider('Mal Nombre', 'https://login.example.com', 'x', 'y', .true., error)
    call check('nombre invalido', failed_with(error, 'oidc.invalid_name'))
    call save_oidc_provider('inseguro', 'http://login.example.com', 'x', 'y', .true., error)
    call check('issuer sin https', failed_with(error, 'oidc.invalid_issuer'))

    call db_execute("insert into tf_oidc_providers (name, issuer, client_id, client_secret_encrypted) select "// &
                    "'copia', issuer, client_id, client_secret_encrypted from tf_oidc_providers where name = 'keycloak'", &
                    error=error)
    call load_oidc_provider('copia', issuer, client_id, secret, enabled, found, error)
    call check('un secreto copiado a otra fila no se descifra', failed_with(error, 'crypto.decrypt'))
    call check('y ese proveedor no queda usable', login_status('copia') == 404)

    call delete_oidc_provider('keycloak', error)
    call check('borrado: el login desaparece', .not. allocated(error) .and. login_status('keycloak') == 404)
  end subroutine test_database_providers

end program test_oidc_admin
