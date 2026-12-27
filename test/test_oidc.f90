program test_oidc
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, check_text, finish
  use tendroforge_crypto, only: base64url_encode, pkce_challenge
  use tendroforge_error, only: error_t
  use tendroforge_fetch, only: is_allowed_url
  use tendroforge_json, only: json_t
  use tendroforge_oidc, only: safe_return_path, validate_id_token
  use tendroforge_url, only: percent_encode
  implicit none

  character(len=*), parameter :: ISSUER = 'https://login.example.com', CLIENT = 'mi-app', NONCE = 'n-0S6_WzA2Mj'
  integer(int64), parameter :: NOW = 1767225600_int64

  call check_text('PKCE S256: vector de RFC 7636', pkce_challenge('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'), &
                  'E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM')
  call check_text('percent_encode', percent_encode('a b/c?d=é~'), 'a%20b%2Fc%3Fd%3D%C3%A9~')
  call test_return_paths()
  call test_urls()
  call test_tokens()
  call finish()

contains

  subroutine test_return_paths()
    call check_text('ruta propia', safe_return_path('/panel?x=1'), '/panel?x=1')
    call check_text('vacio va al inicio', safe_return_path(''), '/')
    call check_text('URL absoluta: redireccion abierta', safe_return_path('https://evil.example'), '/')
    call check_text('//host: redireccion abierta', safe_return_path('//evil.example/x'), '/')
    call check_text('/\host: redireccion abierta en navegadores', safe_return_path('/\evil.example'), '/')
    call check_text('controles', safe_return_path('/a'//achar(10)//'b'), '/')
  end subroutine test_return_paths

  subroutine test_urls()
    call check('https', is_allowed_url('https://accounts.google.com/o/oauth2/v2/auth'))
    call check('http hacia otro host no', .not. is_allowed_url('http://accounts.google.com/'))
    call check('http a localhost', is_allowed_url('http://localhost:9000/token'))
    call check('http a 127.0.0.1', is_allowed_url('http://127.0.0.1:9000/token'))
    call check('localhost seguido de otro nombre no', .not. is_allowed_url('http://localhost.evil.example/'))
    call check('127.0.0.1 seguido de otro nombre no', .not. is_allowed_url('http://127.0.0.1.evil.example/'))
    call check('otros esquemas no', .not. is_allowed_url('file:///etc/passwd'))
  end subroutine test_urls

  function token(claims) result(jwt)
    character(len=*), intent(in) :: claims
    character(len=:), allocatable :: jwt
    jwt = base64url_encode('{"alg":"RS256","typ":"JWT"}')//'.'//base64url_encode(claims)//'.firma'
  end function token

  function claims(aud, exp, nonce_value, extra) result(text)
    character(len=*), intent(in) :: aud, exp, nonce_value
    character(len=*), intent(in), optional :: extra
    character(len=:), allocatable :: text
    text = '{"iss":"'//ISSUER//'","sub":"12345","aud":'//aud//',"exp":'//exp//',"iat":1767225500,'// &
           '"nonce":"'//nonce_value//'","email":"ana@example.com","email_verified":true'
    if (present(extra)) text = text//','//extra
    text = text//'}'
  end function claims

  logical function rejects(jwt)
    character(len=*), intent(in) :: jwt
    type(json_t) :: parsed
    type(error_t), allocatable :: error
    call validate_id_token(jwt, ISSUER, CLIENT, NONCE, NOW, parsed, error)
    rejects = allocated(error)
    if (rejects) rejects = error%code == 'oidc.invalid_token'
  end function rejects

  subroutine test_tokens()
    type(json_t) :: parsed
    type(error_t), allocatable :: error
    character(len=:), allocatable :: subject

    call validate_id_token(token(claims('"'//CLIENT//'"', '1767229200', NONCE)), ISSUER, CLIENT, NONCE, NOW, &
                           parsed, error)
    call check('ID token valido', .not. allocated(error))
    call parsed%get_text('/sub', subject, error)
    call check_text('devuelve los claims', subject, '12345')

    call check('emisor equivocado', rejects(replace(token(claims('"'//CLIENT//'"', '1767229200', NONCE)), &
               'login.example.com', 'login.evil.example')))
    call check('para otra app', rejects(token(claims('"otra-app"', '1767229200', NONCE))))
    call check('aud en arreglo con esta app', .not. rejects(token(claims('["'//CLIENT//'"]', '1767229200', NONCE))))
    call check('varias audiencias sin azp', rejects(token(claims('["'//CLIENT//'","otra"]', '1767229200', NONCE))))
    call check('varias audiencias con azp correcto', .not. rejects(token(claims('["'//CLIENT//'","otra"]', &
               '1767229200', NONCE, '"azp":"'//CLIENT//'"'))))
    call check('vencido', rejects(token(claims('"'//CLIENT//'"', '1767225599', NONCE))))
    call check('nonce distinto (repeticion)', rejects(token(claims('"'//CLIENT//'"', '1767229200', 'otro'))))
    call check('sin firma ni partes', rejects('solo-un-texto'))
    call check('datos que no son JSON', rejects('eyJ9.bm8tanNvbg.x'))
    call check('emitido en el futuro', rejects(replace(token(claims('"'//CLIENT//'"', '1767299999', NONCE)), &
               '"iat":1767225500', '"iat":1767299000')))
  end subroutine test_tokens

  function replace(text, old, new) result(changed)
    character(len=*), intent(in) :: text, old, new
    character(len=:), allocatable :: changed, payload, header, rest
    type(error_t), allocatable :: error
    integer :: first, second, at
    first = index(text, '.')
    second = first + index(text(first + 1:), '.')
    header = text(:first)
    rest = text(second:)
    call decode(text(first + 1:second - 1), payload, error)
    at = index(payload, old)
    if (at > 0) payload = payload(:at - 1)//new//payload(at + len(old):)
    changed = header//base64url_encode(payload)//rest
  end function replace

  subroutine decode(text, data, error)
    use tendroforge_crypto, only: base64url_decode
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: data
    type(error_t), allocatable, intent(out) :: error
    call base64url_decode(text, data, error)
  end subroutine decode

end program test_oidc
