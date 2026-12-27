program test_crypto
  use checks, only: check, check_text, finish
  use tendroforge_crypto, only: base64url_decode, base64url_encode, hash_password, needs_rehash, random_token, &
                                secure_equals, sha256_hex, verify_password
  use tendroforge_error, only: error_t
  implicit none

  !> Generado con la CLI de referencia: printf password | argon2 somesaltsomesalt -id -t 2 -k 19456 -p 1 -l 32 -e
  character(len=*), parameter :: REFERENCE = &
    '$argon2id$v=19$m=19456,t=2,p=1$c29tZXNhbHRzb21lc2FsdA$K13EBUiG7JV+9ZxztmHFTdb7J0WQsnj2V8bZaqyPptE'

  call test_passwords()
  call test_sha256()
  call test_tokens()
  call test_base64url()
  call finish()

contains

  subroutine test_passwords()
    character(len=:), allocatable :: first, second, long
    type(error_t), allocatable :: error

    call check('verifica el vector de referencia', verify_password('password', REFERENCE))
    call check('rechaza otra contrasena', .not. verify_password('Password', REFERENCE))
    call check('rechaza un hash malformado sin caerse', .not. verify_password('password', '$argon2id$basura'))
    call check('rechaza un hash vacio', .not. verify_password('password', ''))

    call hash_password('correct horse battery staple', first, error)
    call check('hashea', .not. allocated(error))
    call check('usa Argon2id con los parametros de OWASP', index(first, '$argon2id$v=19$m=19456,t=2,p=1$') == 1)
    call check('el hash nuevo verifica', verify_password('correct horse battery staple', first))
    call hash_password('correct horse battery staple', second, error)
    call check('cada hash lleva su sal', first /= second)

    long = repeat('x', 100)
    call hash_password(long//'a', first, error)
    call check('no trunca contrasenas largas (bcrypt corta a 72)', .not. verify_password(long//'b', first))

    call check('los parametros actuales no piden rehacer', .not. needs_rehash(REFERENCE))
    call check('parametros viejos piden rehacer', &
               needs_rehash('$argon2id$v=19$m=65536,t=3,p=4$c29tZXNhbHQ$RdescudvJCsgt3ub+b+dWRWJTmaaJObG'))
    call check('otro algoritmo pide rehacer', needs_rehash('$2b$12$abcdefghijklmnopqrstuv'))
  end subroutine test_passwords

  subroutine test_sha256()
    call check_text('sha256 de abc', sha256_hex('abc'), &
                    'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad')
    call check_text('sha256 vacio', sha256_hex(''), &
                    'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855')
    call check_text('sha256 con byte nulo', sha256_hex('a'//char(0)//'b'), &
                    '59b271ae1bbcb1d31d41929817f4b16fb439eb4f31520b5ad1d5ce98920a7138')
  end subroutine test_sha256

  subroutine test_tokens()
    character(len=:), allocatable :: a, b
    a = random_token()
    b = random_token()
    call check('token de 256 bits en base64url', len(a) == 43)
    call check('solo caracteres seguros para URL y cookies', verify(a, &
               'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_') == 0)
    call check('tokens distintos', a /= b)
    call check('iguales', secure_equals('abcdef', 'abcdef'))
    call check('distintos', .not. secure_equals('abcdef', 'abcdeg'))
    call check('largos distintos', .not. secure_equals('abc', 'abcd'))
    call check('espacio final cuenta', .not. secure_equals('abc', 'abc '))
  end subroutine test_tokens

  subroutine test_base64url()
    character(len=:), allocatable :: decoded
    type(error_t), allocatable :: error
    integer :: i
    character(len=256) :: all_bytes

    call check_text('codifica', base64url_encode('hello?>'), 'aGVsbG8_Pg')
    call base64url_decode('aGVsbG8_Pg', decoded, error)
    call check_text('decodifica', decoded, 'hello?>')
    call base64url_decode('aGVsbG8_Pg==', decoded, error)
    call check('acepta relleno', .not. allocated(error) .and. decoded == 'hello?>')
    do i = 0, 255
      all_bytes(i + 1:i + 1) = char(i)
    end do
    call base64url_decode(base64url_encode(all_bytes), decoded, error)
    call check('ida y vuelta con todos los bytes', .not. allocated(error) .and. decoded == all_bytes)
    call base64url_decode('aGV+bG8', decoded, error)
    call check('rechaza el alfabeto estandar (+)', allocated(error))
    call base64url_decode('a', decoded, error)
    call check('rechaza largo imposible', allocated(error))
  end subroutine test_base64url

end program test_crypto
