!> Primitivas para autenticación: contraseñas con Argon2id, SHA-256, tokens aleatorios, comparación en
!> tiempo constante y base64url. Los algoritmos los ponen libargon2 y OpenSSL; aquí no hay criptografía
!> escrita a mano.
module tendroforge_crypto
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char, c_signed_char
  use tendroforge_error, only: error_t, fail
  implicit none
  private
  public :: hash_password, verify_password, needs_rehash, sha256_hex, sha256_bytes, random_token, random_bytes, &
            secure_equals, base64url_encode, base64url_decode, base64_decode, pkce_challenge, &
            aes_gcm_seal, encrypt_secret, decrypt_secret, KEY_BYTES

  !> Parámetros de OWASP para Argon2id: 19 MiB, 2 pasadas, 1 carril (~50 ms por login). Con N workers
  !> hasheando a la vez se usan hasta N x 19 MiB. Si se cambian, needs_rehash avisa en el siguiente login.
  integer, parameter :: PASSES = 2, MEMORY_KIB = 19456, LANES = 1
  character(len=*), parameter :: CURRENT_PREFIX = '$argon2id$v=19$m=19456,t=2,p=1$'
  integer, parameter :: ENCODED_SIZE = 160, TOKEN_BYTES = 32
  integer, parameter :: KEY_BYTES = 32, NONCE_BYTES = 12, TAG_BYTES = 16
  character(len=*), parameter :: SECRET_FORMAT = 'v1:'  !< el prefijo permite cambiar de formato o rotar la clave
  character(len=*), parameter :: BASE64URL = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_'
  character(len=*), parameter :: HEX = '0123456789abcdef'

  interface
    integer(c_int) function tendroforge_entropy(bytes, length) bind(C)
      import :: c_int, c_signed_char
      integer(c_signed_char), intent(out) :: bytes(*)
      integer(c_int), value :: length
    end function tendroforge_entropy
    integer(c_int) function tendroforge_argon2_hash(password, password_length, passes, memory_kib, lanes, &
                                                    encoded, encoded_size) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: password(*)
      integer(c_int), value :: password_length, passes, memory_kib, lanes, encoded_size
      character(kind=c_char), intent(out) :: encoded(*)
    end function tendroforge_argon2_hash
    integer(c_int) function tendroforge_argon2_verify(encoded, password, password_length) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: encoded(*), password(*)
      integer(c_int), value :: password_length
    end function tendroforge_argon2_verify
    integer(c_int) function tendroforge_sha256(data, length, digest) bind(C)
      import :: c_char, c_int, c_signed_char
      character(kind=c_char), intent(in) :: data(*)
      integer(c_int), value :: length
      integer(c_signed_char), intent(out) :: digest(*)
    end function tendroforge_sha256
    integer(c_int) function tendroforge_aes_gcm_encrypt(key, nonce, aad, aad_length, plain, plain_length, cipher, &
                                                        tag) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: key(*), nonce(*), aad(*), plain(*)
      integer(c_int), value :: aad_length, plain_length
      character(kind=c_char), intent(out) :: cipher(*), tag(*)
    end function tendroforge_aes_gcm_encrypt
    integer(c_int) function tendroforge_aes_gcm_decrypt(key, nonce, aad, aad_length, cipher, cipher_length, tag, &
                                                        plain) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: key(*), nonce(*), aad(*), cipher(*), tag(*)
      integer(c_int), value :: aad_length, cipher_length
      character(kind=c_char), intent(out) :: plain(*)
    end function tendroforge_aes_gcm_decrypt
    integer(c_int) function tendroforge_secure_equals(a, b, length) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: a(*), b(*)
      integer(c_int), value :: length
    end function tendroforge_secure_equals
  end interface

contains

  subroutine hash_password(password, encoded, error)
    character(len=*), intent(in) :: password
    character(len=:), allocatable, intent(out) :: encoded
    type(error_t), allocatable, intent(out) :: error
    character(len=ENCODED_SIZE) :: buffer

    encoded = ''
    buffer = ''
    if (tendroforge_argon2_hash(password, len(password, c_int), PASSES, MEMORY_KIB, LANES, buffer, &
                                ENCODED_SIZE) == 0) then
      call fail(error, 'crypto.hash_failed', 'No se pudo calcular el hash de la contraseña')
      return
    end if
    encoded = buffer(:index(buffer, c_null_char) - 1)
  end subroutine hash_password

  logical function verify_password(password, encoded)
    character(len=*), intent(in) :: password, encoded
    verify_password = .false.
    if (index(encoded, '$argon2id$') /= 1) return
    verify_password = tendroforge_argon2_verify(encoded//c_null_char, password, len(password, c_int)) /= 0
  end function verify_password

  !> Verdadero si el hash usa otros parámetros: conviene rehacerlo ahora que se conoce la contraseña.
  pure logical function needs_rehash(encoded)
    character(len=*), intent(in) :: encoded
    needs_rehash = index(encoded, CURRENT_PREFIX) /= 1
  end function needs_rehash

  function sha256_hex(data) result(digest_hex)
    character(len=*), intent(in) :: data
    character(len=64) :: digest_hex
    character(len=32) :: digest
    integer :: i, byte

    digest = sha256_bytes(data)
    do i = 1, 32
      byte = ichar(digest(i:i))
      digest_hex(2*i - 1:2*i) = HEX(byte/16 + 1:byte/16 + 1)//HEX(mod(byte, 16) + 1:mod(byte, 16) + 1)
    end do
  end function sha256_hex

  function sha256_bytes(data) result(digest)
    character(len=*), intent(in) :: data
    character(len=32) :: digest
    integer(c_signed_char) :: raw(32)
    integer :: i

    if (tendroforge_sha256(data, len(data, c_int), raw) == 0) error stop 'tendroforge: SHA-256 falló'
    do i = 1, 32
      digest(i:i) = char(iand(int(raw(i)), 255))
    end do
  end function sha256_bytes

  !> code_challenge de PKCE con el método S256 (RFC 7636).
  function pkce_challenge(verifier) result(challenge)
    character(len=*), intent(in) :: verifier
    character(len=:), allocatable :: challenge
    challenge = base64url_encode(sha256_bytes(verifier))
  end function pkce_challenge

  function random_bytes(count) result(bytes)
    integer, intent(in) :: count
    character(len=count) :: bytes
    integer(c_signed_char) :: raw(count)
    integer :: i

    if (tendroforge_entropy(raw, int(count, c_int)) == 0) error stop 'tendroforge: sin aleatoriedad del sistema'
    do i = 1, count
      bytes(i:i) = char(iand(int(raw(i)), 255))
    end do
  end function random_bytes

  !> 256 bits aleatorios en base64url: para sesiones, CSRF, state y nonce.
  function random_token() result(token)
    character(len=:), allocatable :: token
    token = base64url_encode(random_bytes(TOKEN_BYTES))
  end function random_token

  !> Compara secretos sin revelar por el tiempo cuántos caracteres coinciden.
  logical function secure_equals(a, b)
    character(len=*), intent(in) :: a, b
    secure_equals = .false.
    if (len(a) /= len(b)) return
    if (len(a) == 0) then
      secure_equals = .true.
      return
    end if
    secure_equals = tendroforge_secure_equals(a, b, len(a, c_int)) /= 0
  end function secure_equals

  !> RFC 4648, sección 5, sin relleno.
  function base64url_encode(data) result(text)
    character(len=*), intent(in) :: data
    character(len=:), allocatable :: text
    integer :: i, used, group, remaining

    allocate (character(len=(4*len(data) + 2)/3) :: text)
    used = 0
    do i = 1, len(data), 3
      remaining = min(3, len(data) - i + 1)
      group = ishft(ichar(data(i:i)), 16)
      if (remaining > 1) group = ior(group, ishft(ichar(data(i + 1:i + 1)), 8))
      if (remaining > 2) group = ior(group, ichar(data(i + 2:i + 2)))
      call put(ishft(group, -18))
      call put(iand(ishft(group, -12), 63))
      if (remaining > 1) call put(iand(ishft(group, -6), 63))
      if (remaining > 2) call put(iand(group, 63))
    end do
    text = text(:used)

  contains

    subroutine put(value)
      integer, intent(in) :: value
      used = used + 1
      text(used:used) = BASE64URL(value + 1:value + 1)
    end subroutine put

  end function base64url_encode

  !> AES-256-GCM con un nonce dado: devuelve cifrado seguido del tag. Para vectores de prueba y para
  !> encrypt_secret; nunca reutilices un nonce con la misma clave.
  function aes_gcm_seal(key, nonce, aad, plaintext) result(sealed)
    character(len=*), intent(in) :: key, nonce, aad, plaintext
    character(len=:), allocatable :: sealed
    character(len=max(len(plaintext), 1)) :: cipher
    character(len=TAG_BYTES) :: tag

    if (len(key) /= KEY_BYTES .or. len(nonce) /= NONCE_BYTES) error stop 'tendroforge: clave o nonce de largo inválido'
    if (tendroforge_aes_gcm_encrypt(key, nonce, aad//' ', len(aad, c_int), plaintext//' ', len(plaintext, c_int), &
                                    cipher, tag) == 0) error stop 'tendroforge: AES-GCM falló'
    sealed = cipher(:len(plaintext))//tag
  end function aes_gcm_seal

  !> Cifra un secreto para guardarlo en la base. `aad` lo ata a su contexto (por ejemplo, el nombre del
  !> proveedor): descifrarlo con otro AAD falla, así que copiarlo a otra fila no sirve.
  function encrypt_secret(plaintext, aad, key) result(token)
    character(len=*), intent(in) :: plaintext, aad, key
    character(len=:), allocatable :: token, nonce
    nonce = random_bytes(NONCE_BYTES)
    token = SECRET_FORMAT//base64url_encode(nonce//aes_gcm_seal(key, nonce, aad, plaintext))
  end function encrypt_secret

  !> Falla con crypto.decrypt si el texto, el AAD o la clave no corresponden.
  subroutine decrypt_secret(token, aad, key, plaintext, error)
    character(len=*), intent(in) :: token, aad, key
    character(len=:), allocatable, intent(out) :: plaintext
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: raw
    character(len=:), allocatable :: buffer
    integer :: cipher_length

    plaintext = ''
    if (len(key) /= KEY_BYTES .or. index(token, SECRET_FORMAT) /= 1) then
      call fail(error, 'crypto.decrypt', 'El secreto cifrado no tiene un formato conocido')
      return
    end if
    call base64url_decode(token(len(SECRET_FORMAT) + 1:), raw, error)
    if (allocated(error) .or. len(raw) < NONCE_BYTES + TAG_BYTES) then
      call fail(error, 'crypto.decrypt', 'El secreto cifrado está dañado')
      return
    end if
    cipher_length = len(raw) - NONCE_BYTES - TAG_BYTES
    allocate (character(len=max(cipher_length, 1)) :: buffer)
    if (tendroforge_aes_gcm_decrypt(key, raw(:NONCE_BYTES), aad//' ', len(aad, c_int), &
                                    raw(NONCE_BYTES + 1:)//' ', int(cipher_length, c_int), &
                                    raw(len(raw) - TAG_BYTES + 1:), buffer) == 0) then
      call fail(error, 'crypto.decrypt', 'No se pudo descifrar el secreto: la clave o los datos no corresponden')
      return
    end if
    plaintext = buffer(:cipher_length)
  end subroutine decrypt_secret

  !> base64 estándar (RFC 4648, sección 4), como el de HTTP Basic.
  subroutine base64_decode(text, data, error)
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: data
    type(error_t), allocatable, intent(out) :: error
    character(len=len(text)) :: translated
    integer :: i

    translated = text
    do i = 1, len(text)
      if (text(i:i) == '+') translated(i:i) = '-'
      if (text(i:i) == '/') translated(i:i) = '_'
      if (text(i:i) == '-' .or. text(i:i) == '_') translated(i:i) = '!'  ! no pertenecen al estándar
    end do
    call base64url_decode(translated, data, error)
  end subroutine base64_decode

  !> Acepta el relleno `=` final (algunos emisores lo ponen); rechaza el alfabeto estándar.
  subroutine base64url_decode(text, data, error)
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: data
    type(error_t), allocatable, intent(out) :: error
    integer :: length, i, value, bits, accumulator, used

    data = ''
    length = len(text)
    do while (length > 0)
      if (text(length:length) /= '=') exit
      length = length - 1
    end do
    if (mod(length, 4) == 1 .or. verify(text(:length), BASE64URL) /= 0) then
      call fail(error, 'crypto.base64url', 'base64url inválido')
      return
    end if
    deallocate (data)
    allocate (character(len=3*length/4) :: data)
    used = 0
    bits = 0
    accumulator = 0
    do i = 1, length
      value = index(BASE64URL, text(i:i)) - 1
      accumulator = ior(ishft(iand(accumulator, 65535), 6), value)
      bits = bits + 6
      if (bits >= 8) then
        bits = bits - 8
        used = used + 1
        data(used:used) = char(iand(ishft(accumulator, -bits), 255))
      end if
    end do
    data = data(:used)
  end subroutine base64url_decode

end module tendroforge_crypto
