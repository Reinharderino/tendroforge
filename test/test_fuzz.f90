!> Fuzz de lo que recibe entrada ajena: JSON, percent-encoding, formularios, cookies y base64url.
!>
!> Dos clases de comprobación por objetivo: (1) un round-trip canónico, donde la entrada es válida por construcción y
!> el resultado se conoce, y (2) la misma entrada mutada, que puede aceptarse o rechazarse pero nunca romper el
!> proceso ni quedarse sin terminar. Con `-fcheck=all` y valgrind (o `scripts/fuzz.sh`, con ASAN/UBSAN) cualquier
!> lectura fuera de rango es un fallo.
!>
!> Corta y fija por defecto; FUZZ_ITERATIONS y FUZZ_SEED la cambian (ver fuzz_support).
program test_fuzz
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_quiet_nan, ieee_positive_inf, ieee_value
  use fuzz_support, only: SYNTAX, escape, iterations_from_env, mutate, rng_t, seed_from_env
  use tendroforge_connect, only: connect_decode, connect_rest_body
  use tendroforge_crypto, only: base64url_decode, base64url_encode
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t
  use tendroforge_json, only: MAX_DEPTH, json_member, json_new, json_parse, json_t, json_value_t, to_json
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_protobuf, only: format_iso_timestamp, pb_writer_t
  use tendroforge_text, only: is_valid_utf8, json_string, real_text
  use tendroforge_url, only: parse_form, percent_decode, percent_encode
  implicit none

  integer, parameter :: MAX_REPORTED = 8
  integer :: passed = 0, failed = 0, reported = 0
  integer(int64) :: seed
  integer :: iterations

  seed = seed_from_env()
  iterations = iterations_from_env(150)
  write (*, '(a,i0,a,i0,a)') 'fuzz: semilla ', seed, ', ', iterations, ' vueltas por objetivo'
  call fuzz_json()
  call fuzz_percent()
  call fuzz_form()
  call fuzz_cookie()
  call fuzz_base64()
  call fuzz_connect()
  call fuzz_rest_body()
  call check_contract()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  ! ---- JSON ----

  subroutine fuzz_json()
    type(rng_t) :: rng
    type(json_t) :: doc, other
    type(error_t), allocatable :: error, other_error
    character(len=:), allocatable :: text, expected, mutated, got
    integer(int64) :: number, parsed
    integer :: i

    call rng%seed(seed + 1)
    do i = 1, iterations
      call generate_document(rng, text, expected, number)
      call json_parse(text, doc, error)
      call record('json válido se lee', .not. allocated(error), 'json', i, text)
      if (.not. allocated(error)) then
        call doc%get_text('/s', got, error)
        call record('el texto sale como se escribió', .not. allocated(error), 'json', i, text)
        if (.not. allocated(error)) call record('el texto decodificado coincide', got == expected, 'json', i, text)
        call doc%get_int64('/n', parsed, error)
        call record('el entero coincide', .not. allocated(error) .and. parsed == number, 'json', i, text)
      end if

      mutated = mutate(rng, text, SYNTAX)
      call json_parse(mutated, other, other_error)
      if (allocated(other_error)) then
        call record('un rechazo trae un código json.*', index(other_error%code, 'json.') == 1, 'json', i, mutated)
      else
        call record('lo aceptado tiene tipo', len(other%type_of('')) > 0, 'json', i, mutated)
      end if
    end do
  end subroutine fuzz_json

  !> {"s": <texto con escapes>, "n": <entero>, "a": <valor cualquiera>}, y lo que `s` y `n` deben valer.
  subroutine generate_document(rng, text, expected, number)
    type(rng_t), intent(inout) :: rng
    character(len=:), allocatable, intent(out) :: text, expected
    integer(int64), intent(out) :: number
    character(len=:), allocatable :: literal, free
    character(len=24) :: digits

    call generate_string(rng, literal, expected)
    number = int(rng%below(2000000000), int64) - 1000000000_int64
    write (digits, '(i0)') number
    call generate_value(rng, 0, free)
    text = ' {"s": '//literal//', "n": '//trim(digits)//', "a": '//free//' } '
  end subroutine generate_document

  !> Un texto JSON con escapes de todas las clases, y los bytes que debe dar al leerlo.
  subroutine generate_string(rng, literal, expected)
    type(rng_t), intent(inout) :: rng
    character(len=:), allocatable, intent(out) :: literal, expected
    integer :: pieces, i

    literal = '"'
    expected = ''
    do pieces = 1, rng%below(9)
      select case (rng%below(11))
      case (0)
        literal = literal//'\"'
        expected = expected//'"'
      case (1)
        literal = literal//'\\'
        expected = expected//'\'
      case (2)
        literal = literal//'\/'
        expected = expected//'/'
      case (3)
        literal = literal//'\n'
        expected = expected//achar(10)
      case (4)
        literal = literal//'\t'
        expected = expected//achar(9)
      case (5)
        literal = literal//'é'
        expected = expected//char(195)//char(169)
      case (6)
        literal = literal//'€'
        expected = expected//char(226)//char(130)//char(172)
      case (7)
        literal = literal//'😀'
        expected = expected//char(240)//char(159)//char(152)//char(128)
      case (8)
        literal = literal//char(195)//char(169)   ! UTF-8 sin escapar
        expected = expected//char(195)//char(169)
      case default
        do i = 1, 1 + rng%below(6)
          literal = literal//achar(97 + rng%below(26))
          expected = expected//literal(len(literal):len(literal))
        end do
      end select
    end do
    literal = literal//'"'
  end subroutine generate_string

  recursive subroutine generate_value(rng, depth, text)
    type(rng_t), intent(inout) :: rng
    integer, intent(in) :: depth
    character(len=:), allocatable, intent(out) :: text
    character(len=:), allocatable :: item, ignored
    character(len=12) :: key
    integer :: kind, i

    kind = rng%below(7)
    if (depth >= 4 .and. kind >= 5) kind = rng%below(5)
    select case (kind)
    case (0)
      text = 'null'
    case (1)
      text = 'true'
      if (rng%below(2) == 0) text = 'false'
    case (2)
      call generate_number(rng, text)
    case (3, 4)
      call generate_string(rng, text, ignored)
    case (5)
      text = '['
      do i = 1, rng%below(5)
        call generate_value(rng, depth + 1, item)
        if (i > 1) text = text//' , '
        text = text//item
      end do
      text = text//']'
    case default
      text = '{'
      do i = 1, rng%below(5)
        write (key, '(a,i0)') 'k', i
        call generate_value(rng, depth + 1, item)
        if (i > 1) text = text//','
        text = text//'"'//trim(key)//'":'//item
      end do
      text = text//'}'
    end select
  end subroutine generate_value

  !> -?(0|[1-9][0-9]*)(.[0-9]+)?([eE][+-]?[0-9]+)?
  subroutine generate_number(rng, text)
    type(rng_t), intent(inout) :: rng
    character(len=:), allocatable, intent(out) :: text
    integer :: i

    text = ''
    if (rng%below(3) == 0) text = '-'
    if (rng%below(4) == 0) then
      text = text//'0'
    else
      text = text//achar(49 + rng%below(9))
      do i = 1, rng%below(6)
        text = text//achar(48 + rng%below(10))
      end do
    end if
    if (rng%below(3) == 0) then
      text = text//'.'
      do i = 0, rng%below(4)
        text = text//achar(48 + rng%below(10))
      end do
    end if
    if (rng%below(4) == 0) then
      text = text//merge('e', 'E', rng%below(2) == 0)
      if (rng%below(2) == 0) text = text//merge('+', '-', rng%below(2) == 0)
      do i = 0, rng%below(2)
        text = text//achar(48 + rng%below(10))
      end do
    end if
  end subroutine generate_number

  ! ---- percent-encoding ----

  subroutine fuzz_percent()
    type(rng_t) :: rng
    character(len=:), allocatable :: raw, encoded, decoded, noise
    logical :: ok
    integer :: i

    call rng%seed(seed + 2)
    do i = 1, iterations
      raw = random_text(rng, 40)
      encoded = percent_encode(raw)
      call percent_decode(encoded, decoded, ok)
      call record('decode(encode(x)) vuelve a x', ok, 'percent', i, raw)
      if (ok) call record('los bytes coinciden', decoded == raw, 'percent', i, raw)

      ! Con bytes cualesquiera: se acepta si y solo si es UTF-8 válido y sin NUL.
      raw = random_bytes(rng, 40)
      call percent_decode(percent_encode(raw), decoded, ok)
      call record('solo se acepta UTF-8 válido sin NUL', ok .eqv. (is_valid_utf8(raw) .and. index(raw, char(0)) == 0), &
                  'percent', i, raw)
      raw = random_text(rng, 40)
      call record('lo codificado es ASCII imprimible', verify(encoded, &
                  'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~%') == 0, 'percent', i, raw)

      noise = mutate(rng, encoded//'%41+%zz%', SYNTAX)
      call percent_decode(noise, decoded, ok)
      call percent_decode(noise, decoded, ok, plus_as_space=.true.)
      call record('basura no rompe percent_decode', .true., 'percent', i, noise)
    end do
  end subroutine fuzz_percent

  ! ---- formularios ----

  subroutine fuzz_form()
    type(rng_t) :: rng
    type(pair_list_t) :: pairs, other
    character(len=:), allocatable :: body, value, mutated
    character(len=40) :: values(5)
    character(len=16) :: key
    logical :: ok
    integer :: i, j, count, lengths(5)

    call rng%seed(seed + 3)
    do i = 1, iterations
      count = 1 + rng%below(5)
      body = ''
      do j = 1, count
        value = random_text(rng, 12)
        values(j) = value
        lengths(j) = len(value)
        write (key, '(a,i0)') 'campo', j
        if (j > 1) body = body//'&'
        body = body//trim(key)//'='//percent_encode(value)
      end do
      call parse_form(body, pairs, ok)
      call record('un formulario válido se lee', ok, 'form', i, body)
      if (ok) then
        do j = 1, count
          write (key, '(a,i0)') 'campo', j
          call record('cada campo conserva su valor', pairs%get(trim(key)) == values(j)(:lengths(j)), 'form', i, body)
        end do
      end if

      mutated = mutate(rng, body, SYNTAX)
      call parse_form(mutated, other, ok)
      call record('un formulario roto no rompe parse_form', .true., 'form', i, mutated)
    end do
  end subroutine fuzz_form

  ! ---- cookies ----

  subroutine fuzz_cookie()
    type(rng_t) :: rng
    type(request_t) :: request
    character(len=:), allocatable :: header, mutated, expected
    integer :: i, j

    call rng%seed(seed + 4)
    do i = 1, iterations
      expected = ''
      do j = 1, 1 + rng%below(10)
        expected = expected//achar(97 + rng%below(26))
      end do
      header = 'x=1; a='//expected//'; b=2'
      request = new_request('GET', '/')
      call request%add_header('Cookie', header)
      call record('la cookie se lee', request%cookie('a') == expected, 'cookie', i, header)

      mutated = mutate(rng, header, SYNTAX//'= ;')
      request = new_request('GET', '/')
      call request%add_header('Cookie', mutated)
      expected = request%cookie('a')
      expected = request%cookie('')
      call record('una cabecera rota no rompe request%cookie', .true., 'cookie', i, mutated)
    end do
  end subroutine fuzz_cookie

  ! ---- base64url ----

  subroutine fuzz_base64()
    type(rng_t) :: rng
    type(error_t), allocatable :: error
    character(len=:), allocatable :: raw, encoded, decoded, noise
    integer :: i

    call rng%seed(seed + 5)
    do i = 1, iterations
      raw = random_bytes(rng, 48)
      encoded = base64url_encode(raw)
      call base64url_decode(encoded, decoded, error)
      call record('decode(encode(x)) vuelve a x', .not. allocated(error), 'base64', i, raw)
      if (.not. allocated(error)) call record('los bytes coinciden', decoded == raw, 'base64', i, raw)

      noise = mutate(rng, encoded, 'AZaz09-_=+/ ')
      call base64url_decode(noise, decoded, error)
      call record('basura no rompe base64url_decode', .true., 'base64', i, noise)
    end do
  end subroutine fuzz_base64

  ! ---- Connect: el mensaje de entrada, en binario y en JSON ----

  subroutine fuzz_connect()
    character(len=*), parameter :: NAMES(6) = [character(len=10) :: 'limit', 'offset', 'q', 'categoria', 'activo', 'peso']
    integer, parameter :: NUMBERS(6) = [1, 2, 3, 4, 5, 6]
    character(len=*), parameter :: KINDS(6) = [character(len=6) :: 'int32', 'int32', 'string', 'int64', 'bool', 'double']
    type(rng_t) :: rng
    type(pb_writer_t) :: message
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    character(len=:), allocatable :: text, binary_body, json_body, mutated
    integer(int64) :: big
    real(real64) :: fraction
    integer :: limit, offset, i
    logical :: flag, binary

    call rng%seed(seed + 6)
    do i = 1, iterations
      limit = rng%below(2000000) - 1000000
      offset = rng%below(2000000) - 1000000
      text = random_text(rng, 24)
      big = rng%next()
      flag = rng%below(2) == 0
      fraction = real(rng%below(2000000) - 1000000, real64)/100.0_real64

      message = pb_writer_t()
      call message%int32(1, limit)
      call message%int32(2, offset)
      call message%string(3, text)
      call message%int64(4, big)
      call message%bool(5, flag)
      call message%double(6, fraction)
      binary_body = message%contents()
      json_body = '{"limit": '//itoa(int(limit, int64))//', "offset": "'//itoa(int(offset, int64))//'", '// &
                  '"q": '//json_string(text)//', "categoria": "'//itoa(big)//'", '// &
                  '"activo": '//trim(merge('true ', 'false', flag))//', "peso": '//real_text(fraction)//'}'

      call decode('application/proto', binary_body, NAMES, NUMBERS, KINDS, values, binary, error)
      call record('connect binario válido se lee', .not. allocated(error) .and. binary, 'connect', i, binary_body)
      if (.not. allocated(error)) call check_values(values, limit, offset, text, big, flag, fraction, 'binario', i, binary_body)
      call decode('application/json', json_body, NAMES, NUMBERS, KINDS, values, binary, error)
      call record('connect JSON válido se lee', .not. allocated(error) .and. .not. binary, 'connect', i, json_body)
      if (.not. allocated(error)) call check_values(values, limit, offset, text, big, flag, fraction, 'JSON', i, json_body)

      mutated = mutate(rng, binary_body, SYNTAX)
      call decode('application/proto', mutated, NAMES, NUMBERS, KINDS, values, binary, error)
      if (allocated(error)) then
        call record('un protobuf roto se rechaza con un código connect.*', index(error%code, 'connect.') == 1, &
                    'connect', i, mutated)
      end if
      mutated = mutate(rng, json_body, SYNTAX)
      call decode('application/json', mutated, NAMES, NUMBERS, KINDS, values, binary, error)
      if (allocated(error)) then
        call record('un JSON roto se rechaza con un código connect.*', index(error%code, 'connect.') == 1, 'connect', i, mutated)
      end if
      mutated = random_bytes(rng, 40)
      call decode('application/proto', mutated, NAMES, NUMBERS, KINDS, values, binary, error)
      call record('bytes al azar no rompen el decodificador', .true., 'connect', i, mutated)
    end do
  end subroutine fuzz_connect

  subroutine decode(media, body, names, numbers, kinds, values, binary, error)
    character(len=*), intent(in) :: media, body
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    type(pair_list_t), intent(out) :: values
    logical, intent(out) :: binary
    type(error_t), allocatable, intent(out) :: error
    type(request_t) :: request

    request = new_request('POST', '/x', body)
    call request%add_header('Content-Type', media)
    call connect_decode(request, names, numbers, kinds, values, binary, error)
  end subroutine decode

  subroutine check_values(values, limit, offset, text, big, flag, fraction, how, iteration, input)
    type(pair_list_t), intent(in) :: values
    integer, intent(in) :: limit, offset, iteration
    character(len=*), intent(in) :: text, how, input
    integer(int64), intent(in) :: big
    logical, intent(in) :: flag
    real(real64), intent(in) :: fraction

    call record(how//': limit', values%get('limit') == itoa(int(limit, int64)), 'connect', iteration, input)
    call record(how//': offset', values%get('offset') == itoa(int(offset, int64)), 'connect', iteration, input)
    call record(how//': q (UTF-8, con escapes)', values%get('q') == text, 'connect', iteration, input)
    call record(how//': un int64 completo, sin perder cifras', values%get('categoria') == itoa(big), 'connect', iteration, input)
    call record(how//': bool', values%get('activo') == trim(merge('true ', 'false', flag)), 'connect', iteration, input)
    call record(how//': double', values%get('peso') == real_text(fraction), 'connect', iteration, input)
  end subroutine check_values

  ! ---- Connect: del mensaje al cuerpo REST de una escritura ----

  !> Dos propiedades. (1) Round-trip: un mensaje válido por construcción, binario o JSON, da un cuerpo con exactamente esos valores y
  !> los `null` de lo que se limpia. (2) Siempre que se acepte un mensaje, mutado o no, el cuerpo que se produce es JSON válido:
  !> es lo que luego lee el mismo parser del REST, y un cuerpo roto sería un fallo del traductor y no del cliente.
  subroutine fuzz_rest_body()
    character(len=*), parameter :: NAMES(7) = [character(len=12) :: 'nombre', 'precio', 'stock', 'activo', 'peso', 'creado', &
                                                                       'clear_fields']
    integer, parameter :: NUMBERS(7) = [2, 3, 4, 5, 6, 7, 1000]
    character(len=*), parameter :: KINDS(7) = [character(len=9) :: 'string', 'string', 'int32', 'bool', 'double', 'timestamp', &
                                                                   'strings']
    type(rng_t) :: rng
    type(pb_writer_t) :: message, stamp
    type(error_t), allocatable :: error
    character(len=:), allocatable :: text, body, mutated, iso, binary_body, json_body
    integer(int64) :: seconds
    integer :: stock, i
    logical :: flag, binary, clear_precio, clear_peso, flag_ok
    real(real64) :: fraction

    call rng%seed(seed + 7)
    do i = 1, iterations
      text = random_text(rng, 20)
      stock = rng%below(2000000) - 1000000
      flag = rng%below(2) == 0
      fraction = real(rng%below(2000000) - 1000000, real64)/100.0_real64
      seconds = int(rng%below(2000000000), int64)*100_int64 - 5000000000_int64
      call format_iso_timestamp(seconds, 0, iso, flag_ok)
      clear_precio = rng%below(2) == 0
      clear_peso = rng%below(2) == 0

      message = pb_writer_t()
      call message%string(2, text)
      call message%int32(4, stock)
      call message%bool(5, flag)
      stamp = pb_writer_t()
      if (seconds /= 0) call stamp%int64(1, seconds)
      call message%message(7, stamp%contents())
      if (.not. clear_peso) call message%double(6, fraction)
      if (clear_precio) call message%string(1000, 'precio')
      if (clear_peso) call message%string(1000, 'peso')
      binary_body = message%contents()
      json_body = '{"nombre": '//json_string(text)//', "stock": '//itoa(int(stock, int64))//', "activo": '// &
                  trim(merge('true ', 'false', flag))//', "creado": "'//iso//'"'
      if (.not. clear_peso) json_body = json_body//', "peso": '//real_text(fraction)
      json_body = json_body//', "clear_fields": ['
      if (clear_precio) json_body = json_body//'"precio"'
      if (clear_precio .and. clear_peso) json_body = json_body//', '
      if (clear_peso) json_body = json_body//'"peso"'
      json_body = json_body//']}'

      call rest_body('application/proto', binary_body, NAMES, NUMBERS, KINDS, body, binary, error)
      call record('connect: un mensaje binario de escritura válido se traduce', .not. allocated(error), 'rest', i, binary_body)
      if (.not. allocated(error)) call check_body(body, 'binario', i, text, stock, iso, flag, clear_precio, clear_peso, fraction)
      call rest_body('application/json', json_body, NAMES, NUMBERS, KINDS, body, binary, error)
      call record('connect: un mensaje JSON de escritura válido se traduce', .not. allocated(error), 'rest', i, json_body)
      if (.not. allocated(error)) call check_body(body, 'JSON', i, text, stock, iso, flag, clear_precio, clear_peso, fraction)

      mutated = mutate(rng, binary_body, SYNTAX)
      call rest_body('application/proto', mutated, NAMES, NUMBERS, KINDS, body, binary, error)
      if (.not. allocated(error)) call json_valid(body, 'binario mutado', i)
      mutated = mutate(rng, json_body, SYNTAX)
      call rest_body('application/json', mutated, NAMES, NUMBERS, KINDS, body, binary, error)
      if (.not. allocated(error)) call json_valid(body, 'JSON mutado', i)
      mutated = random_bytes(rng, 40)
      call rest_body('application/proto', mutated, NAMES, NUMBERS, KINDS, body, binary, error)
      if (.not. allocated(error)) call json_valid(body, 'bytes al azar', i)
    end do

  end subroutine fuzz_rest_body

  subroutine json_valid(candidate, how, iteration)
    character(len=*), intent(in) :: candidate, how
    integer, intent(in) :: iteration
    type(json_t) :: doc
    type(error_t), allocatable :: parse_error

    call json_parse(candidate, doc, parse_error)
    call record('connect: lo que se acepta se traduce a JSON válido ('//how//')', .not. allocated(parse_error), 'rest', &
                iteration, candidate)
  end subroutine json_valid

  subroutine check_body(candidate, how, iteration, text, stock, iso, flag, clear_precio, clear_peso, fraction)
    character(len=*), intent(in) :: candidate, how, text, iso
    integer, intent(in) :: iteration, stock
    logical, intent(in) :: flag, clear_precio, clear_peso
    real(real64), intent(in) :: fraction
    type(json_t) :: doc
    type(error_t), allocatable :: parse_error
    character(len=:), allocatable :: got
    real(real64) :: number
    integer :: whole
    logical :: ok_cleared, got_flag

    call json_parse(candidate, doc, parse_error)
    call record('connect '//how//': el cuerpo es JSON', .not. allocated(parse_error), 'rest', iteration, candidate)
    if (allocated(parse_error)) return
    call doc%get_text('/nombre', got, parse_error)
    call doc%get_int('/stock', whole, parse_error)
    call record('connect '//how//': nombre y stock', got == text .and. whole == stock, 'rest', iteration, candidate)
    call doc%get_text('/creado', got, parse_error)
    call record('connect '//how//': el timestamp vuelve como ISO', got == iso, 'rest', iteration, candidate)
    call doc%get_logical('/activo', got_flag, parse_error)
    call record('connect '//how//': bool', got_flag .eqv. flag, 'rest', iteration, candidate)
    ok_cleared = (doc%type_of('/precio') == 'null') .eqv. clear_precio
    if (clear_peso) then
      ok_cleared = ok_cleared .and. doc%type_of('/peso') == 'null'
    else
      call doc%get_real('/peso', number, parse_error)
      ok_cleared = ok_cleared .and. abs(number - fraction) <= 1.0e-9_real64*max(1.0_real64, abs(fraction))
    end if
    call record('connect '//how//': lo que se limpia es null y lo demás conserva su valor', ok_cleared, 'rest', iteration, &
                candidate)
  end subroutine check_body


  subroutine rest_body(media, body, names, numbers, kinds, result, binary, error)
    character(len=*), intent(in) :: media, body
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    character(len=:), allocatable, intent(out) :: result
    logical, intent(out) :: binary
    type(error_t), allocatable, intent(out) :: error
    type(request_t) :: request

    request = new_request('POST', '/x', body)
    call request%add_header('Content-Type', media)
    call connect_rest_body(request, names, numbers, kinds, result, binary, error)
  end subroutine rest_body

  ! ---- contrato de NaN e infinito ----

  !> La entrada rechaza NaN e infinito; la salida, que no tiene cómo escribirlos, escribe null: un JSON válido siempre.
  subroutine check_contract()
    type(json_t) :: doc
    type(json_value_t) :: written
    type(error_t), allocatable :: error
    character(len=*), parameter :: REJECTED(*) = [character(len=12) :: '[NaN]', '[Infinity]', '[-Infinity]', '[nan]', &
                                                  '[+1]', '[.5]', '[1.]', '[01]', '[0x10]']
    real(real64) :: nan, infinity
    integer :: i

    do i = 1, size(REJECTED)
      call json_parse(trim(REJECTED(i)), doc, error)
      call record('la entrada rechaza '//trim(REJECTED(i)), allocated(error), 'contrato', i, trim(REJECTED(i)))
    end do
    nan = ieee_value(nan, ieee_quiet_nan)
    infinity = ieee_value(infinity, ieee_positive_inf)
    written = json_new(json_member('a', nan)//json_member('b', infinity)//json_member('c', -infinity)// &
                       json_member('d', 1.5_real64))
    call record('la salida escribe null para NaN e infinito', to_json(written) == '{"a":null,"b":null,"c":null,"d":1.5}', &
                'contrato', 0, to_json(written))
    call json_parse(repeat('[', MAX_DEPTH + 1)//repeat(']', MAX_DEPTH + 1), doc, error)
    call record('más de MAX_DEPTH niveles se rechaza', allocated(error), 'contrato', 0, 'profundidad')
    call json_parse(repeat('[', MAX_DEPTH)//repeat(']', MAX_DEPTH), doc, error)
    call record('MAX_DEPTH niveles se acepta', .not. allocated(error), 'contrato', 0, 'profundidad')
  end subroutine check_contract

  subroutine record(name, ok, target, iteration, input)
    character(len=*), intent(in) :: name, target, input
    logical, intent(in) :: ok
    integer, intent(in) :: iteration

    if (ok) then
      passed = passed + 1
      return
    end if
    failed = failed + 1
    if (reported >= MAX_REPORTED) return
    reported = reported + 1
    write (*, '(a)') 'FALLA  '//target//': '//name//' (FUZZ_SEED='//itoa(seed)//', vuelta '//itoa(int(iteration, int64))// &
                     ') entrada: '//escape(input)
  end subroutine record

  !> UTF-8 válido y sin NUL: ASCII, y secuencias de 2, 3 y 4 bytes.
  function random_text(rng, longest) result(text)
    type(rng_t), intent(inout) :: rng
    integer, intent(in) :: longest
    character(len=:), allocatable :: text
    integer :: k

    text = ''
    do k = 1, rng%below(longest)
      select case (rng%below(8))
      case (0)
        text = text//char(195)//char(169)
      case (1)
        text = text//char(226)//char(130)//char(172)
      case (2)
        text = text//char(240)//char(159)//char(152)//char(128)
      case default
        text = text//achar(1 + rng%below(127))
      end select
    end do
  end function random_text

  function random_bytes(rng, longest) result(bytes)
    type(rng_t), intent(inout) :: rng
    integer, intent(in) :: longest
    character(len=:), allocatable :: bytes
    integer :: k

    bytes = ''
    do k = 1, rng%below(longest)
      bytes = bytes//rng%byte()
    end do
  end function random_bytes

  function itoa(number) result(text)
    integer(int64), intent(in) :: number
    character(len=:), allocatable :: text
    character(len=24) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function itoa

end program test_fuzz
