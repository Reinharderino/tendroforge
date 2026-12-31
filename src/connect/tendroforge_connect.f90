!> Connect unario sobre HTTP/1.1 (https://connectrpc.com/docs/protocol): una llamada es un `POST /<paquete>.<Servicio>/<Método>`
!> con el mensaje en el cuerpo, binario (`application/proto`) o proto3-JSON (`application/json`), y la respuesta con el mismo
!> formato. Los errores son siempre JSON: `{"code": "not_found", "message": "..."}` con el estado HTTP que corresponde.
!>
!> gRPC queda fuera: exige HTTP/2 y libmicrohttpd no lo tiene. Un cliente Connect (connect-es, connect-go...) habla este
!> protocolo tal cual.
!>
!> Aquí solo viven el códec de entrada y la traducción de errores. Lo que hace cada llamada lo escribe `forge build` para cada
!> entidad, reutilizando el mismo código que sirve el REST: las reglas, los permisos y la auditoría son una sola. Las lecturas
!> traducen el mensaje a los parámetros que ya lee el REST (`connect_decode`); las escrituras, a un cuerpo JSON del REST
!> (`connect_rest_body`), de modo que la validación de campos es la misma.
module tendroforge_connect
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_entity, only: error_response
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: request_t, response_t
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_protobuf, only: format_iso_timestamp, pb_reader_t, read_timestamp, WIRE_FIXED64, WIRE_LENGTH, WIRE_VARINT
  use tendroforge_text, only: is_valid_utf8, json_string, real_text, string_t, to_lower, to_text
  implicit none
  private
  public :: connect_decode, connect_rest_body, connect_inner_request, connect_fail, connect_add
  public :: CONTENT_JSON, CONTENT_PROTO, CLEAR_FIELDS_NAME, CLEAR_FIELDS_NUMBER

  character(len=*), parameter :: CONTENT_JSON = 'application/json', CONTENT_PROTO = 'application/proto'

  !> En un `Update`, los campos que se ponen en NULL: protobuf no distingue "no enviado" de "cero", y esta lista (un campo
  !> `repeated string`) dice cuáles se limpian. En JSON, un `null` hace lo mismo.
  character(len=*), parameter :: CLEAR_FIELDS_NAME = 'clear_fields'
  integer, parameter :: CLEAR_FIELDS_NUMBER = 1000

  !> `connect_add(json, 'nombre', valor)` agrega `"nombre":valor` a los miembros de un objeto proto3-JSON. Lo que se diferencia
  !> del JSON del REST: un entero de 64 bits va como texto (un número JSON pierde precisión pasados 2^53), y un valor sin
  !> asignar se omite en vez de escribirse `null`.
  interface connect_add
    module procedure add_text, add_int, add_int64, add_real, add_logical
  end interface connect_add

contains

  ! ---- Entrada ----

  !> Lee el mensaje de entrada de una llamada a `values`, como pares nombre-texto, sin importar si llegó en binario o en JSON.
  !> `names`, `numbers` y `kinds` describen sus campos: `string`, `int32`, `int64`, `bool`, `double` o `timestamp`. `binary` dice en
  !> qué formato hay que responder. Un campo desconocido se ignora, como en protobuf. Sin cuerpo, el mensaje está vacío.
  subroutine connect_decode(request, names, numbers, kinds, values, binary, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    type(pair_list_t), intent(out) :: values
    logical, intent(out) :: binary
    type(error_t), allocatable, intent(out) :: error
    type(string_t) :: texts(size(names))
    logical :: seen(size(names)), cleared(size(names))
    integer :: i

    call read_message(request, names, numbers, kinds, texts, seen, cleared, binary, error)
    if (allocated(error)) return
    do i = 1, size(names)
      if (seen(i) .and. trim(kinds(i)) /= 'strings') call values%add(trim(names(i)), texts(i)%text)
    end do
  end subroutine connect_decode

  !> Lo mismo, pero como el cuerpo JSON que espera el REST: nombres de columna, enteros como números y `null` para lo que se
  !> limpia. Así `read_object` y `read_row` validan un alta o un cambio de Connect con las mismas reglas que el REST.
  subroutine connect_rest_body(request, names, numbers, kinds, body, binary, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    character(len=:), allocatable, intent(out) :: body
    logical, intent(out) :: binary
    type(error_t), allocatable, intent(out) :: error
    type(string_t) :: texts(size(names))
    logical :: seen(size(names)), cleared(size(names))
    character(len=:), allocatable :: members
    integer :: i

    body = '{}'
    call read_message(request, names, numbers, kinds, texts, seen, cleared, binary, error)
    if (allocated(error)) return
    members = ''
    do i = 1, size(names)
      if (trim(kinds(i)) == 'strings') cycle
      if (cleared(i)) then
        call append_member(members, trim(names(i)), 'null')
      else if (seen(i)) then
        select case (trim(kinds(i)))
        case ('string', 'timestamp')
          call append_member(members, trim(names(i)), json_string(texts(i)%text))
        case default                       ! enteros, booleanos y reales ya vienen como su literal JSON
          call append_member(members, trim(names(i)), texts(i)%text)
        end select
      end if
    end do
    body = '{'//members//'}'
  end subroutine connect_rest_body

  subroutine append_member(members, name, literal)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name, literal
    if (len(members) > 0) members = members//','
    members = members//json_string(name)//':'//literal
  end subroutine append_member

  !> La petición del REST que equivale a una llamada Connect de escritura: la misma (usuario, cliente, permisos, origen y
  !> cabeceras, que los ganchos pueden leer), con el método y el cuerpo ya traducidos y `key` como `{id}` de la ruta. Así
  !> `read_object`, `read_key`, los ganchos y la auditoría la reciben como si hubiera llegado por el REST.
  function connect_inner_request(request, method, body, key) result(inner)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: method, body
    character(len=*), intent(in), optional :: key
    type(request_t) :: inner

    inner = request
    inner%method = method
    inner%body = body
    call inner%set_header('Content-Type', CONTENT_JSON)
    if (present(key)) call inner%params%set('id', key)
  end function connect_inner_request

  !> El mensaje, campo por campo. `seen(i)`: llegó con valor; `cleared(i)`: se pidió dejarlo en NULL (un `null` en JSON, o su
  !> nombre en `clear_fields`). Un campo `strings` es la lista `clear_fields`, que ya se aplicó a `cleared`.
  subroutine read_message(request, names, numbers, kinds, texts, seen, cleared, binary, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    type(string_t), intent(out) :: texts(size(names))
    logical, intent(out) :: seen(size(names)), cleared(size(names)), binary
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: media

    seen = .false.
    cleared = .false.
    media = to_lower(request%header('content-type'))
    if (index(media, ';') > 0) media = media(:index(media, ';') - 1)
    media = trim(adjustl(media))
    binary = media == CONTENT_PROTO
    if (media /= CONTENT_PROTO .and. media /= CONTENT_JSON) then
      call fail(error, 'connect.content_type', 'El tipo de contenido debe ser application/proto o application/json')
      return
    end if
    if (binary) then
      call decode_binary(request%body, names, numbers, kinds, texts, seen, error)
    else
      call decode_json(request%body, names, kinds, texts, seen, cleared, error)
    end if
    if (.not. allocated(error)) call apply_clear_list(names, kinds, texts, seen, cleared, error)
  end subroutine read_message

  !> Los nombres de `clear_fields` pasan a `cleared`. Uno que no es un campo, o que además trae valor, es un error.
  subroutine apply_clear_list(names, kinds, texts, seen, cleared, error)
    character(len=*), intent(in) :: names(:), kinds(:)
    type(string_t), intent(in) :: texts(:)
    logical, intent(inout) :: seen(:), cleared(:)
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: list, name
    integer :: list_at, start, finish, target, i

    list_at = 0
    do i = 1, size(kinds)
      if (trim(kinds(i)) == 'strings') list_at = i
    end do
    if (list_at == 0) return
    if (.not. seen(list_at)) return
    list = texts(list_at)%text
    start = 1
    do while (start <= len(list))
      finish = start + index(list(start:), achar(10)) - 2
      if (finish < start - 1) finish = len(list)
      name = list(start:finish)
      start = finish + 2
      if (len(name) == 0) cycle
      target = 0
      do i = 1, size(names)
        if (trim(names(i)) == name .and. trim(kinds(i)) /= 'strings') target = i
      end do
      if (target == 0) then
        call fail(error, 'connect.invalid', 'clear_fields menciona "'//name//'", que no es un campo')
        return
      end if
      if (seen(target)) then
        call fail(error, 'connect.invalid', 'El campo '//name//' llega con valor y también en clear_fields')
        return
      end if
      cleared(target) = .true.
    end do
  end subroutine apply_clear_list

  subroutine decode_json(body, names, kinds, texts, seen, cleared, error)
    character(len=*), intent(in) :: body
    character(len=*), intent(in) :: names(:), kinds(:)
    type(string_t), intent(inout) :: texts(:)
    logical, intent(inout) :: seen(:), cleared(:)
    type(error_t), allocatable, intent(out) :: error
    type(json_t) :: doc
    type(error_t), allocatable :: problem
    character(len=:), allocatable :: pointer, kind, text, list
    integer(int64) :: whole
    real(real64) :: fraction
    logical :: flag
    integer :: i, item

    if (len_trim(body) == 0) return
    call json_parse(body, doc, problem)
    if (allocated(problem)) then
      call fail(error, 'connect.invalid', 'El cuerpo no es JSON: '//problem%message)
      return
    end if
    if (doc%type_of('') /= 'object') then
      call fail(error, 'connect.invalid', 'El mensaje debe ser un objeto JSON')
      return
    end if
    do i = 1, size(names)
      pointer = '/'//trim(names(i))
      kind = doc%type_of(pointer)
      if (kind == '') cycle
      if (kind == 'null') then
        cleared(i) = trim(kinds(i)) /= 'strings'
        cycle
      end if
      select case (trim(kinds(i)))
      case ('string', 'timestamp')
        if (kind /= 'string') call wrong(names(i), 'un texto', error)
        if (allocated(error)) return
        call doc%get_text(pointer, text, problem)
        texts(i)%text = text
      case ('int32', 'int64')
        ! proto3-JSON admite el entero como número o como texto.
        if (kind == 'string') then
          call doc%get_text(pointer, text, problem)
          if (.not. is_integer(text)) call wrong(names(i), 'un entero', error)
          if (allocated(error)) return
          texts(i)%text = text
        else if (kind == 'number') then
          call doc%get_int64(pointer, whole, problem)
          if (allocated(problem)) then
            call wrong(names(i), 'un entero', error)
            return
          end if
          texts(i)%text = to_text_64(whole)
        else
          call wrong(names(i), 'un entero', error)
          return
        end if
      case ('bool')
        if (kind /= 'boolean') call wrong(names(i), 'verdadero o falso', error)
        if (allocated(error)) return
        call doc%get_logical(pointer, flag, problem)
        texts(i)%text = trim(merge('true ', 'false', flag))
      case ('double')
        if (kind /= 'number') call wrong(names(i), 'un número', error)
        if (allocated(error)) return
        call doc%get_real(pointer, fraction, problem)
        if (allocated(problem)) then
          call wrong(names(i), 'un número', error)
          return
        end if
        texts(i)%text = real_text(fraction)
      case ('strings')
        if (kind /= 'array') call wrong(names(i), 'una lista de textos', error)
        if (allocated(error)) return
        list = ''
        do item = 0, doc%count(pointer) - 1
          call doc%get_text(pointer//'/'//to_text(item), text, problem)
          if (allocated(problem)) then
            call wrong(names(i), 'una lista de textos', error)
            return
          end if
          list = list//text//achar(10)
        end do
        texts(i)%text = list
      end select
      seen(i) = .true.
    end do
  end subroutine decode_json

  pure logical function is_integer(text)
    character(len=*), intent(in) :: text
    integer :: first
    first = 1
    if (len(text) > 0) then
      if (text(1:1) == '-') first = 2
    end if
    is_integer = len(text) >= first .and. len(text) <= 20
    if (is_integer) is_integer = verify(text(first:), '0123456789') == 0
  end function is_integer

  subroutine decode_binary(body, names, numbers, kinds, texts, seen, error)
    character(len=*), intent(in) :: body
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    type(string_t), intent(inout) :: texts(:)
    logical, intent(inout) :: seen(:)
    type(error_t), allocatable, intent(out) :: error
    type(pb_reader_t) :: reader
    character(len=:), allocatable :: text
    logical :: ok
    integer :: number, wire, i

    call reader%init(body)
    do
      call reader%next(number, wire, ok)
      if (.not. ok) then
        ! Al final del mensaje es lo normal; en medio de un campo, el mensaje está mal formado.
        if (.not. reader%at_end()) call malformed(error)
        return
      end if
      i = findloc(numbers, number, 1)
      if (i == 0) then
        call reader%skip(wire, ok)         ! un campo desconocido se ignora, como en protobuf
      else
        call read_value(reader, trim(kinds(i)), wire, trim(names(i)), text, ok, error)
        if (allocated(error)) return
        if (ok) then
          if (trim(kinds(i)) == 'strings' .and. seen(i)) then
            texts(i)%text = texts(i)%text//text//achar(10)          ! una lista: cada aparición suma
          else if (trim(kinds(i)) == 'strings') then
            texts(i)%text = text//achar(10)
          else
            texts(i)%text = text                                    ! si un campo se repite, gana el último
          end if
          seen(i) = .true.
        end if
      end if
      if (.not. ok) then
        call malformed(error)
        return
      end if
    end do
  end subroutine decode_binary

  !> El valor de un campo conocido, como texto. `error` solo para un tipo equivocado; un mensaje cortado es `ok` falso.
  subroutine read_value(reader, kind, wire, name, text, ok, error)
    type(pb_reader_t), intent(inout) :: reader
    character(len=*), intent(in) :: kind, name
    integer, intent(in) :: wire
    character(len=:), allocatable, intent(out) :: text
    logical, intent(out) :: ok
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: bytes
    integer(int64) :: number, seconds
    real(real64) :: fraction
    integer :: nanos

    text = ''
    ok = .true.
    select case (kind)
    case ('int32', 'int64', 'bool')
      if (wire /= WIRE_VARINT) then
        if (kind == 'bool') then
          call wrong(name, 'verdadero o falso', error)
        else
          call wrong(name, 'un entero', error)
        end if
        return
      end if
      call reader%read_varint(number, ok)
      if (.not. ok) return
      if (kind == 'bool') then
        text = trim(merge('true ', 'false', number /= 0))
      else if (kind == 'int32' .and. (number > huge(1) .or. number < -huge(1) - 1)) then
        call wrong(name, 'un entero de 32 bits', error)
      else
        text = to_text_64(number)
      end if
    case ('string', 'strings')
      if (wire /= WIRE_LENGTH) then
        call wrong(name, 'un texto', error)
        return
      end if
      call reader%read_bytes(bytes, ok)
      if (.not. ok) return
      if (.not. is_valid_utf8(bytes)) then
        call wrong(name, 'texto UTF-8 válido', error)
      else if (index(bytes, achar(0)) > 0) then
        ! PostgreSQL no admite NUL en un texto, y el JSON del REST lo escribiría como \u0000, que su parser rechaza.
        call wrong(name, 'texto sin bytes nulos', error)
      else
        text = bytes
      end if
    case ('timestamp')
      if (wire /= WIRE_LENGTH) then
        call wrong(name, 'un timestamp', error)
        return
      end if
      call reader%read_bytes(bytes, ok)
      if (.not. ok) return
      call read_timestamp(bytes, seconds, nanos, ok)
      if (.not. ok) then
        call wrong(name, 'un timestamp válido', error)
        ok = .true.
        return
      end if
      call format_iso_timestamp(seconds, nanos, text, ok)
      if (.not. ok) then
        call wrong(name, 'un timestamp entre los años 1 y 9999', error)
        ok = .true.
      end if
    case ('double')
      if (wire /= WIRE_FIXED64) then
        call wrong(name, 'un número', error)
        return
      end if
      call reader%read_double(fraction, ok)
      if (ok) text = real_text(fraction)
    case default
      call reader%skip(wire, ok)
    end select
  end subroutine read_value

  subroutine malformed(error)
    type(error_t), allocatable, intent(out) :: error
    call fail(error, 'connect.invalid', 'El mensaje protobuf está truncado o mal formado')
  end subroutine malformed

  subroutine wrong(name, expected, error)
    character(len=*), intent(in) :: name, expected
    type(error_t), allocatable, intent(out) :: error
    call fail(error, 'connect.invalid', 'El campo '//trim(name)//' debe ser '//trim(expected))
  end subroutine wrong

  function to_text_64(number) result(text)
    integer(int64), intent(in) :: number
    character(len=:), allocatable :: text
    character(len=24) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function to_text_64

  ! ---- Errores ----

  !> Responde un error en el formato de Connect. El código sale del mismo criterio que usa el REST para el estado HTTP, de
  !> modo que una regla de dominio rota es `invalid_argument` y una fila ausente, `not_found`.
  subroutine connect_fail(request, response, error)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), intent(in) :: error
    character(len=:), allocatable :: message, code
    integer :: status, http_status

    message = ''
    if (error%code == 'connect.content_type') then
      call response%problem(415, error%message)
      call response%add_header('Accept-Post', CONTENT_PROTO//', '//CONTENT_JSON)
      return
    end if
    if (error%code == 'connect.invalid') then
      status = 400
      message = error%message
    else
      call error_response(request, error, status, message)
    end if
    call connect_code(status, code, http_status)
    call response%bytes(CONTENT_JSON, '{"code":'//json_string(code)//',"message":'//json_string(message)//'}', http_status)
  end subroutine connect_fail

  !> El código de Connect de un estado HTTP del REST, y el estado HTTP que Connect define para ese código.
  subroutine connect_code(rest_status, code, http_status)
    integer, intent(in) :: rest_status
    character(len=:), allocatable, intent(out) :: code
    integer, intent(out) :: http_status

    select case (rest_status)
    case (400, 422); code = 'invalid_argument'; http_status = 400
    case (401); code = 'unauthenticated'; http_status = 401
    case (403); code = 'permission_denied'; http_status = 403
    case (404); code = 'not_found'; http_status = 404
    case (409); code = 'already_exists'; http_status = 409
    case (429); code = 'resource_exhausted'; http_status = 429
    case (503); code = 'unavailable'; http_status = 503
    case default; code = 'internal'; http_status = 500
    end select
  end subroutine connect_code

  ! ---- Salida: proto3-JSON ----

  subroutine add_member(members, name, literal)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name, literal
    if (.not. allocated(members)) members = ''
    if (len(members) > 0) members = members//','
    members = members//json_string(name)//':'//literal
  end subroutine add_member

  subroutine add_text(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(in) :: value
    if (allocated(value)) call add_member(members, name, json_string(value))
  end subroutine add_text

  subroutine add_int(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    integer, allocatable, intent(in) :: value
    if (allocated(value)) call add_member(members, name, to_text(value))
  end subroutine add_int

  subroutine add_int64(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(in) :: value
    if (allocated(value)) call add_member(members, name, '"'//to_text_64(value)//'"')
  end subroutine add_int64

  subroutine add_real(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(in) :: value
    character(len=:), allocatable :: literal
    if (.not. allocated(value)) return
    literal = real_text(value)
    ! proto3-JSON escribe NaN e infinito como texto; real_text los deja vacíos.
    if (len(literal) == 0) literal = '"NaN"'
    call add_member(members, name, literal)
  end subroutine add_real

  subroutine add_logical(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    logical, allocatable, intent(in) :: value
    if (allocated(value)) call add_member(members, name, trim(merge('true ', 'false', value)))
  end subroutine add_logical

end module tendroforge_connect
