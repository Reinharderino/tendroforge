!> Connect unario sobre HTTP/1.1 (https://connectrpc.com/docs/protocol): una llamada es un `POST /<paquete>.<Servicio>/<Método>`
!> con el mensaje en el cuerpo, binario (`application/proto`) o proto3-JSON (`application/json`), y la respuesta con el mismo
!> formato. Los errores son siempre JSON: `{"code": "not_found", "message": "..."}` con el estado HTTP que corresponde.
!>
!> gRPC queda fuera: exige HTTP/2 y libmicrohttpd no lo tiene. Un cliente Connect (connect-es, connect-go...) habla este
!> protocolo tal cual.
!>
!> Aquí solo viven el códec de entrada y la traducción de errores. Lo que hace cada llamada lo escribe `forge build` para cada
!> entidad, reutilizando el mismo código que sirve el REST: las reglas, los permisos y la auditoría son una sola.
module tendroforge_connect
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_entity, only: error_response
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: request_t, response_t
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_protobuf, only: pb_reader_t, WIRE_FIXED64, WIRE_LENGTH, WIRE_VARINT
  use tendroforge_text, only: is_valid_utf8, json_string, real_text, string_t, to_lower, to_text
  implicit none
  private
  public :: connect_decode, connect_fail, connect_add, CONTENT_JSON, CONTENT_PROTO

  character(len=*), parameter :: CONTENT_JSON = 'application/json', CONTENT_PROTO = 'application/proto'

  !> `connect_add(json, 'nombre', valor)` agrega `"nombre":valor` a los miembros de un objeto proto3-JSON. Lo que se diferencia
  !> del JSON del REST: un entero de 64 bits va como texto (un número JSON pierde precisión pasados 2^53), y un valor sin
  !> asignar se omite en vez de escribirse `null`.
  interface connect_add
    module procedure add_text, add_int, add_int64, add_real, add_logical
  end interface connect_add

contains

  !> Lee el mensaje de entrada de una llamada a `values`, como pares nombre-texto, sin importar si llegó en binario o en JSON.
  !> `names`, `numbers` y `kinds` describen sus campos: `string`, `int32`, `int64`, `bool` o `double`. `binary` dice en qué
  !> formato hay que responder. Un campo desconocido se ignora, como en protobuf. Sin cuerpo, el mensaje está vacío.
  subroutine connect_decode(request, names, numbers, kinds, values, binary, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    type(pair_list_t), intent(out) :: values
    logical, intent(out) :: binary
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: media

    media = to_lower(request%header('content-type'))
    if (index(media, ';') > 0) media = media(:index(media, ';') - 1)
    media = trim(adjustl(media))
    binary = media == CONTENT_PROTO
    if (media /= CONTENT_PROTO .and. media /= CONTENT_JSON) then
      call fail(error, 'connect.content_type', 'El tipo de contenido debe ser application/proto o application/json')
      return
    end if
    if (binary) then
      call decode_binary(request%body, names, numbers, kinds, values, error)
    else
      call decode_json(request%body, names, kinds, values, error)
    end if
  end subroutine connect_decode

  subroutine decode_json(body, names, kinds, values, error)
    character(len=*), intent(in) :: body
    character(len=*), intent(in) :: names(:), kinds(:)
    type(pair_list_t), intent(inout) :: values
    type(error_t), allocatable, intent(out) :: error
    type(json_t) :: doc
    type(error_t), allocatable :: problem
    character(len=:), allocatable :: pointer, kind, text
    integer(int64) :: whole
    real(real64) :: fraction
    logical :: flag
    integer :: i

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
      if (kind == '' .or. kind == 'null') cycle
      select case (trim(kinds(i)))
      case ('string')
        if (kind /= 'string') call wrong(names(i), 'un texto', error)
        if (allocated(error)) return
        call doc%get_text(pointer, text, problem)
        call values%add(trim(names(i)), text)
      case ('int32', 'int64')
        ! proto3-JSON admite el entero como número o como texto.
        if (kind == 'string') then
          call doc%get_text(pointer, text, problem)
          call values%add(trim(names(i)), text)
        else if (kind == 'number') then
          call doc%get_int64(pointer, whole, problem)
          if (allocated(problem)) then
            call wrong(names(i), 'un entero', error)
            return
          end if
          call values%add(trim(names(i)), to_text_64(whole))
        else
          call wrong(names(i), 'un entero', error)
          return
        end if
      case ('bool')
        if (kind /= 'boolean') call wrong(names(i), 'verdadero o falso', error)
        if (allocated(error)) return
        call doc%get_logical(pointer, flag, problem)
        call values%add(trim(names(i)), trim(merge('true ', 'false', flag)))
      case ('double')
        if (kind /= 'number') call wrong(names(i), 'un número', error)
        if (allocated(error)) return
        call doc%get_real(pointer, fraction, problem)
        if (allocated(problem)) then
          call wrong(names(i), 'un número', error)
          return
        end if
        call values%add(trim(names(i)), real_text(fraction))
      end select
    end do
  end subroutine decode_json

  subroutine decode_binary(body, names, numbers, kinds, values, error)
    character(len=*), intent(in) :: body
    character(len=*), intent(in) :: names(:), kinds(:)
    integer, intent(in) :: numbers(:)
    type(pair_list_t), intent(inout) :: values
    type(error_t), allocatable, intent(out) :: error
    type(pb_reader_t) :: reader
    type(string_t) :: texts(size(names))
    logical :: seen(size(names)), ok
    integer :: number, wire, i

    seen = .false.
    call reader%init(body)
    do
      call reader%next(number, wire, ok)
      if (.not. ok) then
        ! Al final del mensaje es lo normal; en medio de un campo, el mensaje está mal formado.
        if (.not. reader%at_end()) call malformed(error)
        exit
      end if
      i = findloc(numbers, number, 1)
      if (i == 0) then
        call reader%skip(wire, ok)         ! un campo desconocido se ignora, como en protobuf
      else
        call read_value(reader, trim(kinds(i)), wire, trim(names(i)), texts(i)%text, ok, error)
        if (allocated(error)) return
        seen(i) = ok                       ! si un campo se repite, gana el último
      end if
      if (.not. ok) then
        call malformed(error)
        exit
      end if
    end do
    if (allocated(error)) return
    do i = 1, size(names)
      if (seen(i)) call values%add(trim(names(i)), texts(i)%text)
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
    integer(int64) :: number
    real(real64) :: fraction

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
    case ('string')
      if (wire /= WIRE_LENGTH) then
        call wrong(name, 'un texto', error)
        return
      end if
      call reader%read_bytes(bytes, ok)
      if (.not. ok) return
      if (is_valid_utf8(bytes)) then
        text = bytes
      else
        call wrong(name, 'texto UTF-8 válido', error)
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
