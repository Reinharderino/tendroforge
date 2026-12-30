!> Lo que comparten todas las entidades que genera `forge build`: leer campos, filtros y claves de una
!> petición, pasar filas a JSON y responder errores. El código generado solo declara; la lógica está aquí.
!>
!> Un campo es un `allocatable`: sin asignar significa NULL (o ausente). Las rutinas de lectura no hacen
!> nada si `error` ya viene asignado, así se encadenan sin un `if` entre medio y gana el primer error.
module tendroforge_entity
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_database, only: result_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: request_t, response_t
  use tendroforge_json, only: json_t
  use tendroforge_log, only: log_error
  use tendroforge_query, only: changes_t, column_t
  use tendroforge_text, only: json_string, real_text, to_text
  implicit none
  private
  public :: read_object, read_field, read_filter, read_page, read_key, load_value, load_timestamp, set_value, json_add
  public :: like_pattern, respond_error
  public :: count_characters, error_response, parse_integer, parse_real  ! para tendroforge_pages

  character(len=*), parameter :: DIGITS = '0123456789'

  !> Campo del cuerpo JSON. `seen` indica si venía; `required` exige que venga; `not_null` rechaza null.
  interface read_field
    module procedure read_field_text, read_field_int, read_field_int64, read_field_real, read_field_logical
  end interface read_field

  !> Filtro opcional de la query string. Queda sin asignar si no vino.
  interface read_filter
    module procedure read_filter_text, read_filter_int, read_filter_int64, read_filter_real, read_filter_logical
  end interface read_filter

  !> El `{id}` de la ruta. Una clave con forma inválida no existe: responde 404, igual que una ausente.
  interface read_key
    module procedure read_key_text, read_key_int, read_key_int64
  end interface read_key

  interface load_value
    module procedure load_text, load_int, load_int64, load_real, load_logical
  end interface load_value

  !> Un valor sin asignar se guarda como NULL.
  interface set_value
    module procedure set_text, set_int, set_int64, set_real, set_logical
  end interface set_value

  !> Agrega `"nombre":valor` a los miembros de un objeto JSON; sin asignar, `null`.
  interface json_add
    module procedure add_text, add_int, add_int64, add_real, add_logical
  end interface json_add

contains

  ! ---- Cuerpo JSON ----

  !> Lee el cuerpo y exige un objeto que solo tenga campos de `known` (nombres separados por espacios).
  !> Rechazar lo desconocido avisa de los errores de tipeo y de los intentos de escribir campos que no
  !> se exponen, en vez de ignorarlos en silencio.
  subroutine read_object(request, known, body, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: known
    type(json_t), intent(out) :: body
    type(error_t), allocatable, intent(inout) :: error
    integer :: start, finish, found

    if (allocated(error)) return
    call request%read_json(body, error)
    if (allocated(error)) return
    if (body%type_of('') /= 'object') then
      call fail(error, 'entity.invalid', 'Se esperaba un objeto JSON')
      return
    end if
    found = 0
    start = 1
    do while (start <= len(known))
      finish = index(known(start:)//' ', ' ') + start - 2
      if (body%has('/'//known(start:finish))) found = found + 1
      start = finish + 2
    end do
    if (found /= body%count('')) then
      call fail(error, 'entity.unknown_field', 'Hay campos que no se pueden escribir. Se admiten: '//known)
    end if
  end subroutine read_object

  !> Verdadero si el campo trae un valor que leer; resuelve ausente, null y los errores de ambos.
  logical function has_value(body, name, seen, error, required, not_null)
    type(json_t), intent(in) :: body
    character(len=*), intent(in) :: name
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in), optional :: required, not_null

    has_value = .false.
    seen = .false.
    if (allocated(error)) return
    if (.not. body%has('/'//name)) then
      if (present(required)) then
        if (required) call fail(error, 'entity.required', 'Falta el campo "'//name//'"')
      end if
      return
    end if
    seen = .true.
    has_value = .not. body%is_null('/'//name)
    if (has_value .or. .not. present(not_null)) return
    if (not_null) call fail(error, 'entity.required', 'El campo "'//name//'" no puede ser null')
  end function has_value

  subroutine read_field_text(body, name, value, seen, error, required, not_null, max_length)
    type(json_t), intent(in) :: body
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in), optional :: required, not_null
    integer, intent(in), optional :: max_length
    logical :: read_it

    read_it = has_value(body, name, seen, error, required, not_null)
    if (.not. seen .or. allocated(error)) return
    if (allocated(value)) deallocate (value)
    if (.not. read_it) return
    call body%get_text('/'//name, value, error)
    if (allocated(error) .or. .not. present(max_length)) return
    if (count_characters(value) > max_length) then
      call fail(error, 'entity.too_long', 'El campo "'//name//'" admite hasta '//to_text(max_length)//' caracteres')
    end if
  end subroutine read_field_text

  subroutine read_field_int64(body, name, value, seen, error, required, not_null)
    type(json_t), intent(in) :: body
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in), optional :: required, not_null
    logical :: read_it

    read_it = has_value(body, name, seen, error, required, not_null)
    if (.not. seen .or. allocated(error)) return
    if (allocated(value)) deallocate (value)
    if (.not. read_it) return
    allocate (value)
    call body%get_int64('/'//name, value, error)
  end subroutine read_field_int64

  subroutine read_field_int(body, name, value, seen, error, required, not_null)
    type(json_t), intent(in) :: body
    character(len=*), intent(in) :: name
    integer, allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in), optional :: required, not_null
    logical :: read_it

    read_it = has_value(body, name, seen, error, required, not_null)
    if (.not. seen .or. allocated(error)) return
    if (allocated(value)) deallocate (value)
    if (.not. read_it) return
    allocate (value)
    call body%get_int('/'//name, value, error)
  end subroutine read_field_int

  subroutine read_field_real(body, name, value, seen, error, required, not_null)
    type(json_t), intent(in) :: body
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in), optional :: required, not_null
    logical :: read_it

    read_it = has_value(body, name, seen, error, required, not_null)
    if (.not. seen .or. allocated(error)) return
    if (allocated(value)) deallocate (value)
    if (.not. read_it) return
    allocate (value)
    call body%get_real('/'//name, value, error)
  end subroutine read_field_real

  subroutine read_field_logical(body, name, value, seen, error, required, not_null)
    type(json_t), intent(in) :: body
    character(len=*), intent(in) :: name
    logical, allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in), optional :: required, not_null
    logical :: read_it

    read_it = has_value(body, name, seen, error, required, not_null)
    if (.not. seen .or. allocated(error)) return
    if (allocated(value)) deallocate (value)
    if (.not. read_it) return
    allocate (value)
    call body%get_logical('/'//name, value, error)
  end subroutine read_field_logical

  !> PostgreSQL mide varchar(n) en caracteres, no en bytes. El texto ya es UTF-8 válido.
  pure integer function count_characters(text)
    character(len=*), intent(in) :: text
    integer :: i
    count_characters = 0
    do i = 1, len(text)
      if (iand(ichar(text(i:i)), 192) /= 128) count_characters = count_characters + 1
    end do
  end function count_characters

  ! ---- Query string y ruta ----

  !> Un formulario GET envía también los filtros en blanco: `?activo=` es lo mismo que no filtrar.
  logical function has_filter(request, name)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name
    has_filter = len(request%query%get(name)) > 0
  end function has_filter

  subroutine read_filter_text(request, name, value, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    if (allocated(error)) return
    if (has_filter(request, name)) value = request%query%get(name)
  end subroutine read_filter_text

  subroutine read_filter_int64(request, name, value, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    integer(int64) :: number
    logical :: ok

    if (allocated(error)) return
    if (.not. has_filter(request, name)) return
    call parse_integer(request%query%get(name), number, ok)
    if (ok) then
      value = number
    else
      call bad_query(name, 'un entero', error)
    end if
  end subroutine read_filter_int64

  subroutine read_filter_int(request, name, value, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name
    integer, allocatable, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    integer(int64), allocatable :: wide

    call read_filter_int64(request, name, wide, error)
    if (.not. allocated(wide)) return
    if (fits(wide)) then
      value = int(wide)
    else
      call bad_query(name, 'un entero de 32 bits', error)
    end if
  end subroutine read_filter_int

  subroutine read_filter_real(request, name, value, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    real(real64) :: number
    logical :: ok

    if (allocated(error)) return
    if (.not. has_filter(request, name)) return
    call parse_real(request%query%get(name), number, ok)
    if (ok) then
      value = number
    else
      call bad_query(name, 'un número', error)
    end if
  end subroutine read_filter_real

  subroutine read_filter_logical(request, name, value, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name
    logical, allocatable, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error

    if (allocated(error)) return
    if (.not. has_filter(request, name)) return
    select case (request%query%get(name))
    case ('true'); value = .true.
    case ('false'); value = .false.
    case default; call bad_query(name, 'true o false', error)
    end select
  end subroutine read_filter_logical

  !> `?limit=` y `?offset=`. Pedir más de `max_size` es un error: recortarlo en silencio haría creer al
  !> cliente que ya no quedan filas.
  subroutine read_page(request, default_size, max_size, limit, offset, error)
    type(request_t), intent(in) :: request
    integer, intent(in) :: default_size, max_size
    integer, intent(out) :: limit, offset
    type(error_t), allocatable, intent(inout) :: error
    integer, allocatable :: requested

    limit = default_size
    offset = 0
    call read_filter_int(request, 'limit', requested, error)
    if (allocated(requested)) then
      limit = requested
      if (limit < 1 .or. limit > max_size) then
        limit = default_size
        call bad_query('limit', 'un entero entre 1 y '//to_text(max_size), error)
      end if
    end if
    call read_filter_int(request, 'offset', requested, error)
    if (allocated(requested)) then
      if (requested < 0) then
        call bad_query('offset', 'un entero desde 0', error)
      else
        offset = requested
      end if
    end if
  end subroutine read_page

  subroutine read_key_text(request, key, error)
    type(request_t), intent(in) :: request
    character(len=:), allocatable, intent(out) :: key
    type(error_t), allocatable, intent(inout) :: error
    key = request%param('id')
    if (allocated(error)) return
    ! La única clave de texto que se genera es uuid; con otra forma, PostgreSQL daría un error.
    if (.not. is_uuid(key)) call not_found(error)
  end subroutine read_key_text

  !> Solo la forma canónica, 8-4-4-4-12 dígitos hexadecimales.
  pure logical function is_uuid(text)
    character(len=*), intent(in) :: text
    integer :: i
    is_uuid = len(text) == 36
    do i = 1, len(text)
      if (.not. is_uuid) return
      select case (i)
      case (9, 14, 19, 24); is_uuid = text(i:i) == '-'
      case default; is_uuid = index(DIGITS//'abcdefABCDEF', text(i:i)) > 0
      end select
    end do
  end function is_uuid

  subroutine read_key_int64(request, key, error)
    type(request_t), intent(in) :: request
    integer(int64), intent(out) :: key
    type(error_t), allocatable, intent(inout) :: error
    logical :: ok
    key = 0
    if (allocated(error)) return
    call parse_integer(request%param('id'), key, ok)
    if (.not. ok) call not_found(error)
  end subroutine read_key_int64

  subroutine read_key_int(request, key, error)
    type(request_t), intent(in) :: request
    integer, intent(out) :: key
    type(error_t), allocatable, intent(inout) :: error
    integer(int64) :: wide
    key = 0
    call read_key_int64(request, wide, error)
    if (allocated(error)) return
    if (fits(wide)) then
      key = int(wide)
    else
      call not_found(error)
    end if
  end subroutine read_key_int

  pure logical function fits(wide)
    integer(int64), intent(in) :: wide
    fits = wide >= -int(huge(0), int64) - 1_int64 .and. wide <= int(huge(0), int64)
  end function fits

  !> Dígitos con signo menos opcional: `read` aceptaría "1 2" o "3*4".
  subroutine parse_integer(text, number, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(out) :: number
    logical, intent(out) :: ok
    integer :: status, first

    number = 0
    first = 1
    if (len(text) > 1) then
      if (text(1:1) == '-') first = 2
    end if
    ok = len(text) > 0
    if (ok) ok = verify(text(first:), DIGITS) == 0
    if (.not. ok) return
    read (text, *, iostat=status) number
    ok = status == 0
  end subroutine parse_integer

  subroutine parse_real(text, number, ok)
    character(len=*), intent(in) :: text
    real(real64), intent(out) :: number
    logical, intent(out) :: ok
    integer :: status
    number = 0
    ! `read` acepta formas como "2*3" o "1,2": antes se exige un solo número.
    ok = scan(text, DIGITS) > 0 .and. verify(text, DIGITS//'+-.eE') == 0
    if (.not. ok) return
    read (text, *, iostat=status) number
    ok = status == 0
    if (ok) ok = ieee_is_finite(number)
  end subroutine parse_real

  subroutine bad_query(name, expected, error)
    character(len=*), intent(in) :: name, expected
    type(error_t), allocatable, intent(inout) :: error
    call fail(error, 'entity.invalid_query', 'El parámetro "'//name//'" debe ser '//expected)
  end subroutine bad_query

  subroutine not_found(error)
    type(error_t), allocatable, intent(inout) :: error
    call fail(error, 'entity.not_found', 'El recurso no existe')
  end subroutine not_found

  !> Patrón de "contiene" para `ilike`: los comodines que escriba el usuario se buscan tal cual.
  pure function like_pattern(text) result(pattern)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: pattern
    integer :: i
    pattern = '%'
    do i = 1, len(text)
      if (index('%_\', text(i:i)) > 0) pattern = pattern//'\'
      pattern = pattern//text(i:i)
    end do
    pattern = pattern//'%'
  end function like_pattern

  ! ---- Filas ----

  subroutine load_text(result, row, name, value)
    type(result_t), intent(in) :: result
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: value
    if (.not. result%is_null(row, name)) value = result%as_text(row, name)
  end subroutine load_text

  !> De "2026-12-30 13:09:00-03" a RFC 3339, "2026-12-30T13:09:00-03:00". Sin zona, queda sin zona.
  subroutine load_timestamp(result, row, name, value)
    type(result_t), intent(in) :: result
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: value
    integer :: sign_at

    if (result%is_null(row, name)) return
    value = result%as_text(row, name)
    if (len(value) < 19) return  ! infinity
    if (value(11:11) /= ' ') return
    value(11:11) = 'T'
    sign_at = scan(value, '+-', back=.true.)
    if (sign_at > 11 .and. len(value) - sign_at == 2) value = value//':00'
  end subroutine load_timestamp

  subroutine load_int(result, row, name, value)
    type(result_t), intent(in) :: result
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    integer, allocatable, intent(out) :: value
    if (.not. result%is_null(row, name)) value = result%as_int(row, name)
  end subroutine load_int

  subroutine load_int64(result, row, name, value)
    type(result_t), intent(in) :: result
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(out) :: value
    if (.not. result%is_null(row, name)) value = result%as_int64(row, name)
  end subroutine load_int64

  subroutine load_real(result, row, name, value)
    type(result_t), intent(in) :: result
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(out) :: value
    if (.not. result%is_null(row, name)) value = result%as_real(row, name)
  end subroutine load_real

  subroutine load_logical(result, row, name, value)
    type(result_t), intent(in) :: result
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    logical, allocatable, intent(out) :: value
    if (.not. result%is_null(row, name)) value = result%as_logical(row, name)
  end subroutine load_logical

  subroutine set_text(changes, column, value)
    type(changes_t), intent(inout) :: changes
    type(column_t), intent(in) :: column
    character(len=:), allocatable, intent(in) :: value
    if (allocated(value)) then
      call changes%set(column, value)
    else
      call changes%set_null(column)
    end if
  end subroutine set_text

  subroutine set_int(changes, column, value)
    type(changes_t), intent(inout) :: changes
    type(column_t), intent(in) :: column
    integer, allocatable, intent(in) :: value
    if (allocated(value)) then
      call changes%set(column, value)
    else
      call changes%set_null(column)
    end if
  end subroutine set_int

  subroutine set_int64(changes, column, value)
    type(changes_t), intent(inout) :: changes
    type(column_t), intent(in) :: column
    integer(int64), allocatable, intent(in) :: value
    if (allocated(value)) then
      call changes%set(column, value)
    else
      call changes%set_null(column)
    end if
  end subroutine set_int64

  subroutine set_real(changes, column, value)
    type(changes_t), intent(inout) :: changes
    type(column_t), intent(in) :: column
    real(real64), allocatable, intent(in) :: value
    if (allocated(value)) then
      call changes%set(column, value)
    else
      call changes%set_null(column)
    end if
  end subroutine set_real

  subroutine set_logical(changes, column, value)
    type(changes_t), intent(inout) :: changes
    type(column_t), intent(in) :: column
    logical, allocatable, intent(in) :: value
    if (allocated(value)) then
      call changes%set(column, value)
    else
      call changes%set_null(column)
    end if
  end subroutine set_logical

  ! ---- Salida JSON ----

  subroutine add_member(members, name, literal)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name, literal
    if (len(members) > 0) members = members//','
    members = members//json_string(name)//':'//literal
  end subroutine add_member

  subroutine add_text(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(in) :: value
    if (allocated(value)) then
      call add_member(members, name, json_string(value))
    else
      call add_member(members, name, 'null')
    end if
  end subroutine add_text

  subroutine add_int64(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(in) :: value
    character(len=20) :: buffer
    buffer = 'null'
    if (allocated(value)) write (buffer, '(i0)') value
    call add_member(members, name, trim(buffer))
  end subroutine add_int64

  subroutine add_int(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    integer, allocatable, intent(in) :: value
    if (allocated(value)) then
      call add_member(members, name, to_text(value))
    else
      call add_member(members, name, 'null')
    end if
  end subroutine add_int

  !> JSON no tiene NaN ni infinito: van null.
  subroutine add_real(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(in) :: value
    character(len=:), allocatable :: literal
    literal = ''
    if (allocated(value)) literal = real_text(value)
    if (len(literal) == 0) literal = 'null'
    call add_member(members, name, literal)
  end subroutine add_real

  subroutine add_logical(members, name, value)
    character(len=:), allocatable, intent(inout) :: members
    character(len=*), intent(in) :: name
    logical, allocatable, intent(in) :: value
    character(len=5) :: literal
    literal = 'null'
    if (allocated(value)) literal = merge('true ', 'false', value)
    call add_member(members, name, trim(literal))
  end subroutine add_logical

  ! ---- Errores ----

  !> Traduce un error a su estado y a lo que se le puede decir al cliente. Los de la base van al log y al
  !> cliente solo le llega una frase neutra; los de reglas propias (cualquier otro código) son 422 con su
  !> mensaje.
  subroutine error_response(request, error, status, message)
    type(request_t), intent(in) :: request
    type(error_t), intent(in) :: error
    integer, intent(out) :: status
    character(len=:), allocatable, intent(out) :: message

    status = 422
    message = error%message
    select case (error%code)
    case ('entity.not_found'); status = 404
    case ('entity.invalid_query', 'json.invalid', 'json.too_deep'); status = 400
    case ('entity.forbidden'); status = 403
    case ('json.content_type'); status = 415
    case ('auth.invalid_credentials'); status = 401
    case ('auth.throttled'); status = 429
    case ('auth.email_taken'); status = 409
    case ('db.unique_violation')
      status = 409
      message = 'Ya existe un registro con esos datos'
    case ('db.foreign_key_violation')
      status = 409
      message = 'El registro referido no existe, o este registro está en uso'
    case ('db.not_null_violation', 'db.check_violation', 'db.invalid_value', 'db.invalid_parameter')
      message = 'Algún valor no es válido'
    case ('db.unavailable', 'db.timeout', 'db.not_configured', 'db.serialization_failure', 'db.deadlock')
      call log_error('request '//request%id//' '//error%code//': '//error%message)
      status = 503
      message = 'No se pudo completar la operación; inténtalo de nuevo'
    case default
      if (index(error%code, 'db.') /= 1) return
      call log_error('request '//request%id//' '//error%code//': '//error%message)
      status = 500
      message = 'Error interno'
    end select
  end subroutine error_response

  subroutine respond_error(request, response, error)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), intent(in) :: error
    character(len=:), allocatable :: message
    integer :: status
    call error_response(request, error, status, message)
    call response%problem(status, message)
  end subroutine respond_error

end module tendroforge_entity
