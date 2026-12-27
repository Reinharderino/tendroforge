!> Lectura de JSON (RFC 8259) pensada para entrada hostil.
!>
!>     call json_parse(request%body, doc, error)            ! o request%read_json(doc, error)
!>     call doc%get_text('/cliente/nombre', nombre, error)  ! JSON Pointer, RFC 6901
!>
!> Estricto: rechaza comas finales, comentarios, NaN, ceros a la izquierda, contenido tras el
!> documento, UTF-8 inválido, surrogates sueltos, el carácter nulo y las claves duplicadas. Esto último
!> importa: con {"rol":"user","rol":"admin"} cada parser elige una y esa diferencia se puede explotar.
!> La profundidad está limitada (MAX_DEPTH) y la detección de duplicados ordena las claves en vez de
!> compararlas todas contra todas, para que un objeto enorme no cueste tiempo cuadrático.
!>
!> El árbol vive en arreglos de enteros y un solo texto con las cadenas ya decodificadas: nada de
!> arreglos de tipos con componentes allocatable, con los que gfortran pierde memoria.
module tendroforge_json
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_error, only: error_t, fail
  use tendroforge_text, only: is_valid_utf8, to_text
  implicit none
  private
  public :: json_t, json_parse, MAX_DEPTH

  integer, parameter :: MAX_DEPTH = 64
  integer, parameter :: INITIAL_NODES = 64
  integer, parameter :: KIND_NULL = 1, KIND_FALSE = 2, KIND_TRUE = 3, KIND_NUMBER = 4, KIND_STRING = 5, &
                        KIND_ARRAY = 6, KIND_OBJECT = 7
  character(len=*), parameter :: HEX_DIGITS = '0123456789abcdefABCDEF'

  type :: json_t
    private
    integer, allocatable :: kinds(:), first_child(:), next_sibling(:), children(:)
    integer, allocatable :: key_start(:), key_length(:), value_start(:), value_length(:)
    character(len=:), allocatable :: pool  !< claves, cadenas decodificadas y números tal como llegaron
    integer :: nodes = 0
    integer :: pool_used = 0
  contains
    procedure :: has
    procedure :: is_null
    procedure :: count => child_count
    procedure :: type_of
    procedure :: get_text
    procedure :: get_int
    procedure :: get_int64
    procedure :: get_real
    procedure :: get_logical
    procedure, private :: find
    procedure, private :: add_node
    procedure, private :: key_of
    procedure, private :: value_of
  end type json_t

contains

  ! ---- Lectura ----

  !> `error` vuelve con `json.invalid` o `json.too_deep` y la posición del problema.
  subroutine json_parse(text, doc, error)
    character(len=*), intent(in) :: text
    type(json_t), intent(out) :: doc
    type(error_t), allocatable, intent(out) :: error
    integer :: position, root

    allocate (doc%kinds(INITIAL_NODES), doc%first_child(INITIAL_NODES), doc%next_sibling(INITIAL_NODES), &
              doc%children(INITIAL_NODES), doc%key_start(INITIAL_NODES), doc%key_length(INITIAL_NODES), &
              doc%value_start(INITIAL_NODES), doc%value_length(INITIAL_NODES))
    ! Decodificado nunca ocupa más que el original: cada escape se acorta o queda igual.
    allocate (character(len=max(len(text), 1)) :: doc%pool)
    if (.not. is_valid_utf8(text)) then
      call fail(error, 'json.invalid', 'El JSON no es UTF-8 válido')
      return
    end if
    position = 1
    call parse_value(text, position, doc, 0, root, error)
    if (allocated(error)) return
    call skip_whitespace(text, position)
    if (position <= len(text)) call invalid(error, position, 'hay contenido después del documento')
  end subroutine json_parse

  recursive subroutine parse_value(text, position, doc, depth, node, error)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    type(json_t), intent(inout) :: doc
    integer, intent(in) :: depth
    integer, intent(out) :: node
    type(error_t), allocatable, intent(out) :: error
    integer :: start, length

    node = 0
    call skip_whitespace(text, position)
    if (position > len(text)) then
      call invalid(error, position, 'se esperaba un valor')
      return
    end if
    select case (text(position:position))
    case ('{', '[')
      if (depth + 1 > MAX_DEPTH) then
        call fail(error, 'json.too_deep', 'El JSON anida más de '//to_text(MAX_DEPTH)//' niveles')
        return
      end if
      if (text(position:position) == '{') then
        call parse_object(text, position, doc, depth + 1, node, error)
      else
        call parse_array(text, position, doc, depth + 1, node, error)
      end if
    case ('"')
      call parse_string(text, position, doc, start, length, error)
      if (allocated(error)) return
      node = doc%add_node(KIND_STRING)
      doc%value_start(node) = start
      doc%value_length(node) = length
    case ('-', '0':'9')
      call parse_number(text, position, doc, node, error)
    case ('t')
      call parse_literal(text, position, 'true', KIND_TRUE, doc, node, error)
    case ('f')
      call parse_literal(text, position, 'false', KIND_FALSE, doc, node, error)
    case ('n')
      call parse_literal(text, position, 'null', KIND_NULL, doc, node, error)
    case default
      call invalid(error, position, 'se esperaba un valor')
    end select
  end subroutine parse_value

  recursive subroutine parse_array(text, position, doc, depth, node, error)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    type(json_t), intent(inout) :: doc
    integer, intent(in) :: depth
    integer, intent(out) :: node
    type(error_t), allocatable, intent(out) :: error
    integer :: child, last

    node = doc%add_node(KIND_ARRAY)
    last = 0
    position = position + 1
    call skip_whitespace(text, position)
    if (position <= len(text)) then
      if (text(position:position) == ']') then
        position = position + 1
        return
      end if
    end if
    do
      call parse_value(text, position, doc, depth, child, error)
      if (allocated(error)) return
      call attach(doc, node, last, child)
      call skip_whitespace(text, position)
      if (position > len(text)) exit
      if (text(position:position) == ']') then
        position = position + 1
        return
      end if
      if (text(position:position) /= ',') exit
      position = position + 1
    end do
    call invalid(error, position, 'se esperaba "," o "]"')
  end subroutine parse_array

  recursive subroutine parse_object(text, position, doc, depth, node, error)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    type(json_t), intent(inout) :: doc
    integer, intent(in) :: depth
    integer, intent(out) :: node
    type(error_t), allocatable, intent(out) :: error
    integer :: child, last, key_start, key_length

    node = doc%add_node(KIND_OBJECT)
    last = 0
    position = position + 1
    call skip_whitespace(text, position)
    if (position <= len(text)) then
      if (text(position:position) == '}') then
        position = position + 1
        return
      end if
    end if
    do
      call skip_whitespace(text, position)
      if (position > len(text)) exit
      if (text(position:position) /= '"') then
        call invalid(error, position, 'se esperaba una clave entre comillas')
        return
      end if
      call parse_string(text, position, doc, key_start, key_length, error)
      if (allocated(error)) return
      call skip_whitespace(text, position)
      if (position > len(text)) exit
      if (text(position:position) /= ':') then
        call invalid(error, position, 'se esperaba ":"')
        return
      end if
      position = position + 1
      call parse_value(text, position, doc, depth, child, error)
      if (allocated(error)) return
      doc%key_start(child) = key_start
      doc%key_length(child) = key_length
      call attach(doc, node, last, child)
      call skip_whitespace(text, position)
      if (position > len(text)) exit
      if (text(position:position) == '}') then
        position = position + 1
        call reject_duplicate_keys(doc, node, error)
        return
      end if
      if (text(position:position) /= ',') exit
      position = position + 1
    end do
    call invalid(error, position, 'se esperaba "," o "}"')
  end subroutine parse_object

  subroutine attach(doc, parent, last, child)
    type(json_t), intent(inout) :: doc
    integer, intent(in) :: parent, child
    integer, intent(inout) :: last
    if (last == 0) then
      doc%first_child(parent) = child
    else
      doc%next_sibling(last) = child
    end if
    last = child
    doc%children(parent) = doc%children(parent) + 1
  end subroutine attach

  !> Deja la cadena decodificada en el pool. `position` llega en la comilla de apertura.
  subroutine parse_string(text, position, doc, start, length, error)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    type(json_t), intent(inout) :: doc
    integer, intent(out) :: start, length
    type(error_t), allocatable, intent(out) :: error
    integer :: code, low

    start = doc%pool_used + 1
    length = 0
    position = position + 1
    do while (position <= len(text))
      select case (text(position:position))
      case ('"')
        position = position + 1
        length = doc%pool_used - start + 1
        return
      case ('\')
        if (position + 1 > len(text)) exit
        position = position + 1
        select case (text(position:position))
        case ('"', '\', '/'); call put(doc, text(position:position))
        case ('b'); call put(doc, achar(8))
        case ('f'); call put(doc, achar(12))
        case ('n'); call put(doc, achar(10))
        case ('r'); call put(doc, achar(13))
        case ('t'); call put(doc, achar(9))
        case ('u')
          code = hex4(text, position + 1)
          position = position + 4
          if (code >= int(z'DC00') .and. code <= int(z'DFFF')) code = -1  ! surrogate bajo sin alto
          if (code >= int(z'D800') .and. code <= int(z'DBFF')) then
            low = -1
            if (position + 2 <= len(text)) then
              if (text(position + 1:position + 2) == '\u') low = hex4(text, position + 3)
            end if
            if (low >= int(z'DC00') .and. low <= int(z'DFFF')) then
              code = 65536 + (code - int(z'D800'))*1024 + (low - int(z'DC00'))
              position = position + 6
            else
              code = -1
            end if
          end if
          if (code <= 0) then
            call invalid(error, position, 'escape \u inválido, surrogate sin pareja o carácter nulo')
            return
          end if
          call put_utf8(doc, code)
        case default
          call invalid(error, position, 'escape desconocido')
          return
        end select
        position = position + 1
      case default
        if (iachar(text(position:position)) < 32) then
          call invalid(error, position, 'carácter de control sin escapar dentro de un texto')
          return
        end if
        call put(doc, text(position:position))
        position = position + 1
      end select
    end do
    call invalid(error, position, 'texto sin cerrar')
  end subroutine parse_string

  !> Valor de cuatro dígitos hexadecimales desde `position`, o -1.
  integer function hex4(text, position)
    character(len=*), intent(in) :: text
    integer, intent(in) :: position
    integer :: i, digit

    hex4 = -1
    if (position + 3 > len(text)) return
    if (verify(text(position:position + 3), HEX_DIGITS) /= 0) return
    hex4 = 0
    do i = position, position + 3
      digit = index('0123456789abcdef', achar(ior(iachar(text(i:i)), 32))) - 1
      hex4 = 16*hex4 + digit
    end do
  end function hex4

  subroutine put(doc, piece)
    type(json_t), intent(inout) :: doc
    character(len=*), intent(in) :: piece
    doc%pool(doc%pool_used + 1:doc%pool_used + len(piece)) = piece
    doc%pool_used = doc%pool_used + len(piece)
  end subroutine put

  subroutine put_utf8(doc, code)
    type(json_t), intent(inout) :: doc
    integer, intent(in) :: code
    if (code < 128) then
      call put(doc, achar(code))
    else if (code < 2048) then
      call put(doc, char(192 + code/64)//char(128 + iand(code, 63)))
    else if (code < 65536) then
      call put(doc, char(224 + code/4096)//char(128 + iand(code/64, 63))//char(128 + iand(code, 63)))
    else
      call put(doc, char(240 + code/262144)//char(128 + iand(code/4096, 63))// &
               char(128 + iand(code/64, 63))//char(128 + iand(code, 63)))
    end if
  end subroutine put_utf8

  !> -?(0|[1-9][0-9]*)(.[0-9]+)?([eE][+-]?[0-9]+)?, guardado tal como llegó.
  subroutine parse_number(text, position, doc, node, error)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    type(json_t), intent(inout) :: doc
    integer, intent(out) :: node
    type(error_t), allocatable, intent(out) :: error
    integer :: start

    node = 0
    start = position
    if (text(position:position) == '-') position = position + 1
    if (.not. is_digit(text, position)) then
      call invalid(error, position, 'número inválido')
      return
    end if
    if (text(position:position) == '0') then
      position = position + 1
      if (is_digit(text, position)) then
        call invalid(error, position, 'un número no puede empezar con 0')
        return
      end if
    else
      do while (is_digit(text, position))
        position = position + 1
      end do
    end if
    if (position <= len(text)) then
      if (text(position:position) == '.') then
        position = position + 1
        if (.not. is_digit(text, position)) then
          call invalid(error, position, 'faltan dígitos después del punto')
          return
        end if
        do while (is_digit(text, position))
          position = position + 1
        end do
      end if
    end if
    if (position <= len(text)) then
      if (text(position:position) == 'e' .or. text(position:position) == 'E') then
        position = position + 1
        if (position <= len(text)) then
          if (text(position:position) == '+' .or. text(position:position) == '-') position = position + 1
        end if
        if (.not. is_digit(text, position)) then
          call invalid(error, position, 'faltan dígitos en el exponente')
          return
        end if
        do while (is_digit(text, position))
          position = position + 1
        end do
      end if
    end if
    node = doc%add_node(KIND_NUMBER)
    doc%value_start(node) = doc%pool_used + 1
    doc%value_length(node) = position - start
    call put(doc, text(start:position - 1))
  end subroutine parse_number

  logical function is_digit(text, position)
    character(len=*), intent(in) :: text
    integer, intent(in) :: position
    is_digit = position <= len(text)
    if (is_digit) is_digit = index('0123456789', text(position:position)) > 0
  end function is_digit

  subroutine parse_literal(text, position, word, kind, doc, node, error)
    character(len=*), intent(in) :: text, word
    integer, intent(inout) :: position
    integer, intent(in) :: kind
    type(json_t), intent(inout) :: doc
    integer, intent(out) :: node
    type(error_t), allocatable, intent(out) :: error

    node = 0
    if (position + len(word) - 1 > len(text)) then
      call invalid(error, position, 'se esperaba '//word)
      return
    end if
    if (text(position:position + len(word) - 1) /= word) then
      call invalid(error, position, 'se esperaba '//word)
      return
    end if
    position = position + len(word)
    node = doc%add_node(kind)
  end subroutine parse_literal

  subroutine skip_whitespace(text, position)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    do while (position <= len(text))
      select case (text(position:position))
      case (' ', achar(9), achar(10), achar(13)); position = position + 1
      case default; return
      end select
    end do
  end subroutine skip_whitespace

  subroutine invalid(error, position, reason)
    type(error_t), allocatable, intent(out) :: error
    integer, intent(in) :: position
    character(len=*), intent(in) :: reason
    call fail(error, 'json.invalid', 'JSON inválido en la posición '//to_text(position)//': '//reason)
  end subroutine invalid

  integer function add_node(self, kind) result(node)
    class(json_t), intent(inout) :: self
    integer, intent(in) :: kind

    if (self%nodes == size(self%kinds)) then
      call grow(self%kinds)
      call grow(self%first_child)
      call grow(self%next_sibling)
      call grow(self%children)
      call grow(self%key_start)
      call grow(self%key_length)
      call grow(self%value_start)
      call grow(self%value_length)
    end if
    self%nodes = self%nodes + 1
    node = self%nodes
    self%kinds(node) = kind
    self%first_child(node) = 0
    self%next_sibling(node) = 0
    self%children(node) = 0
    self%key_start(node) = 1
    self%key_length(node) = 0
    self%value_start(node) = 1
    self%value_length(node) = 0
  end function add_node

  subroutine grow(values)
    integer, allocatable, intent(inout) :: values(:)
    integer, allocatable :: wider(:)
    allocate (wider(2*size(values)))
    wider(:size(values)) = values
    call move_alloc(wider, values)
  end subroutine grow

  ! ---- Claves duplicadas ----

  !> Ordena las claves del objeto (merge sort, n log n) y compara vecinas.
  subroutine reject_duplicate_keys(doc, object, error)
    type(json_t), intent(in) :: doc
    integer, intent(in) :: object
    type(error_t), allocatable, intent(out) :: error
    integer, allocatable :: order(:), scratch(:)
    integer :: i, child, width, left, middle, right

    if (doc%children(object) < 2) return
    allocate (order(doc%children(object)), scratch(doc%children(object)))
    child = doc%first_child(object)
    do i = 1, size(order)
      order(i) = child
      child = doc%next_sibling(child)
    end do
    width = 1
    do while (width < size(order))
      left = 1
      do while (left <= size(order))
        middle = min(left + width - 1, size(order))
        right = min(left + 2*width - 1, size(order))
        call merge_runs(doc, order, scratch, left, middle, right)
        left = left + 2*width
      end do
      width = 2*width
    end do
    do i = 2, size(order)
      if (compare_keys(doc, order(i - 1), order(i)) == 0) then
        call fail(error, 'json.invalid', 'JSON inválido: la clave "'//doc%key_of(order(i))//'" está repetida')
        return
      end if
    end do
  end subroutine reject_duplicate_keys

  subroutine merge_runs(doc, order, scratch, left, middle, right)
    type(json_t), intent(in) :: doc
    integer, intent(inout) :: order(:), scratch(:)
    integer, intent(in) :: left, middle, right
    integer :: i, j, k

    if (middle >= right) return
    i = left
    j = middle + 1
    do k = left, right
      if (j > right) then
        scratch(k) = order(i)
        i = i + 1
      else if (i > middle) then
        scratch(k) = order(j)
        j = j + 1
      else if (compare_keys(doc, order(i), order(j)) <= 0) then
        scratch(k) = order(i)
        i = i + 1
      else
        scratch(k) = order(j)
        j = j + 1
      end if
    end do
    order(left:right) = scratch(left:right)
  end subroutine merge_runs

  !> Orden byte a byte. No se usa `<` de Fortran: rellena con espacios, y "a" y "a " serían iguales.
  integer function compare_keys(doc, a, b)
    type(json_t), intent(in) :: doc
    integer, intent(in) :: a, b
    integer :: i, ca, cb

    do i = 0, min(doc%key_length(a), doc%key_length(b)) - 1
      ca = iachar(doc%pool(doc%key_start(a) + i:doc%key_start(a) + i))
      cb = iachar(doc%pool(doc%key_start(b) + i:doc%key_start(b) + i))
      if (ca /= cb) then
        compare_keys = sign(1, ca - cb)
        return
      end if
    end do
    compare_keys = doc%key_length(a) - doc%key_length(b)
    if (compare_keys /= 0) compare_keys = sign(1, compare_keys)
  end function compare_keys

  ! ---- Acceso con JSON Pointer ----

  function key_of(self, node) result(key)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=:), allocatable :: key
    key = self%pool(self%key_start(node):self%key_start(node) + self%key_length(node) - 1)
  end function key_of

  function value_of(self, node) result(value)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=:), allocatable :: value
    value = self%pool(self%value_start(node):self%value_start(node) + self%value_length(node) - 1)
  end function value_of

  !> Nodo al que apunta `pointer` ("" es la raíz, "/a/0/b" baja por claves e índices), o 0.
  integer function find(self, pointer) result(node)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    character(len=:), allocatable :: segment
    integer :: start, finish, index_wanted, i, status

    node = 0
    if (self%nodes == 0) return
    node = 1
    if (len(pointer) == 0) return
    if (pointer(1:1) /= '/') then
      node = 0
      return
    end if
    start = 2
    do
      finish = index(pointer(start:), '/')
      if (finish == 0) then
        finish = len(pointer) + 1
      else
        finish = start + finish - 1
      end if
      segment = unescape(pointer(start:finish - 1))
      select case (self%kinds(node))
      case (KIND_OBJECT)
        i = self%first_child(node)
        node = 0
        do while (i /= 0)
          if (self%key_length(i) == len(segment)) then
            if (self%key_of(i) == segment) then
              node = i
              exit
            end if
          end if
          i = self%next_sibling(i)
        end do
      case (KIND_ARRAY)
        ! Índice decimal sin ceros a la izquierda, como pide el RFC.
        status = 1
        if (len(segment) > 0 .and. len(segment) <= 9 .and. verify(segment, '0123456789') == 0) then
          if (segment(1:1) /= '0' .or. len(segment) == 1) read (segment, *, iostat=status) index_wanted
        end if
        i = self%first_child(node)
        node = 0
        if (status /= 0) return
        do while (i /= 0 .and. index_wanted > 0)
          i = self%next_sibling(i)
          index_wanted = index_wanted - 1
        end do
        node = i
      case default
        node = 0
      end select
      if (node == 0 .or. finish > len(pointer)) return
      start = finish + 1
    end do
  end function find

  !> "~1" es "/" y "~0" es "~", en ese orden (RFC 6901).
  pure function unescape(segment) result(text)
    character(len=*), intent(in) :: segment
    character(len=:), allocatable :: text
    integer :: i

    text = ''
    i = 1
    do while (i <= len(segment))
      if (segment(i:i) == '~' .and. i < len(segment)) then
        if (segment(i + 1:i + 1) == '1') then
          text = text//'/'
          i = i + 2
          cycle
        else if (segment(i + 1:i + 1) == '0') then
          text = text//'~'
          i = i + 2
          cycle
        end if
      end if
      text = text//segment(i:i)
      i = i + 1
    end do
  end function unescape

  logical function has(self, pointer)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    has = self%find(pointer) > 0
  end function has

  logical function is_null(self, pointer)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    integer :: node
    node = self%find(pointer)
    is_null = node > 0
    if (is_null) is_null = self%kinds(node) == KIND_NULL
  end function is_null

  !> Elementos de un arreglo o miembros de un objeto; 0 para cualquier otra cosa.
  integer function child_count(self, pointer)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    integer :: node
    node = self%find(pointer)
    child_count = 0
    if (node > 0) child_count = self%children(node)
  end function child_count

  !> "object", "array", "string", "number", "boolean", "null", o "" si no existe.
  function type_of(self, pointer) result(name)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    character(len=:), allocatable :: name
    integer :: node

    node = self%find(pointer)
    name = ''
    if (node == 0) return
    select case (self%kinds(node))
    case (KIND_OBJECT); name = 'object'
    case (KIND_ARRAY); name = 'array'
    case (KIND_STRING); name = 'string'
    case (KIND_NUMBER); name = 'number'
    case (KIND_TRUE, KIND_FALSE); name = 'boolean'
    case (KIND_NULL); name = 'null'
    end select
  end function type_of

  !> Nodo de `pointer` si es de `kind`; si no, `error` con json.missing o json.wrong_type.
  integer function expect(self, pointer, wanted, description, error) result(node)
    type(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer, description
    integer, intent(in) :: wanted(:)
    type(error_t), allocatable, intent(out) :: error

    node = self%find(pointer)
    if (node == 0) then
      call fail(error, 'json.missing', 'Falta el campo "'//pointer//'"')
    else if (all(self%kinds(node) /= wanted)) then
      call fail(error, 'json.wrong_type', 'El campo "'//pointer//'" debe ser '//description)
      node = 0
    end if
  end function expect

  subroutine get_text(self, pointer, value, error)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    character(len=:), allocatable, intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    integer :: node

    value = ''
    node = expect(self, pointer, [KIND_STRING], 'texto', error)
    if (node > 0) value = self%value_of(node)
  end subroutine get_text

  subroutine get_int64(self, pointer, value, error)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    integer(int64), intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: literal
    integer :: node, status

    value = 0
    node = expect(self, pointer, [KIND_NUMBER], 'un entero', error)
    if (node == 0) return
    literal = self%value_of(node)
    status = 1
    ! Sin punto ni exponente, y que quepa: un número no se trunca en silencio.
    if (verify(literal, '-0123456789') == 0) read (literal, *, iostat=status) value
    if (status /= 0) call fail(error, 'json.wrong_type', 'El campo "'//pointer//'" debe ser un entero')
  end subroutine get_int64

  subroutine get_int(self, pointer, value, error)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    integer, intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    integer(int64) :: wide

    value = 0
    call self%get_int64(pointer, wide, error)
    if (allocated(error)) return
    if (wide < -huge(value) - 1_int64 .or. wide > huge(value)) then
      call fail(error, 'json.wrong_type', 'El campo "'//pointer//'" debe ser un entero de 32 bits')
      return
    end if
    value = int(wide)
  end subroutine get_int

  subroutine get_real(self, pointer, value, error)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    real(real64), intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: literal
    integer :: node, status

    value = 0
    node = expect(self, pointer, [KIND_NUMBER], 'un número', error)
    if (node == 0) return
    literal = self%value_of(node)
    read (literal, *, iostat=status) value
    if (status /= 0) call fail(error, 'json.wrong_type', 'El campo "'//pointer//'" no cabe en un real64')
  end subroutine get_real

  subroutine get_logical(self, pointer, value, error)
    class(json_t), intent(in) :: self
    character(len=*), intent(in) :: pointer
    logical, intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    integer :: node

    value = .false.
    node = expect(self, pointer, [KIND_TRUE, KIND_FALSE], 'true o false', error)
    if (node > 0) value = self%kinds(node) == KIND_TRUE
  end subroutine get_logical

end module tendroforge_json
