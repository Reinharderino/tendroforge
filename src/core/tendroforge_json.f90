!> Lectura de JSON (RFC 8259) pensada para entrada hostil.
!>
!>     call json_parse(request%body, doc, error)            ! o request%read_json(doc, error)
!>     call doc%get_text('/cliente/nombre', nombre, error)  ! JSON Pointer, RFC 6901
!>
!> Para leer a un objeto y escribirlo de vuelta, los tipos `type, json` de un .f90f: `forge build` genera
!> su from_json y su write_json con las rutinas read_*, items_* y json_writer_t de aquí. Bajan por nodos
!> y no por punteros, para que leer un arreglo largo cueste lo que mide y no su cuadrado.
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
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use tendroforge_error, only: error_t, fail
  use tendroforge_fields, only: fields_t
  use tendroforge_text, only: is_valid_utf8, json_string, real_text, string_t, to_text
  implicit none
  private
  public :: json_t, json_parse, MAX_DEPTH
  public :: json_object_t, json_writer_t, to_json
  public :: json_value_t, json_new, json_member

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
    ! Para el código que genera `type, json`
    procedure :: expect_object
    procedure :: object_member
    procedure :: array_member
    procedure :: size => node_size
    procedure :: first => node_first
    procedure :: next => node_next
    procedure :: read_text
    procedure :: items_text
    procedure :: read_int
    procedure :: optional_int
    procedure :: items_int
    procedure :: read_int64
    procedure :: optional_int64
    procedure :: items_int64
    procedure :: read_real
    procedure :: optional_real
    procedure :: items_real
    procedure :: read_logical
    procedure :: optional_logical
    procedure :: items_logical
    procedure, private :: member
    procedure, private :: at
    procedure, private :: find
    procedure, private :: add_node
    procedure, private :: key_of
    procedure, private :: value_of
  end type json_t

  !> Texto JSON que crece al doble: escribir una lista larga no copia lo anterior con cada elemento.
  type :: json_writer_t
    private
    character(len=:), allocatable :: buffer
    integer :: used = 0
  contains
    procedure :: raw => writer_raw
    procedure :: separate => writer_separate
    procedure :: key => writer_key
    procedure :: member_text
    procedure :: member_int
    procedure :: member_int64
    procedure :: member_real
    procedure :: member_logical
    procedure :: member_null
    procedure :: items_text => write_items_text
    procedure :: items_int => write_items_int
    procedure :: items_int64 => write_items_int64
    procedure :: items_real => write_items_real
    procedure :: items_logical => write_items_logical
  end type json_writer_t

  !> Base de los tipos `type, json`.
  type, abstract :: json_object_t
  contains
    procedure(from_json_i), deferred :: from_json
    procedure(from_fields_i), deferred :: from_fields
    procedure(write_json_i), deferred :: write_json
  end type json_object_t

  !> Un objeto ya escrito: lo que devuelve json(campo=valor, ...). Solo sirve para escribir.
  type, extends(json_object_t) :: json_value_t
    private
    character(len=:), allocatable :: text
  contains
    procedure :: from_json => value_from_json
    procedure :: from_fields => value_from_fields
    procedure :: write_json => value_write_json
  end type json_value_t

  abstract interface
    !> `node` es el objeto dentro de `json`, y `path` su lugar, para los mensajes ("/items/0").
    recursive subroutine from_json_i(self, json, node, path, error)
      import :: json_object_t, json_t, error_t
      class(json_object_t), intent(inout) :: self
      type(json_t), intent(in) :: json
      integer, intent(in) :: node
      character(len=*), intent(in) :: path
      type(error_t), allocatable, intent(inout) :: error
    end subroutine from_json_i
    !> Desde una fila o un formulario. Solo los campos simples: los objetos y las listas no caben ahí.
    subroutine from_fields_i(self, fields, error)
      import :: json_object_t, fields_t, error_t
      class(json_object_t), intent(inout) :: self
      class(fields_t), intent(in) :: fields
      type(error_t), allocatable, intent(inout) :: error
    end subroutine from_fields_i
    recursive subroutine write_json_i(self, out)
      import :: json_object_t, json_writer_t
      class(json_object_t), intent(in) :: self
      type(json_writer_t), intent(inout) :: out
    end subroutine write_json_i
  end interface

  interface json_parse
    module procedure parse_tree, parse_object_type
  end interface json_parse

  !> El objeto, o la lista de objetos, como texto JSON.
  interface to_json
    module procedure object_to_json, list_to_json
  end interface to_json

contains

  ! ---- Lectura ----

  !> `error` vuelve con `json.invalid` o `json.too_deep` y la posición del problema.
  subroutine parse_tree(text, doc, error)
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
  end subroutine parse_tree

  !> Lee `text` a un objeto `type, json`. Si falla, su contenido queda a medias: no lo uses.
  subroutine parse_object_type(text, object, error)
    character(len=*), intent(in) :: text
    class(json_object_t), intent(inout) :: object
    type(error_t), allocatable, intent(out) :: error
    type(json_t) :: doc
    call parse_tree(text, doc, error)
    if (.not. allocated(error)) call object%from_json(doc, 1, '', error)
  end subroutine parse_object_type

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

  ! ---- Lectura por nodos, para `type, json` ----

  subroutine expect_object(self, node, path, error)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    if (allocated(error)) return
    if (self%kinds(node) /= KIND_OBJECT) call wrong_type(path, 'un objeto', error)
  end subroutine expect_object

  subroutine wrong_type(path, description, error)
    character(len=*), intent(in) :: path, description
    type(error_t), allocatable, intent(inout) :: error
    if (len(path) == 0) then
      call fail(error, 'json.wrong_type', 'Se esperaba '//description)
    else
      call fail(error, 'json.wrong_type', 'El campo "'//path//'" debe ser '//description)
    end if
  end subroutine wrong_type

  integer function member(self, node, name) result(found)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: name
    found = self%first_child(node)
    do while (found /= 0)
      if (self%key_length(found) == len(name)) then
        if (self%pool(self%key_start(found):self%key_start(found) + len(name) - 1) == name) return
      end if
      found = self%next_sibling(found)
    end do
  end function member

  !> Nodo del campo `name` si trae un valor de `wanted`. 0 si falta (con error si es `required`), o si es
  !> null y se admite (`nullable`).
  integer function at(self, node, path, name, wanted, description, error, required, nullable) result(found)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node, wanted(:)
    character(len=*), intent(in) :: path, name, description
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required, nullable

    found = 0
    if (allocated(error)) return
    found = self%member(node, name)
    if (found == 0) then
      if (required) call fail(error, 'json.missing', 'Falta el campo "'//path//'/'//name//'"')
      return
    end if
    if (any(self%kinds(found) == wanted)) return
    if (.not. (nullable .and. self%kinds(found) == KIND_NULL)) call wrong_type(path//'/'//name, description, error)
    found = 0
  end function at

  integer function object_member(self, node, path, name, error, required) result(found)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    found = self%at(node, path, name, [KIND_OBJECT], 'un objeto', error, required, .not. required)
  end function object_member

  integer function array_member(self, node, path, name, error, required) result(found)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    found = self%at(node, path, name, [KIND_ARRAY], 'una lista', error, required, .not. required)
  end function array_member

  pure integer function node_size(self, node)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    node_size = self%children(node)
  end function node_size

  pure integer function node_first(self, node)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    node_first = self%first_child(node)
  end function node_first

  pure integer function node_next(self, node)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    node_next = self%next_sibling(node)
  end function node_next

  !> Un entero sin punto ni exponente que quepa en `value`: no se trunca en silencio.
  logical function is_int64(self, node, value)
    type(json_t), intent(in) :: self
    integer, intent(in) :: node
    integer(int64), intent(out) :: value
    character(len=:), allocatable :: literal
    integer :: status
    value = 0
    is_int64 = self%kinds(node) == KIND_NUMBER
    if (.not. is_int64) return
    literal = self%value_of(node)
    is_int64 = verify(literal, '-0123456789') == 0
    if (.not. is_int64) return
    read (literal, *, iostat=status) value
    is_int64 = status == 0
  end function is_int64

  logical function is_int(self, node, value)
    type(json_t), intent(in) :: self
    integer, intent(in) :: node
    integer, intent(out) :: value
    integer(int64) :: wide
    value = 0
    is_int = is_int64(self, node, wide)
    if (is_int) is_int = wide >= -huge(value) - 1_int64 .and. wide <= huge(value)
    if (is_int) value = int(wide)
  end function is_int

  logical function is_real(self, node, value)
    type(json_t), intent(in) :: self
    integer, intent(in) :: node
    real(real64), intent(out) :: value
    character(len=:), allocatable :: literal
    integer :: status
    value = 0
    is_real = self%kinds(node) == KIND_NUMBER
    if (.not. is_real) return
    literal = self%value_of(node)
    read (literal, *, iostat=status) value
    is_real = status == 0
    if (is_real) is_real = abs(value) <= huge(value)
  end function is_real

  logical function is_logical(self, node, value)
    type(json_t), intent(in) :: self
    integer, intent(in) :: node
    logical, intent(out) :: value
    is_logical = self%kinds(node) == KIND_TRUE .or. self%kinds(node) == KIND_FALSE
    value = self%kinds(node) == KIND_TRUE
  end function is_logical

  subroutine read_text(self, node, path, name, value, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    character(len=:), allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: found
    if (allocated(value)) deallocate (value)
    found = self%at(node, path, name, [KIND_STRING], 'texto', error, required, .not. required)
    if (found > 0) value = self%value_of(found)
  end subroutine read_text

  subroutine items_text(self, node, path, name, values, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    type(string_t), allocatable, intent(inout) :: values(:)
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: found, i
    if (allocated(values)) deallocate (values)
    found = self%array_member(node, path, name, error, required)
    if (found == 0) return
    allocate (values(self%children(found)))
    found = self%first_child(found)
    do i = 1, size(values)
      if (self%kinds(found) /= KIND_STRING) then
        call wrong_type(path//'/'//name//'/'//to_text(i - 1), 'texto', error)
        return
      end if
      values(i)%text = self%value_of(found)
      found = self%next_sibling(found)
    end do
  end subroutine items_text

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_int(self, node, path, name, value, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    integer, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: item
    integer :: found
    found = self%at(node, path, name, [KIND_NUMBER], 'un entero de 32 bits', error, required, .false.)
    if (found == 0) return
    if (is_int(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'un entero de 32 bits', error)
    end if
  end subroutine read_int

  subroutine optional_int(self, node, path, name, value, error)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    integer, allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    integer :: item
    integer :: found
    if (allocated(value)) deallocate (value)
    found = self%at(node, path, name, [KIND_NUMBER], 'un entero de 32 bits', error, .false., .true.)
    if (found == 0) return
    if (is_int(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'un entero de 32 bits', error)
    end if
  end subroutine optional_int

  subroutine items_int(self, node, path, name, values, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    integer, allocatable, intent(inout) :: values(:)
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: found, i
    if (allocated(values)) deallocate (values)
    found = self%array_member(node, path, name, error, required)
    if (found == 0) return
    allocate (values(self%children(found)))
    found = self%first_child(found)
    do i = 1, size(values)
      if (.not. is_int(self, found, values(i))) then
        call wrong_type(path//'/'//name//'/'//to_text(i - 1), 'un entero de 32 bits', error)
        return
      end if
      found = self%next_sibling(found)
    end do
  end subroutine items_int

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_int64(self, node, path, name, value, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    integer(int64), intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer(int64) :: item
    integer :: found
    found = self%at(node, path, name, [KIND_NUMBER], 'un entero', error, required, .false.)
    if (found == 0) return
    if (is_int64(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'un entero', error)
    end if
  end subroutine read_int64

  subroutine optional_int64(self, node, path, name, value, error)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    integer(int64), allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    integer(int64) :: item
    integer :: found
    if (allocated(value)) deallocate (value)
    found = self%at(node, path, name, [KIND_NUMBER], 'un entero', error, .false., .true.)
    if (found == 0) return
    if (is_int64(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'un entero', error)
    end if
  end subroutine optional_int64

  subroutine items_int64(self, node, path, name, values, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    integer(int64), allocatable, intent(inout) :: values(:)
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: found, i
    if (allocated(values)) deallocate (values)
    found = self%array_member(node, path, name, error, required)
    if (found == 0) return
    allocate (values(self%children(found)))
    found = self%first_child(found)
    do i = 1, size(values)
      if (.not. is_int64(self, found, values(i))) then
        call wrong_type(path//'/'//name//'/'//to_text(i - 1), 'un entero', error)
        return
      end if
      found = self%next_sibling(found)
    end do
  end subroutine items_int64

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_real(self, node, path, name, value, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    real(real64), intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    real(real64) :: item
    integer :: found
    found = self%at(node, path, name, [KIND_NUMBER], 'un número', error, required, .false.)
    if (found == 0) return
    if (is_real(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'un número', error)
    end if
  end subroutine read_real

  subroutine optional_real(self, node, path, name, value, error)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    real(real64), allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    real(real64) :: item
    integer :: found
    if (allocated(value)) deallocate (value)
    found = self%at(node, path, name, [KIND_NUMBER], 'un número', error, .false., .true.)
    if (found == 0) return
    if (is_real(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'un número', error)
    end if
  end subroutine optional_real

  subroutine items_real(self, node, path, name, values, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    real(real64), allocatable, intent(inout) :: values(:)
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: found, i
    if (allocated(values)) deallocate (values)
    found = self%array_member(node, path, name, error, required)
    if (found == 0) return
    allocate (values(self%children(found)))
    found = self%first_child(found)
    do i = 1, size(values)
      if (.not. is_real(self, found, values(i))) then
        call wrong_type(path//'/'//name//'/'//to_text(i - 1), 'un número', error)
        return
      end if
      found = self%next_sibling(found)
    end do
  end subroutine items_real

  !> Si falta y no es obligatorio, `value` conserva lo que tenía: su valor por defecto.
  subroutine read_logical(self, node, path, name, value, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    logical, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    logical :: item
    integer :: found
    found = self%at(node, path, name, [KIND_TRUE, KIND_FALSE], 'true o false', error, required, .false.)
    if (found == 0) return
    if (is_logical(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'true o false', error)
    end if
  end subroutine read_logical

  subroutine optional_logical(self, node, path, name, value, error)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    logical, allocatable, intent(inout) :: value
    type(error_t), allocatable, intent(inout) :: error
    logical :: item
    integer :: found
    if (allocated(value)) deallocate (value)
    found = self%at(node, path, name, [KIND_TRUE, KIND_FALSE], 'true o false', error, .false., .true.)
    if (found == 0) return
    if (is_logical(self, found, item)) then
      value = item
    else
      call wrong_type(path//'/'//name, 'true o false', error)
    end if
  end subroutine optional_logical

  subroutine items_logical(self, node, path, name, values, error, required)
    class(json_t), intent(in) :: self
    integer, intent(in) :: node
    character(len=*), intent(in) :: path, name
    logical, allocatable, intent(inout) :: values(:)
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: required
    integer :: found, i
    if (allocated(values)) deallocate (values)
    found = self%array_member(node, path, name, error, required)
    if (found == 0) return
    allocate (values(self%children(found)))
    found = self%first_child(found)
    do i = 1, size(values)
      if (.not. is_logical(self, found, values(i))) then
        call wrong_type(path//'/'//name//'/'//to_text(i - 1), 'true o false', error)
        return
      end if
      found = self%next_sibling(found)
    end do
  end subroutine items_logical

  ! ---- Escritura ----

  function object_to_json(object) result(text)
    class(json_object_t), intent(in) :: object
    character(len=:), allocatable :: text
    type(json_writer_t) :: out
    call object%write_json(out)
    text = out%buffer(:out%used)
  end function object_to_json

  function list_to_json(objects) result(text)
    class(json_object_t), intent(in) :: objects(:)
    character(len=:), allocatable :: text
    type(json_writer_t) :: out
    integer :: i
    call out%raw('[')
    do i = 1, size(objects)
      call objects(i)%write_json(out)
    end do
    call out%raw(']')
    text = out%buffer(:out%used)
  end function list_to_json

  subroutine writer_raw(self, piece)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: piece
    character(len=:), allocatable :: grown

    if (.not. allocated(self%buffer)) allocate (character(len=256) :: self%buffer)
    if (self%used + len(piece) > len(self%buffer)) then
      allocate (character(len=2*(self%used + len(piece))) :: grown)
      grown(:self%used) = self%buffer(:self%used)
      call move_alloc(grown, self%buffer)
    end if
    self%buffer(self%used + 1:self%used + len(piece)) = piece
    self%used = self%used + len(piece)
  end subroutine writer_raw

  !> Coma, salvo tras abrir un objeto o una lista, después de una clave o de otra coma.
  subroutine writer_separate(self)
    class(json_writer_t), intent(inout) :: self
    if (self%used == 0) return
    if (index('{[:,', self%buffer(self%used:self%used)) == 0) call self%raw(',')
  end subroutine writer_separate

  subroutine writer_key(self, name)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    call self%separate()
    call self%raw(json_string(name)//':')
  end subroutine writer_key

  subroutine member_null(self, name)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    call self%key(name)
    call self%raw('null')
  end subroutine member_null

  pure function text_literal(value) result(literal)
    character(len=*), intent(in) :: value
    character(len=:), allocatable :: literal
    literal = json_string(value)
  end function text_literal

  pure function int_literal(value) result(literal)
    integer, intent(in) :: value
    character(len=:), allocatable :: literal
    literal = to_text(value)
  end function int_literal

  pure function int64_literal(value) result(literal)
    integer(int64), intent(in) :: value
    character(len=:), allocatable :: literal
    character(len=20) :: digits
    write (digits, '(i0)') value
    literal = trim(digits)
  end function int64_literal

  !> JSON no tiene NaN ni infinito: van null.
  function real_literal(value) result(literal)
    real(real64), intent(in) :: value
    character(len=:), allocatable :: literal
    literal = real_text(value)
    if (len(literal) == 0) literal = 'null'
  end function real_literal

  pure function logical_literal(value) result(literal)
    logical, intent(in) :: value
    character(len=:), allocatable :: literal
    literal = trim(merge('true ', 'false', value))
  end function logical_literal

  !> Un `allocatable` sin asignar llega como argumento ausente, y se escribe null.
  subroutine member_text(self, name, value)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    character(len=*), intent(in), optional :: value
    call self%key(name)
    if (present(value)) then
      call self%raw(text_literal(value))
    else
      call self%raw('null')
    end if
  end subroutine member_text

  subroutine write_items_text(self, name, values)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    type(string_t), allocatable, intent(in) :: values(:)
    integer :: i
    if (.not. allocated(values)) then
      call self%member_null(name)
      return
    end if
    call self%key(name)
    call self%raw('[')
    do i = 1, size(values)
      call self%separate()
      call self%raw(text_literal(values(i)%text))
    end do
    call self%raw(']')
  end subroutine write_items_text

  !> Un `allocatable` sin asignar llega como argumento ausente, y se escribe null.
  subroutine member_int(self, name, value)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    integer, intent(in), optional :: value
    call self%key(name)
    if (present(value)) then
      call self%raw(int_literal(value))
    else
      call self%raw('null')
    end if
  end subroutine member_int

  subroutine write_items_int(self, name, values)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    integer, allocatable, intent(in) :: values(:)
    integer :: i
    if (.not. allocated(values)) then
      call self%member_null(name)
      return
    end if
    call self%key(name)
    call self%raw('[')
    do i = 1, size(values)
      call self%separate()
      call self%raw(int_literal(values(i)))
    end do
    call self%raw(']')
  end subroutine write_items_int

  !> Un `allocatable` sin asignar llega como argumento ausente, y se escribe null.
  subroutine member_int64(self, name, value)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    integer(int64), intent(in), optional :: value
    call self%key(name)
    if (present(value)) then
      call self%raw(int64_literal(value))
    else
      call self%raw('null')
    end if
  end subroutine member_int64

  subroutine write_items_int64(self, name, values)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(in) :: values(:)
    integer :: i
    if (.not. allocated(values)) then
      call self%member_null(name)
      return
    end if
    call self%key(name)
    call self%raw('[')
    do i = 1, size(values)
      call self%separate()
      call self%raw(int64_literal(values(i)))
    end do
    call self%raw(']')
  end subroutine write_items_int64

  !> Un `allocatable` sin asignar llega como argumento ausente, y se escribe null.
  subroutine member_real(self, name, value)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    real(real64), intent(in), optional :: value
    call self%key(name)
    if (present(value)) then
      call self%raw(real_literal(value))
    else
      call self%raw('null')
    end if
  end subroutine member_real

  subroutine write_items_real(self, name, values)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(in) :: values(:)
    integer :: i
    if (.not. allocated(values)) then
      call self%member_null(name)
      return
    end if
    call self%key(name)
    call self%raw('[')
    do i = 1, size(values)
      call self%separate()
      call self%raw(real_literal(values(i)))
    end do
    call self%raw(']')
  end subroutine write_items_real

  !> Un `allocatable` sin asignar llega como argumento ausente, y se escribe null.
  subroutine member_logical(self, name, value)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    logical, intent(in), optional :: value
    call self%key(name)
    if (present(value)) then
      call self%raw(logical_literal(value))
    else
      call self%raw('null')
    end if
  end subroutine member_logical

  subroutine write_items_logical(self, name, values)
    class(json_writer_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    logical, allocatable, intent(in) :: values(:)
    integer :: i
    if (.not. allocated(values)) then
      call self%member_null(name)
      return
    end if
    call self%key(name)
    call self%raw('[')
    do i = 1, size(values)
      call self%separate()
      call self%raw(logical_literal(values(i)))
    end do
    call self%raw(']')
  end subroutine write_items_logical

  ! ---- json(campo=valor, ...) ----

  !> `forge build` traduce json(a=x, b=y) a json_new(json_member('a', x)//json_member('b', y)).
  function json_new(members) result(value)
    character(len=*), intent(in) :: members
    type(json_value_t) :: value
    value%text = '{'//members(2:)//'}'  ! cada miembro empieza con su coma
  end function json_new

  !> Un miembro, `,"nombre":valor`. Acepta números, textos, logical, string_t, objetos json y listas de todos
  !> ellos. Un `allocatable` sin asignar llega como argumento ausente, y se escribe null.
  function json_member(name, value) result(member)
    character(len=*), intent(in) :: name
    class(*), intent(in), optional :: value(..)
    character(len=:), allocatable :: member
    type(json_writer_t) :: out
    integer :: i

    call out%raw(','//json_string(name)//':')
    if (present(value)) then
      select rank (value)
      rank (0)
        call write_any(out, name, value)
      rank (1)
        call out%raw('[')
        do i = 1, size(value)
          call out%separate()
          call write_any(out, name, value(i))
        end do
        call out%raw(']')
      rank default
        call unsupported(name)
      end select
    else
      call out%raw('null')
    end if
    member = out%buffer(:out%used)
  end function json_member

  subroutine write_any(out, name, value)
    type(json_writer_t), intent(inout) :: out
    character(len=*), intent(in) :: name
    class(*), intent(in) :: value

    select type (value)
    type is (character(len=*)); call out%raw(json_string(value))
    type is (integer(int32)); call out%raw(int_literal(value))
    type is (integer(int64)); call out%raw(int64_literal(value))
    type is (real(real64)); call out%raw(real_literal(value))
    type is (real(real32)); call out%raw(real_literal(widened(value)))
    type is (logical); call out%raw(logical_literal(value))
    type is (string_t)
      if (allocated(value%text)) then
        call out%raw(json_string(value%text))
      else
        call out%raw('null')
      end if
    class is (json_object_t); call value%write_json(out)
    class default; call unsupported(name)
    end select
  end subroutine write_any

  !> El real64 que se escribe igual que el real simple: 0.1 y no 0.10000000149.
  real(real64) function widened(value)
    real(real32), intent(in) :: value
    character(len=20) :: buffer, layout
    real(real32) :: again
    integer :: digits, status

    widened = real(value, real64)
    if (.not. abs(value) <= huge(value)) return
    do digits = 0, 8
      write (layout, '(a,i0,a)') '(es20.', digits, ')'
      write (buffer, layout) value
      read (buffer, *, iostat=status) again
      if (status == 0 .and. .not. (again < value .or. again > value)) exit
    end do
    read (buffer, *, iostat=status) widened
  end function widened

  !> Error de programación, no de datos: el compilador no puede verlo porque acepta cualquier tipo.
  subroutine unsupported(name)
    character(len=*), intent(in) :: name
    error stop 'tendroforge: json() no sabe escribir el tipo del campo "'//name//'"'
  end subroutine unsupported

  recursive subroutine value_from_json(self, json, node, path, error)
    class(json_value_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    self%text = '{}'
    if (json%size(node) >= 0) call fail(error, 'json.write_only', 'No se puede leer "'//path//'" sin un type json')
  end subroutine value_from_json

  subroutine value_from_fields(self, fields, error)
    class(json_value_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    self%text = '{}'
    call fields%mistyped('json', 'un type json', error)
  end subroutine value_from_fields

  recursive subroutine value_write_json(self, out)
    class(json_value_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw(self%text)
  end subroutine value_write_json

end module tendroforge_json
