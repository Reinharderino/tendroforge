!> `type, json :: pedido_t`: un tipo que se lee de JSON y se escribe a JSON.
!>
!> Fortran no puede recorrer los campos de un tipo en ejecución, así que aquí se escriben, al compilar,
!> los dos procedimientos que lo hacen. La clave JSON es el nombre del campo con las mayúsculas del .f90f.
module forge_json_type
  use forge_text, only: IDENTIFIER_CHARACTERS, balanced, emit, is_identifier, next_part, next_statement, next_word, &
                        number_text, skip_spaces, to_lower
  implicit none
  private
  public :: is_json_type, has_json_type, translate_json_type, JSON_WORDS

  !> Las palabras de esta parte del lenguaje. docs/GLOSARIO.md debe documentarlas todas: lo exige
  !> test_glossary.
  character(len=*), parameter :: JSON_WORDS = 'json optional'
  integer, parameter :: MAX_TYPE_NAME = 50  !< los nombres generados deben caber en 63 caracteres

contains

  !> `type, ..., json, ... :: nombre`
  logical function is_json_type(code)
    character(len=*), intent(in) :: code
    character(len=:), allocatable :: attributes
    integer :: position, colons

    is_json_type = .false.
    position = 1
    if (next_word(code, position) /= 'type') return
    call skip_spaces(code, position)
    if (position > len(code)) return
    if (code(position:position) /= ',') return
    colons = index(code, '::')
    if (colons <= position) return
    attributes = code(position + 1:colons - 1)
    position = 1
    do while (position <= len(attributes))
      if (to_lower(trim(adjustl(next_part(attributes, position)))) == 'json') is_json_type = .true.
    end do
  end function is_json_type

  logical function has_json_type(input)
    character(len=*), intent(in) :: input
    character(len=:), allocatable :: raw, code, indent
    integer :: position, line_number
    has_json_type = .false.
    position = 1
    line_number = 0
    do while (position <= len(input) .and. .not. has_json_type)
      call next_statement(input, position, line_number, raw, code, indent)
      has_json_type = is_json_type(code)
    end do
  end function has_json_type

  !> Traduce hasta `end type`. `definition` va en el lugar del tipo; `procedures`, tras el `contains` del
  !> módulo.
  subroutine translate_json_type(input, position, line_number, header, indent, definition, procedures, message, error_line)
    character(len=*), intent(in) :: input, header, indent
    integer, intent(inout) :: position, line_number
    character(len=:), allocatable, intent(out) :: definition, procedures, message
    integer, intent(out) :: error_line
    character(len=:), allocatable :: raw, code, field_indent, name, attributes, attribute, reads, writes, plain, word
    integer :: header_line, cursor, colons, fields
    logical :: loops, children

    definition = ''
    procedures = ''
    message = ''
    header_line = line_number
    error_line = header_line
    colons = index(header, '::')
    name = trim(adjustl(header(colons + 2:)))
    if (.not. is_identifier(name) .or. len(name) > MAX_TYPE_NAME) then
      message = 'se esperaba el nombre del tipo, de hasta '//number_text(MAX_TYPE_NAME)//' caracteres'
      return
    end if
    attributes = ''
    cursor = 1
    word = header(index(header, ',') + 1:colons - 1)
    do while (cursor <= len(word))
      attribute = to_lower(trim(adjustl(next_part(word, cursor))))
      select case (attribute)
      case ('json', 'sealed')  ! sealed se comprueba en forge_types
      case ('public', 'private'); attributes = attributes//', '//attribute
      case default
        message = 'un type json solo admite además sealed, public o private; se recibió "'//attribute//'"'
        if (index(attribute, 'implements') == 1) message = 'un type json solo lleva campos: no puede cumplir una interfaz'
        return
      end select
    end do
    definition = emit(indent, 'type'//attributes//', extends(json_object_t) :: '//name)

    reads = ''
    writes = ''
    plain = ''
    fields = 0
    loops = .false.
    children = .false.
    do
      if (position > len(input)) then
        error_line = header_line
        message = 'falta end type '//name
        return
      end if
      error_line = line_number + 1
      call next_statement(input, position, line_number, raw, code, field_indent)
      if (len_trim(code) == 0) then
        definition = definition//raw
        cycle
      end if
      cursor = 1
      word = next_word(code, cursor)
      if (word == 'endtype') exit
      if (word == 'end') exit
      if (word == 'contains' .or. word == 'procedure') then
        message = 'un type json no lleva contains: solo campos. Pon los procedimientos en el módulo'
        return
      end if
      call translate_field(code, field_indent, definition, reads, writes, plain, fields, loops, children, message)
      if (len(message) > 0) return
    end do
    error_line = header_line
    if (fields == 0) then
      message = 'el tipo '//name//' no tiene ningún campo'
      return
    end if

    definition = definition//emit(indent, 'contains')// &
                 emit(indent//'  ', 'procedure :: from_json => '//name//'_from_json')// &
                 emit(indent//'  ', 'procedure :: from_fields => '//name//'_from_fields')// &
                 emit(indent//'  ', 'procedure :: write_json => '//name//'_write_json')// &
                 emit(indent, 'end type '//name)

    procedures = emit('  ', 'recursive subroutine '//name//'_from_json(self, json, node, path, error)')// &
      emit('    ', 'class('//name//'), intent(inout) :: self')// &
      emit('    ', 'type(json_t), intent(in) :: json')// &
      emit('    ', 'integer, intent(in) :: node')// &
      emit('    ', 'character(len=*), intent(in) :: path')// &
      emit('    ', 'type(error_t), allocatable, intent(inout) :: error')
    if (children) procedures = procedures//emit('    ', 'integer :: child')
    if (loops) procedures = procedures//emit('    ', 'integer :: i')
    procedures = procedures//emit('    ', 'call json%expect_object(node, path, error)')// &
      emit('    ', 'if (allocated(error)) return')//reads// &
      emit('  ', 'end subroutine '//name//'_from_json')//new_line('a')// &
      emit('  ', 'subroutine '//name//'_from_fields(self, fields, error)')// &
      emit('    ', 'class('//name//'), intent(inout) :: self')// &
      emit('    ', 'class(fields_t), intent(in) :: fields')// &
      emit('    ', 'type(error_t), allocatable, intent(inout) :: error')
    ! Un tipo que solo lleva objetos y listas no lee nada de aquí, y sus argumentos quedarían sin usar.
    if (index(plain, 'call fields%') == 0) procedures = procedures//emit('    ', 'if (allocated(error)) return')// &
      emit('    ', 'if (same_type_as(fields, self)) return')
    procedures = procedures//plain//emit('  ', 'end subroutine '//name//'_from_fields')//new_line('a')// &
      emit('  ', 'recursive subroutine '//name//'_write_json(self, out)')// &
      emit('    ', 'class('//name//'), intent(in) :: self')// &
      emit('    ', 'type(json_writer_t), intent(inout) :: out')
    if (loops) procedures = procedures//emit('    ', 'integer :: i')
    procedures = procedures//emit('    ', 'call out%separate()')//emit('    ', "call out%raw('{')")//writes// &
      emit('    ', "call out%raw('}')")//emit('  ', 'end subroutine '//name//'_write_json')//new_line('a')
  end subroutine translate_json_type

  !> Una declaración, con uno o varios campos.
  subroutine translate_field(code, indent, definition, reads, writes, plain, fields, loops, children, message)
    character(len=*), intent(in) :: code, indent
    character(len=:), allocatable, intent(inout) :: definition, reads, writes, plain
    integer, intent(inout) :: fields
    logical, intent(inout) :: loops, children
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: left, names, specification, kind, attribute, item, default, compact
    integer :: colons, position, equals, parenthesis
    logical :: optional, allocatable_, list

    message = ''
    colons = index(code, '::')
    if (colons == 0) then
      message = 'falta "::" en la declaración del campo'
      return
    end if
    left = trim(adjustl(code(:colons - 1)))
    names = trim(adjustl(code(colons + 2:)))
    position = 1
    specification = trim(adjustl(next_part(left, position)))
    call classify(specification, kind, message)
    if (len(message) > 0) return
    optional = .false.
    allocatable_ = .false.
    do while (position <= len(left))
      attribute = to_lower(trim(adjustl(next_part(left, position))))
      select case (attribute)
      case ('optional'); optional = .true.
      case ('allocatable'); allocatable_ = .true.
      case default
        message = 'un campo json solo admite allocatable y optional; se recibió "'//attribute//'"'
        return
      end select
    end do

    if (len(names) == 0) message = 'falta el nombre del campo'
    position = 1
    do while (position <= len(names) .and. len(message) == 0)
      item = trim(adjustl(next_part(names, position)))
      default = ''
      equals = index(item, '=')
      if (equals > 0) then
        default = trim(adjustl(item(equals + 1:)))
        item = trim(item(:equals - 1))
      end if
      list = .false.
      parenthesis = index(item, '(')
      if (parenthesis > 0) then
        compact = item(parenthesis:)
        item = trim(item(:parenthesis - 1))
        list = compact == '(:)'
        if (.not. list) then
          message = 'una lista se declara '//item//'(:): su largo lo decide el JSON'
          return
        end if
      end if
      if (.not. is_identifier(item)) then
        message = 'no se entiende el campo "'//item//'"'
      else if (optional .and. len(default) > 0) then
        message = 'optional y un valor por defecto se contradicen: con "'//item//' = '//default// &
                  '" ya puede faltar'
      else if (len(default) > 0 .and. (list .or. allocatable_ .or. kind == 'text' .or. kind == 'object')) then
        message = 'solo los números y los logical escalares admiten valor por defecto; para "'//item//'" usa optional'
      else if (kind == 'text' .and. list) then
        message = 'una lista de textos se declara type(string_t), allocatable :: '//item//'(:)'
      else if (kind == 'string' .and. .not. list) then
        message = 'type(string_t) es para listas; un texto se declara character(len=:), allocatable :: '//item
      else
        call put_field(item)
      end if
    end do

  contains

    subroutine put_field(name)
      character(len=*), intent(in) :: name
      character(len=:), allocatable :: declaration, required, key, prepare

      fields = fields + 1
      declaration = specification
      if (allocatable_ .or. optional .or. list .or. kind == 'text') declaration = declaration//', allocatable'
      declaration = declaration//' :: '//name
      if (list) declaration = declaration//'(:)'
      if (len(default) > 0) declaration = declaration//' = '//default
      definition = definition//emit(indent, declaration)

      required = '.true.'
      if (optional .or. len(default) > 0) required = '.false.'
      key = "'"//name//"', self%"//name
      if (kind == 'object') then
        children = .true.
        if (list) loops = .true.
        if (list) call put_plain_list(name, required)
        if (.not. list .and. (allocatable_ .or. optional)) plain = plain// &
          emit('    ', 'if (allocated(self%'//name//')) deallocate (self%'//name//')')
        call put_object(name, required)
      else if (list) then
        call put_plain_list(name, required)
        reads = reads//emit('    ', 'call json%items_'//list_kind()//'(node, path, '//key//', error, '//required//')')
        writes = writes//emit('    ', 'call out%items_'//list_kind()//'('//key//')')
      else
        if (kind == 'text') then
          reads = reads//emit('    ', 'call json%read_text(node, path, '//key//', error, '//required//')')
          plain = plain//emit('    ', 'call fields%read_text('//key//', error, '//required//')')
        else if (optional) then
          reads = reads//emit('    ', 'call json%optional_'//kind//'(node, path, '//key//', error)')
          plain = plain//emit('    ', 'call fields%optional_'//kind//'('//key//', error)')
        else
          ! Si la variable se reutiliza, que no quede el valor de la lectura anterior.
          prepare = ''
          if (allocatable_) prepare = emit('    ', 'if (.not. allocated(self%'//name//')) allocate (self%'//name//')')
          if (len(default) > 0) prepare = prepare//emit('    ', 'self%'//name//' = '//default)
          plain = plain//prepare//emit('    ', 'call fields%read_'//kind//'('//key//', error, '//required//')')
          reads = reads//prepare//emit('    ', 'call json%read_'//kind//'(node, path, '//key//', error, required='//required//')')
        end if
        writes = writes//emit('    ', 'call out%member_'//kind//'('//key//')')
      end if
    end subroutine put_field

    !> Una lista no cabe en una fila: queda vacía, o sin asignar si es optional, para llenarla aparte.
    subroutine put_plain_list(name, required)
      character(len=*), intent(in) :: name, required
      plain = plain//emit('    ', 'if (allocated(self%'//name//')) deallocate (self%'//name//')')
      if (required == '.true.') plain = plain//emit('    ', 'allocate (self%'//name//'(0))')
    end subroutine put_plain_list

    function list_kind() result(text)
      character(len=:), allocatable :: text
      text = kind
      if (kind == 'string') text = 'text'
    end function list_kind

    subroutine put_object(name, required)
      character(len=*), intent(in) :: name, required
      character(len=:), allocatable :: member
      logical :: may_be_null

      may_be_null = allocatable_ .or. optional .or. list
      member = 'object_member'
      if (list) member = 'array_member'
      if (may_be_null) reads = reads//emit('    ', 'if (allocated(self%'//name//')) deallocate (self%'//name//')')
      reads = reads//emit('    ', 'child = json%'//member//"(node, path, '"//name//"', error, "//required//')')// &
              emit('    ', 'if (child > 0) then')
      if (list) then
        reads = reads//emit('      ', 'allocate (self%'//name//'(json%size(child)))')// &
          emit('      ', 'child = json%first(child)')// &
          emit('      ', 'do i = 1, size(self%'//name//')')// &
          emit('        ', 'call self%'//name//"(i)%from_json(json, child, path//'/"//name//"/'//to_text(i - 1), error)")// &
          emit('        ', 'if (allocated(error)) return')// &
          emit('        ', 'child = json%next(child)')// &
          emit('      ', 'end do')
      else
        if (may_be_null) reads = reads//emit('      ', 'allocate (self%'//name//')')
        reads = reads//emit('      ', 'call self%'//name//"%from_json(json, child, path//'/"//name//"', error)")
      end if
      reads = reads//emit('    ', 'end if')

      if (may_be_null) writes = writes//emit('    ', 'if (allocated(self%'//name//')) then')
      if (list) then
        writes = writes//emit('      ', "call out%key('"//name//"')")//emit('      ', "call out%raw('[')")// &
          emit('      ', 'do i = 1, size(self%'//name//')')// &
          emit('        ', 'call self%'//name//'(i)%write_json(out)')// &
          emit('      ', 'end do')//emit('      ', "call out%raw(']')")
      else
        writes = writes//emit('      ', "call out%key('"//name//"')")//emit('      ', 'call self%'//name//'%write_json(out)')
      end if
      if (may_be_null) writes = writes//emit('    ', 'else')//emit('      ', "call out%member_null('"//name//"')")// &
                                emit('    ', 'end if')
    end subroutine put_object

  end subroutine translate_field

  !> text, int, int64, real, logical, string (string_t) u object (otro type json).
  subroutine classify(specification, kind, message)
    character(len=*), intent(in) :: specification
    character(len=:), allocatable, intent(out) :: kind, message
    character(len=:), allocatable :: compact, inner, problem
    integer :: i, position

    message = ''
    kind = ''
    compact = ''
    do i = 1, len(specification)
      if (specification(i:i) /= ' ') compact = compact//to_lower(specification(i:i))
    end do
    select case (compact)
    case ('integer', 'integer(int32)'); kind = 'int'
    case ('integer(int64)'); kind = 'int64'
    case ('real(real64)', 'doubleprecision'); kind = 'real'
    case ('logical'); kind = 'logical'
    case ('character(len=:)', 'character(:)'); kind = 'text'
    case ('type(string_t)'); kind = 'string'
    case ('real')
      message = 'usa real(real64): un real simple perdería cifras del JSON'
    case default
      if (index(compact, 'type(') == 1) then
        position = index(compact, '(')
        call balanced(compact, position, inner, problem)
        if (len(problem) == 0 .and. is_identifier(inner) .and. verify(inner, IDENTIFIER_CHARACTERS) == 0) kind = 'object'
      else if (index(compact, 'character') == 1) then
        message = 'un texto se declara character(len=:), allocatable'
      end if
      if (len(kind) == 0 .and. len(message) == 0) message = 'el tipo "'//specification//'" no se puede llevar a JSON; '// &
        'se admiten integer, integer(int64), real(real64), logical, character(len=:) y otros type json'
    end select
  end subroutine classify

end module forge_json_type
