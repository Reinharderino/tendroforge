!> Contratos y tipos sellados:
!>
!>     type, interface, sealed :: pago_t          ! qué debe saber hacer
!>       subroutine cobrar(monto)
!>         real(real64), intent(in) :: monto
!>       end subroutine cobrar
!>     end type pago_t
!>
!>     type, implements(pago_t) :: tarjeta_t      ! promete hacerlo
!>
!>     match (pago)                               ! debe cubrir todos los casos
!>       type is (tarjeta_t)
!>     end match
!>
!> Aquí se escriben en Fortran. Que se cumplan lo comprueba forge_types.
module forge_contract
  use forge_text, only: NL, balanced, emit, next_statement, next_word, number_text, skip_spaces, to_lower
  use forge_types, only: header_t, procedure_t, project_t, read_procedure, read_type_header, record_components, strip_blanks, &
                         value_of
  implicit none
  private
  public :: CONTRACT_WORDS, scope_t, is_interface_type, translate_interface, translate_type, is_match, open_match, close_match

  !> Las palabras de esta parte del lenguaje. docs/GLOSARIO.md debe documentarlas todas: lo exige
  !> test_glossary.
  character(len=*), parameter :: CONTRACT_WORDS = 'interface implements sealed match'
  integer, parameter :: MAX_NESTED = 16
  integer, parameter :: MAX_NAME = 63  !< límite de Fortran para un nombre

  type :: match_t
    integer :: line = 0, base = 0
    integer :: selects = 0                     !< select type abiertos adentro
    logical :: has_default = .false.
    character(len=:), allocatable :: exact     !< " 3 7 ": tipos con type is
    character(len=:), allocatable :: families  !< lo mismo, con class is
  end type match_t

  !> Las variables de tipo derivado visibles en este punto, y los match abiertos.
  type :: scope_t
    private
    character(len=:), allocatable :: module
    character(len=:), allocatable :: variables  !< "nombre=tipo" por línea; las más cercanas, primero
    integer :: lengths(MAX_NESTED) = 0          !< cuánto medía `variables` al abrir cada procedimiento
    integer :: depth = 0, interfaces = 0, matches = 0
    logical :: in_type = .false.
    type(match_t) :: open(MAX_NESTED)
  contains
    procedure :: reset
    procedure :: track
  end type scope_t

contains

  ! ---- interfaces ----

  logical function is_interface_type(code)
    character(len=*), intent(in) :: code
    type(header_t) :: header
    character(len=:), allocatable :: message
    is_interface_type = .false.
    if (read_type_header(code, header, message)) is_interface_type = header%interface
  end function is_interface_type

  !> Traduce hasta `end type`: un tipo abstracto y las firmas de sus procedimientos.
  subroutine translate_interface(input, position, line_number, code, indent, generated, message, error_line)
    character(len=*), intent(in) :: input, code, indent
    integer, intent(inout) :: position, line_number
    character(len=:), allocatable, intent(out) :: generated, message
    integer, intent(out) :: error_line
    character(len=:), allocatable :: raw, statement, inner, bindings, signatures, word, attributes, names, full_name, head, &
                                     blanks, margin
    type(header_t) :: header
    type(procedure_t) :: signature
    integer :: cursor, header_line
    logical :: inside, imported

    generated = ''
    header_line = line_number
    error_line = header_line
    if (.not. read_type_header(code, header, message)) return
    if (len(message) > 0) return
    if (len_trim(header%contracts) > 0) then
      message = 'una interfaz no cumple otra: la amplía con extends(...)'
      return
    end if
    attributes = strip_blanks(to_lower(header%others))
    if (header%json .or. (len(attributes) > 0 .and. attributes /= ',public' .and. attributes /= ',private')) then
      message = 'una interfaz solo admite además sealed, extends, public o private'
      return
    end if
    if (len(header%parent) > 0) header%others = header%others//', extends('//header%parent//')'

    bindings = ''
    signatures = ''
    names = ' '
    margin = indent
    inside = .false.
    imported = .false.
    do
      if (position > len(input)) then
        error_line = header_line
        message = 'falta end type '//header%name
        return
      end if
      error_line = line_number + 1
      call next_statement(input, position, line_number, raw, statement, blanks)
      if (len_trim(statement) == 0) then
        signatures = signatures//raw
        cycle
      end if
      cursor = 1
      word = next_word(statement, cursor)
      if (word == 'end') word = 'end'//next_word(statement, cursor)
      if (inside) then
        if (word == 'end' .or. word == 'endsubroutine' .or. word == 'endfunction') then
          if (.not. imported) call add_import()
          signatures = signatures//emit(margin, 'end '//kind_of(signature))
          inside = .false.
        else
          if (word /= 'use' .and. .not. imported) call add_import()
          signatures = signatures//raw
        end if
        cycle
      end if
      if (word == 'endtype') exit
      if (word == 'contains') cycle
      if (.not. read_procedure(statement, signature)) then
        message = 'una interfaz solo lleva subroutine y function; no se admite "'//trim(adjustl(statement))//'"'
        return
      end if
      if (index(names, ' '//signature%name//' ') > 0) then
        message = 'el procedimiento '//signature%name//' ya está en la interfaz'
        return
      end if
      names = names//signature%name//' '
      full_name = header%name//'_'//signature%name
      if (len(full_name) > MAX_NAME) then
        message = full_name//' pasa de '//number_text(MAX_NAME)//' caracteres: acorta el nombre de la interfaz'
        return
      end if
      bindings = bindings//emit(indent//'  ', 'procedure('//full_name//'), deferred :: '//signature%name)
      inner = trim(adjustl(signature%arguments))
      head = signature%prefix//kind_of(signature)//' '//full_name//'('//arguments_of(inner)//')'
      if (signature%is_function .and. signature%result /= signature%name) head = head//' result('//signature%result//')'
      if (signature%is_function .and. signature%result == signature%name .and. signature%declarations == NL) then
        message = 'la función '//signature%name//' necesita result(...) o el tipo delante'
        return
      end if
      margin = blanks
      signatures = signatures//emit(margin, head)
      inside = .true.
      imported = .false.
    end do
    error_line = header_line
    if (len(bindings) == 0) then
      message = 'la interfaz '//header%name//' no pide ningún procedimiento'
      return
    end if
    generated = emit(indent, 'type, abstract'//header%others//' :: '//header%name)//emit(indent, 'contains')//bindings// &
                emit(indent, 'end type '//header%name)//emit(indent, 'abstract interface')//signatures// &
                emit(indent, 'end interface')

  contains

    subroutine add_import()
      signatures = signatures//emit(margin//'  ', 'import')
      ! El autor puede declarar self, si necesita otro intent.
      if (index(signature%arguments, ' self ') /= 1) signatures = signatures//emit(margin//'  ', 'class('//header%name// &
        '), intent('//trim(merge('in   ', 'inout', signature%is_function))//') :: self')
      imported = .true.
    end subroutine add_import

  end subroutine translate_interface

  function kind_of(signature) result(word)
    type(procedure_t), intent(in) :: signature
    character(len=:), allocatable :: word
    word = 'subroutine'
    if (signature%is_function) word = 'function'
  end function kind_of

  !> "a b" -> "self, a, b"
  function arguments_of(names) result(text)
    character(len=*), intent(in) :: names
    character(len=:), allocatable :: text, name
    integer :: position
    text = 'self'
    position = 1
    do
      name = next_word(names, position)
      if (len(name) == 0) return
      if (name /= 'self') text = text//', '//name
    end do
  end function arguments_of

  ! ---- tipos y procedimientos sellados ----

  !> Encabezados con `implements` o `sealed`, y `procedure, sealed`. Falso si no hay nada que traducir.
  logical function translate_type(code, indent, generated, message)
    character(len=*), intent(in) :: code, indent
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: left, word, parent
    type(header_t) :: header
    integer :: position, colons, found

    generated = ''
    translate_type = .false.
    if (read_type_header(code, header, message)) then
      translate_type = header%sealed .or. len_trim(header%contracts) > 0
      if (.not. translate_type .or. len(message) > 0) return
      parent = header%parent
      if (len(parent) == 0) then
        position = 1
        parent = next_word(header%contracts, position)
      end if
      if (len(parent) > 0) header%others = header%others//', extends('//parent//')'
      generated = emit(indent, 'type'//header%others//' :: '//header%name)
      return
    end if
    message = ''
    position = 1
    word = next_word(code, position)
    colons = index(code, '::')
    if (word /= 'procedure' .or. colons == 0) return
    left = to_lower(strip_blanks(code(:colons - 1)))//','
    found = index(left, ',sealed,')
    if (found == 0) return
    translate_type = .true.
    if (index(left, ',deferred,') > 0) then
      message = 'sealed y deferred se contradicen: lo diferido lo escribe quien hereda'
      return
    end if
    left = left(:found)//' non_overridable'//left(found + 7:)
    generated = emit(indent, left(:len(left) - 1)//' :: '//trim(adjustl(code(colons + 2:))))
  end function translate_type

  ! ---- match ----

  subroutine reset(self)
    class(scope_t), intent(inout) :: self
    self%module = ''
    self%variables = NL
    self%depth = 0
    self%interfaces = 0
    self%matches = 0
    self%in_type = .false.
  end subroutine reset

  !> Sigue las declaraciones y los límites de cada procedimiento, y los casos del match abierto.
  subroutine track(self, code, project, message, error_line)
    class(scope_t), intent(inout) :: self
    character(len=*), intent(in) :: code
    type(project_t), intent(in) :: project
    character(len=:), allocatable, intent(out) :: message
    integer, intent(out) :: error_line
    character(len=:), allocatable :: first, second, declared, problem
    type(header_t) :: header
    type(procedure_t) :: signature
    integer :: cursor

    message = ''
    error_line = 0
    cursor = 1
    first = next_word(code, cursor)
    if (len(first) == 0) return
    second = next_word(code, cursor)
    if (first == 'end' .and. len(second) > 0) first = 'end'//second

    if (self%in_type) then
      if (first == 'endtype') self%in_type = .false.
      return
    end if
    if (first == 'interface' .or. (first == 'abstract' .and. second == 'interface')) then
      self%interfaces = self%interfaces + 1
      return
    else if (first == 'endinterface') then
      self%interfaces = max(self%interfaces - 1, 0)
      return
    else if (self%interfaces > 0) then
      return
    end if

    if (self%matches > 0) call track_cases(self, code, first, second, project)
    if (first == 'endsubroutine' .or. first == 'endfunction' .or. first == 'endprocedure' .or. first == 'endhandler' .or. &
        first == 'end') then
      if (self%matches > 0) then
        error_line = self%open(self%matches)%line
        message = 'falta end match'
      else if (self%depth > 0) then
        self%variables = self%variables(len(self%variables) - self%lengths(self%depth) + 1:)
        self%depth = self%depth - 1
      end if
    else if (first == 'submodule' .or. (first == 'module' .and. self%depth == 0 .and. cursor > len_trim(code))) then
      self%module = second
    else if ((first == 'handler' .and. len(second) > 0) .or. (first == 'module' .and. second == 'procedure')) then
      call open_procedure()
    else if (index(first, 'end') /= 1 .and. read_procedure(code, signature)) then
      call open_procedure()
    else if (read_type_header(code, header, problem)) then
      self%in_type = .true.
    else
      declared = NL
      call record_components(code, declared)
      self%variables = declared(:len(declared) - 1)//self%variables
    end if

  contains

    subroutine open_procedure()
      if (self%depth == MAX_NESTED) return
      self%depth = self%depth + 1
      self%lengths(self%depth) = len(self%variables)
    end subroutine open_procedure

  end subroutine track

  subroutine track_cases(self, code, first, second, project)
    type(scope_t), intent(inout) :: self
    character(len=*), intent(in) :: code, first, second
    type(project_t), intent(in) :: project
    character(len=:), allocatable :: name, problem
    integer :: position, found

    associate (current => self%open(self%matches))
      if (first == 'select' .and. second == 'type') current%selects = current%selects + 1
      if (first == 'endselect' .and. current%selects > 0) current%selects = current%selects - 1
      if (current%selects > 0) return
      if (first == 'class' .and. second == 'default') current%has_default = .true.
      if ((first /= 'type' .and. first /= 'class') .or. second /= 'is') return
      position = index(code, '(')
      if (position == 0) return
      call balanced(code, position, name, problem)
      found = project%find(to_lower(strip_blanks(name)), self%module)
      if (found == 0) return
      if (first == 'type') current%exact = current%exact//number_text(found)//' '
      if (first == 'class') current%families = current%families//number_text(found)//' '
    end associate
  end subroutine track_cases

  !> `match (...)`, y no una asignación a un arreglo que se llame match.
  logical function is_match(code)
    character(len=*), intent(in) :: code
    character(len=:), allocatable :: inner, message
    integer :: position
    is_match = .false.
    position = 1
    if (next_word(code, position) /= 'match') return
    call skip_spaces(code, position)
    if (position > len(code)) return
    call balanced(code, position, inner, message)
    if (len(message) == 0) is_match = len_trim(code(position:)) == 0
  end function is_match

  subroutine open_match(code, indent, line, project, scope, generated, message)
    character(len=*), intent(in) :: code, indent
    integer, intent(in) :: line
    type(project_t), intent(in) :: project
    type(scope_t), intent(inout) :: scope
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: inner, selector
    integer :: position, base

    generated = ''
    position = index(code, '(')
    call balanced(code, position, inner, message)
    if (len(message) > 0) return
    selector = inner
    if (index(selector, '=>') > 0) selector = selector(index(selector, '=>') + 2:)
    selector = to_lower(strip_blanks(selector))
    base = selector_type(selector, project, scope)
    if (base == 0) then
      message = 'no se sabe de qué tipo es '//selector//': match necesita una variable class(...) declarada en este '// &
                'archivo, o un componente suyo'
      return
    end if
    if (scope%matches == MAX_NESTED) then
      message = 'demasiados match anidados'
      return
    end if
    scope%matches = scope%matches + 1
    associate (current => scope%open(scope%matches))
      current%line = line
      current%base = base
      current%selects = 0
      current%has_default = .false.
      current%exact = ' '
      current%families = ' '
    end associate
    generated = emit(indent, 'select type ('//trim(adjustl(inner))//')')
  end subroutine open_match

  !> El tipo declarado de `variable`, `a%b` o `a(i)%b(j)`. 0 si no se conoce.
  integer function selector_type(selector, project, scope) result(found)
    character(len=*), intent(in) :: selector
    type(project_t), intent(in) :: project
    type(scope_t), intent(in) :: scope
    character(len=:), allocatable :: name, inner, message
    integer :: position

    position = 1
    name = next_word(selector, position)
    found = 0
    if (len(name) == 0) return
    name = value_of(scope%variables, name)
    if (len(name) > 0) found = project%find(name, scope%module)
    do while (position <= len(selector) .and. found > 0)
      if (selector(position:position) == '(') then
        call balanced(selector, position, inner, message)
        if (len(message) > 0) found = 0
      else if (selector(position:position) == '%') then
        position = position + 1
        found = project%component_type(found, next_word(selector, position))
      else
        found = 0
      end if
    end do
  end function selector_type

  !> Verdadero si `code` es `end match`. Exige que estén todos los casos.
  logical function close_match(code, indent, project, scope, generated, message, error_line)
    character(len=*), intent(in) :: code, indent
    type(project_t), intent(in) :: project
    type(scope_t), intent(inout) :: scope
    character(len=:), allocatable, intent(out) :: generated, message
    integer, intent(out) :: error_line
    character(len=:), allocatable :: missing
    integer, allocatable :: cases(:)
    integer :: position, i

    generated = ''
    message = ''
    error_line = 0
    position = 1
    close_match = next_word(code, position) == 'end'
    if (close_match) close_match = next_word(code, position) == 'match'
    if (close_match) close_match = len_trim(code(position:)) == 0
    if (.not. close_match) return
    if (scope%matches == 0) then
      message = 'end match sin un match abierto'
      return
    end if
    associate (current => scope%open(scope%matches))
      error_line = current%line
      if (.not. current%has_default) then
        if (.not. project%is_sealed(current%base)) then
          message = project%type_name(current%base)//' no es sealed, así que puede haber otros tipos: séllalo o agrega '// &
                    'class default'
          return
        end if
        call project%concrete_cases(current%base, cases)
        missing = ''
        do i = 1, size(cases)
          if (index(current%exact, ' '//number_text(cases(i))//' ') > 0) cycle
          if (covered(cases(i), current%families)) cycle
          if (len(missing) > 0) missing = missing//', '
          missing = missing//project%type_name(cases(i))
        end do
        if (len(missing) > 0) then
          message = 'match no cubre todos los casos de '//project%type_name(current%base)//': falta '//missing
          return
        end if
        ! No debería ocurrir; sin esto, una variable sin asignar pasaría en silencio.
        generated = emit(indent, 'class default')//emit(indent//'  ', "error stop 'match: tipo no previsto'")
      end if
    end associate
    scope%matches = scope%matches - 1
    generated = generated//emit(indent, 'end select')

  contains

    logical function covered(item, families)
      integer, intent(in) :: item
      character(len=*), intent(in) :: families
      character(len=:), allocatable :: ancestor
      integer :: cursor, number
      covered = .false.
      cursor = 1
      do while (.not. covered)
        ancestor = next_word(families, cursor)
        if (len(ancestor) == 0) return
        read (ancestor, *) number
        covered = project%descends(item, number)
      end do
    end function covered

  end function close_match

end module forge_contract
