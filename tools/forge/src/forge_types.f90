!> Lo que forge sabe de los tipos del proyecto: qué extiende cada uno, qué cumple y si está sellado.
!>
!> Como TypeScript con JavaScript, estas reglas se comprueban al traducir y no dejan nada en ejecución.
!> Para eso hay que mirar todos los archivos, también los .f90 corrientes: `scan` lee uno y `check`
!> comprueba los tipos que declara. La lectura es tolerante: lo que no entiende lo deja al compilador.
module forge_types
  use forge_text, only: IDENTIFIER_CHARACTERS, NL, balanced, is_identifier, next_part, next_statement, next_word, &
                        number_text, skip_spaces, to_lower
  implicit none
  private
  public :: project_t, header_t, procedure_t, read_type_header, read_procedure, record_argument, record_components, &
            strip_blanks, value_of

  integer, parameter :: MAX_DEPTH = 40  !< de herencia o de módulos: solo evita un ciclo

  !> `type, atributos :: nombre`
  type :: header_t
    character(len=:), allocatable :: name        !< como está escrito
    character(len=:), allocatable :: parent      !< de extends(...), en minúsculas; vacío si no tiene
    character(len=:), allocatable :: contracts   !< de implements(...): " a b "
    character(len=:), allocatable :: others      !< los demás atributos: ", abstract, public"
    logical :: interface = .false., sealed = .false., abstract = .false., json = .false.
  end type header_t

  !> La firma de un procedimiento. `declarations` es un "nombre=tipo|atributos|dimensiones" por línea.
  type :: procedure_t
    character(len=:), allocatable :: name, prefix, arguments, result, declarations
    character(len=:), allocatable :: file
    logical :: is_function = .false.
    integer :: line = 0, owner = 0               !< owner: la interfaz que lo declara, o 0
    character(len=:), allocatable :: module
  end type procedure_t

  type :: type_t
    character(len=:), allocatable :: name, module, file, parent, contracts
    character(len=:), allocatable :: bindings    !< "nombre=destino" o "nombre=!nopass", uno por línea
    character(len=:), allocatable :: components  !< "nombre=tipo", solo los de tipo derivado
    logical :: interface = .false., sealed = .false., abstract = .false.
    integer :: line = 0
  end type type_t

  type :: import_t
    character(len=:), allocatable :: into, from  !< el módulo que importa y el importado
    character(len=:), allocatable :: names       !< "local=original", uno por línea
    logical :: only = .false.
  end type import_t

  type :: project_t
    private
    type(type_t), allocatable :: types(:)
    type(procedure_t), allocatable :: procedures(:)
    type(import_t), allocatable :: imports(:)
    integer :: type_count = 0, procedure_count = 0, import_count = 0
  contains
    procedure :: scan => scan_source
    procedure :: check
    procedure :: find
    procedure :: component_type
    procedure :: is_sealed
    procedure :: is_interface
    procedure :: type_name
    procedure :: descends
    procedure :: concrete_cases
    procedure :: registrations
    procedure :: services
    procedure, private :: add_type
    procedure, private :: add_procedure
    procedure, private :: add_import
    procedure, private :: check_contract
    procedure, private :: check_signature
  end type project_t

contains

  ! ---- lectura de encabezados ----

  !> Verdadero si `code` abre la definición de un tipo.
  logical function read_type_header(code, header, message)
    character(len=*), intent(in) :: code
    type(header_t), intent(out) :: header
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: attributes, attribute, word, inner, problem
    integer :: position, colons, cursor

    read_type_header = .false.
    message = ''
    header%name = ''
    header%parent = ''
    header%contracts = ' '
    header%others = ''
    position = 1
    if (next_word(code, position) /= 'type') return
    call skip_spaces(code, position)
    if (position > len(code)) return
    if (code(position:position) == '(') return
    colons = index(code, '::')
    if (colons == 0) then
      header%name = trim(adjustl(code(position:)))
      read_type_header = is_identifier(header%name)
      return
    end if
    header%name = trim(adjustl(code(colons + 2:)))
    if (.not. is_identifier(header%name)) return
    read_type_header = .true.
    if (code(position:position) /= ',') return
    attributes = code(position + 1:colons - 1)
    position = 1
    do while (position <= len(attributes))
      attribute = trim(adjustl(next_part(attributes, position)))
      cursor = 1
      word = next_word(attribute, cursor)
      select case (word)
      case ('interface'); header%interface = .true.
      case ('sealed'); header%sealed = .true.
      case ('json'); header%json = .true.
      case ('extends', 'implements')
        call skip_spaces(attribute, cursor)
        call balanced(attribute, cursor, inner, problem)
        inner = to_lower(strip_blanks(inner))
        if (len(problem) > 0 .or. verify(inner, IDENTIFIER_CHARACTERS//',') > 0 .or. len(inner) == 0) then
          message = word//' necesita un nombre entre paréntesis'
        else if (word == 'extends') then
          header%parent = inner
        else
          header%contracts = ' '//words_of(inner)//' '
        end if
      case default
        if (word == 'abstract') header%abstract = .true.
        header%others = header%others//', '//attribute
      end select
    end do
  end function read_type_header

  !> Verdadero si `code` es el encabezado de una función o subrutina.
  logical function read_procedure(code, signature)
    character(len=*), intent(in) :: code
    type(procedure_t), intent(out) :: signature
    character(len=:), allocatable :: word, inner, message, returned
    integer :: position, start

    read_procedure = .false.
    signature%name = ''
    signature%module = ''
    signature%prefix = ''
    signature%arguments = ' '
    signature%result = ''
    signature%declarations = NL
    returned = ''
    position = 1
    do
      call skip_spaces(code, position)
      start = position
      word = next_word(code, position)
      select case (word)
      case ('pure', 'impure', 'elemental', 'recursive', 'non_recursive', 'module')
        signature%prefix = signature%prefix//word//' '
      case ('integer', 'real', 'logical', 'complex', 'character', 'type', 'class', 'double')
        if (word == 'double') word = next_word(code, position)
        call skip_spaces(code, position)
        if (position > len(code)) return
        if (code(position:position) == '(') call balanced(code, position, inner, message)
        returned = code(start:position - 1)
        signature%prefix = signature%prefix//trim(returned)//' '
      case ('subroutine', 'function'); exit
      case default; return
      end select
    end do
    signature%is_function = word == 'function'
    if (len(returned) > 0 .and. .not. signature%is_function) return
    if (position <= len(code)) then
      if (code(position:position) /= ' ') return
    end if
    signature%name = next_word(code, position)
    if (.not. is_identifier(signature%name)) return
    call skip_spaces(code, position)
    if (position <= len(code)) then
      if (code(position:position) /= '(') return
      call balanced(code, position, inner, message)
      if (len(message) > 0) return
      signature%arguments = ' '//words_of(to_lower(strip_blanks(inner)))//' '
    end if
    read_procedure = .true.
    if (.not. signature%is_function) return
    signature%result = signature%name
    do while (position <= len(code))
      word = next_word(code, position)
      call skip_spaces(code, position)
      if (position > len(code) .or. len(word) == 0) exit
      if (code(position:position) /= '(') cycle
      call balanced(code, position, inner, message)
      if (word == 'result') signature%result = to_lower(strip_blanks(inner))
    end do
    if (len(returned) > 0) signature%declarations = NL//signature%result//'='//normalized_type(returned)//'||'//NL
  end function read_procedure

  !> Si `code` declara un argumento o el resultado, lo anota en la firma.
  subroutine record_argument(code, signature)
    character(len=*), intent(in) :: code
    type(procedure_t), intent(inout) :: signature
    character(len=:), allocatable :: left, names, item, name, base, attributes, attribute, shape, own
    character(len=*), parameter :: KNOWN = 'allocatable pointer target optional value contiguous intent('
    integer :: colons, position, parenthesis, i, finish

    colons = index(code, '::')
    if (colons == 0) return
    left = code(:colons - 1)
    names = code(colons + 2:)
    position = 1
    base = normalized_type(next_part(left, position))
    shape = ''
    own = ' '
    do while (position <= len(left))
      attribute = to_lower(strip_blanks(next_part(left, position)))
      if (index(attribute, 'dimension(') == 1) then
        shape = attribute(10:)
      else
        own = own//attribute//' '
      end if
    end do
    ! En un orden fijo, para que dos declaraciones iguales se escriban igual.
    attributes = ''
    i = 1
    do while (i <= len(KNOWN))
      finish = i + index(KNOWN(i:)//' ', ' ') - 2
      parenthesis = index(own, ' '//KNOWN(i:finish))
      if (parenthesis > 0) then
        item = own(parenthesis + 1:)
        attributes = attributes//', '//item(:index(item, ' ') - 1)
      end if
      i = finish + 2
    end do
    position = 1
    do while (position <= len(names))
      item = to_lower(strip_blanks(next_part(names, position)))
      parenthesis = scan(item, '(=')
      name = item
      if (parenthesis > 0) name = item(:parenthesis - 1)
      if (index(signature%arguments, ' '//name//' ') == 0 .and. name /= signature%result) cycle
      if (index(signature%declarations, NL//name//'=') > 0) cycle
      left = shape
      if (parenthesis > 0) then
        if (item(parenthesis:parenthesis) == '(') left = item(parenthesis:)
      end if
      signature%declarations = signature%declarations//name//'='//base//'|'//attributes//'|'//left//NL
    end do
  end subroutine record_argument

  !> integer(kind = 4) -> integer(4), character(:) -> character(len=:)
  function normalized_type(text) result(normal)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: normal
    normal = to_lower(strip_blanks(text))
    if (index(normal, '(kind=') > 0) normal = normal(:index(normal, '(kind='))//normal(index(normal, '(kind=') + 6:)
    if (index(normal, 'character(') == 1 .and. index(normal, '=') == 0) normal = 'character(len='//normal(11:)
    if (normal == 'doubleprecision') normal = 'double precision'
  end function normalized_type

  ! ---- recorrido de un archivo ----

  subroutine scan_source(self, file, text)
    class(project_t), intent(inout) :: self
    character(len=*), intent(in) :: file, text
    character(len=:), allocatable :: raw, code, indent, first, second, module, message
    type(header_t) :: header
    type(procedure_t) :: signature
    integer :: position, line_number, line, cursor, current_type, current_procedure, interfaces
    logical :: bindings

    module = file            ! un programa no tiene un módulo que compartir
    position = 1
    line_number = 0
    current_type = 0         ! el tipo abierto
    current_procedure = 0    ! el último procedimiento abierto
    interfaces = 0
    bindings = .false.
    do while (position <= len(text))
      line = line_number + 1
      call next_statement(text, position, line_number, raw, code, indent)
      cursor = 1
      first = next_word(code, cursor)
      if (len(first) == 0) cycle
      second = next_word(code, cursor)
      if (first == 'end' .and. len(second) > 0) first = 'end'//second

      if (current_type > 0) then
        if (first == 'endtype') then
          current_type = 0
        else if (self%types(current_type)%interface) then
          if (first == 'end' .or. first == 'endsubroutine' .or. first == 'endfunction') then
            current_procedure = 0
          else if (read_procedure(code, signature)) then
            signature%owner = current_type
            signature%line = line
            signature%module = module
            signature%file = file
            call self%add_procedure(signature)
            current_procedure = self%procedure_count
          else if (current_procedure > 0) then
            call record_argument(code, self%procedures(current_procedure))
          end if
        else if (first == 'contains') then
          bindings = .true.
        else if (bindings) then
          if (first == 'procedure') call record_bindings(code, self%types(current_type)%bindings)
        else
          call record_components(code, self%types(current_type)%components)
        end if
        cycle
      end if

      if (first == 'interface' .or. (first == 'abstract' .and. second == 'interface')) then
        interfaces = interfaces + 1
      else if (first == 'endinterface') then
        interfaces = max(interfaces - 1, 0)
      else if (interfaces > 0) then
        cycle
      else if (first == 'module' .and. is_identifier(second) .and. index(' procedure subroutine function pure recursive '// &
               'elemental impure integer real logical character type class complex ', ' '//second//' ') == 0) then
        module = second
      else if (first == 'submodule') then
        module = second      ! `submodule (base:otro) nombre`: es parte de base
      else if (first == 'use') then
        call self%add_import(code, module)
      else if (read_type_header(code, header, message)) then
        call self%add_type(header, module, file, line)
        current_type = self%type_count
        current_procedure = 0
        bindings = .false.
      else if (first == 'entity' .and. is_identifier(second) .and. trim(adjustl(code)) == 'entity '//second) then
        ! `entity tabla` genera `tabla_entity` con su register_tabla(app): se registra aquí porque el .f90 aún no existe.
        signature = procedure_t(name='register_'//second, prefix='', arguments=' app ', result='', declarations=NL, &
                                file=file, module=second//'_entity')
        signature%line = line
        call self%add_procedure(signature)
        current_procedure = 0
      else if (index(first, 'end') /= 1 .and. read_procedure(code, signature)) then
        signature%line = line
        signature%module = module
        signature%file = file
        call self%add_procedure(signature)
        current_procedure = self%procedure_count
      else if (current_procedure > 0) then
        call record_argument(code, self%procedures(current_procedure))
      end if
    end do
  end subroutine scan_source

  subroutine add_type(self, header, module, file, line)
    class(project_t), intent(inout) :: self
    type(header_t), intent(in) :: header
    character(len=*), intent(in) :: module, file
    integer, intent(in) :: line
    type(type_t), allocatable :: grown(:)
    integer :: i

    if (.not. allocated(self%types)) allocate (self%types(64))
    if (self%type_count == size(self%types)) then
      allocate (grown(2 * self%type_count))
      do i = 1, self%type_count
        grown(i) = self%types(i)
      end do
      call move_alloc(grown, self%types)
    end if
    self%type_count = self%type_count + 1
    associate (item => self%types(self%type_count))
      item%name = header%name
      item%module = module
      item%file = file
      item%line = line
      item%parent = header%parent
      item%contracts = header%contracts
      item%interface = header%interface
      item%sealed = header%sealed
      item%abstract = header%abstract .or. header%interface
      item%bindings = NL
      item%components = NL
    end associate
  end subroutine add_type

  subroutine add_procedure(self, signature)
    class(project_t), intent(inout) :: self
    type(procedure_t), intent(in) :: signature
    type(procedure_t), allocatable :: grown(:)
    integer :: i

    if (.not. allocated(self%procedures)) allocate (self%procedures(256))
    if (self%procedure_count == size(self%procedures)) then
      allocate (grown(2 * self%procedure_count))
      do i = 1, self%procedure_count
        grown(i) = self%procedures(i)
      end do
      call move_alloc(grown, self%procedures)
    end if
    self%procedure_count = self%procedure_count + 1
    self%procedures(self%procedure_count) = signature
  end subroutine add_procedure

  !> `use, intrinsic :: modulo, only: a, b => c`
  subroutine add_import(self, code, module)
    class(project_t), intent(inout) :: self
    character(len=*), intent(in) :: code, module
    type(import_t), allocatable :: grown(:)
    character(len=:), allocatable :: rest, item
    integer :: position, start, arrow, i

    start = index(code, '::')
    if (start > 0) then
      start = start + 2
    else
      start = index(to_lower(code), 'use') + 3
    end if
    if (.not. allocated(self%imports)) allocate (self%imports(128))
    if (self%import_count == size(self%imports)) then
      allocate (grown(2 * self%import_count))
      do i = 1, self%import_count
        grown(i) = self%imports(i)
      end do
      call move_alloc(grown, self%imports)
    end if
    self%import_count = self%import_count + 1
    associate (import => self%imports(self%import_count))
      import%into = module
      import%from = next_word(code, start)
      import%only = .false.
      import%names = NL
      call skip_spaces(code, start)
      rest = to_lower(strip_blanks(code(min(start + 1, len(code) + 1):)))
      if (index(rest, 'only:') == 1) then
        import%only = .true.
        rest = rest(6:)
      end if
      position = 1
      do while (position <= len(rest))
        item = next_part(rest, position)
        arrow = index(item, '=>')
        if (arrow > 0) then
          import%names = import%names//item(:arrow - 1)//'='//item(arrow + 2:)//NL
        else
          import%names = import%names//item//'='//item//NL
        end if
      end do
    end associate
  end subroutine add_import

  !> `procedure, public :: a, b => c`
  subroutine record_bindings(code, bindings)
    character(len=*), intent(in) :: code
    character(len=:), allocatable, intent(inout) :: bindings
    character(len=:), allocatable :: names, item, left
    integer :: position, colons, arrow

    colons = index(code, '::')
    left = ''
    if (colons > 0) then
      left = to_lower(strip_blanks(code(:colons - 1)))
      names = to_lower(strip_blanks(code(colons + 2:)))
    else
      position = 1
      if (next_word(code, position) /= 'procedure') return
      names = to_lower(strip_blanks(code(position:)))
    end if
    if (index(left//',', ',deferred,') > 0) return
    position = 1
    do while (position <= len(names))
      item = next_part(names, position)
      arrow = index(item, '=>')
      if (index(left//',', ',nopass,') > 0) then
        if (arrow > 0) item = item(:arrow - 1)
        bindings = bindings//item//'=!nopass'//NL
      else if (index(left, ',pass(') > 0) then
        if (arrow > 0) item = item(:arrow - 1)
        bindings = bindings//item//'='//NL       ! la firma no se compara: self no es el primero
      else if (arrow > 0) then
        bindings = bindings//item(:arrow - 1)//'='//item(arrow + 2:)//NL
      else
        bindings = bindings//item//'='//item//NL
      end if
    end do
  end subroutine record_bindings

  subroutine record_components(code, components)
    character(len=*), intent(in) :: code
    character(len=:), allocatable, intent(inout) :: components
    character(len=:), allocatable :: base, names, item
    integer :: position, colons, cut

    colons = index(code, '::')
    if (colons == 0) return
    position = 1
    base = normalized_type(next_part(code(:colons - 1), position))
    if (index(base, 'type(') /= 1 .and. index(base, 'class(') /= 1) return
    base = base(index(base, '(') + 1:len(base) - 1)
    names = to_lower(strip_blanks(code(colons + 2:)))
    position = 1
    do while (position <= len(names))
      item = next_part(names, position)
      cut = scan(item, '(=')
      if (cut > 0) item = item(:cut - 1)
      components = components//item//'='//base//NL
    end do
  end subroutine record_components

  ! ---- preguntas ----

  !> El tipo que `name` nombra dentro de `module`, siguiendo sus `use`. 0 si no se conoce.
  recursive integer function find(self, name, module, depth) result(found)
    class(project_t), intent(in) :: self
    character(len=*), intent(in) :: name, module
    integer, intent(in), optional :: depth
    character(len=:), allocatable :: original
    integer :: i, level

    level = 0
    if (present(depth)) level = depth
    do i = 1, self%type_count
      if (self%types(i)%module /= module) cycle
      if (to_lower(self%types(i)%name) /= name) cycle
      found = i
      return
    end do
    found = 0
    if (level > MAX_DEPTH) return
    do i = 1, self%import_count
      if (self%imports(i)%into /= module .or. self%imports(i)%from == module) cycle
      original = value_of(self%imports(i)%names, name)
      if (len(original) == 0) then
        if (self%imports(i)%only) cycle
        original = name
      end if
      found = self%find(original, self%imports(i)%from, level + 1)
      if (found > 0) return
    end do
  end function find

  !> El tipo del componente `name`, propio o heredado.
  integer function component_type(self, owner, name) result(found)
    class(project_t), intent(in) :: self
    integer, intent(in) :: owner
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: declared
    integer :: current, depth
    found = 0
    current = owner
    do depth = 1, MAX_DEPTH
      if (current == 0) return
      declared = value_of(self%types(current)%components, name)
      if (len(declared) > 0) then
        found = self%find(declared, self%types(current)%module)
        return
      end if
      current = parent_of(self, current)
    end do
  end function component_type

  logical function is_sealed(self, item)
    class(project_t), intent(in) :: self
    integer, intent(in) :: item
    is_sealed = self%types(item)%sealed
  end function is_sealed

  logical function is_interface(self, item)
    class(project_t), intent(in) :: self
    integer, intent(in) :: item
    is_interface = self%types(item)%interface
  end function is_interface

  function type_name(self, item) result(name)
    class(project_t), intent(in) :: self
    integer, intent(in) :: item
    character(len=:), allocatable :: name
    name = self%types(item)%name
  end function type_name

  !> El padre en Fortran: el de extends o, si no hay, la primera interfaz de implements.
  integer function parent_of(self, item) result(parent)
    class(project_t), intent(in) :: self
    integer, intent(in) :: item
    character(len=:), allocatable :: name
    integer :: position
    name = self%types(item)%parent
    if (len(name) == 0) then
      position = 1
      name = next_word(self%types(item)%contracts, position)
    end if
    parent = 0
    if (len(name) > 0) parent = self%find(name, self%types(item)%module)
  end function parent_of

  !> ¿Es `item` el tipo `ancestor`, o desciende de él?
  logical function descends(self, item, ancestor)
    class(project_t), intent(in) :: self
    integer, intent(in) :: item, ancestor
    integer :: current, depth
    descends = .false.
    current = item
    do depth = 1, MAX_DEPTH
      if (current == 0) return
      if (current == ancestor) then
        descends = .true.
        return
      end if
      current = parent_of(self, current)
    end do
  end function descends

  !> Los tipos que una variable `class(ancestor)` puede tener: los que no son abstractos.
  subroutine concrete_cases(self, ancestor, cases)
    class(project_t), intent(in) :: self
    integer, intent(in) :: ancestor
    integer, allocatable, intent(out) :: cases(:)
    integer :: i, count
    allocate (cases(self%type_count))
    count = 0
    do i = 1, self%type_count
      if (self%types(i)%abstract) cycle
      if (.not. self%descends(i, ancestor)) cycle
      count = count + 1
      cases(count) = i
    end do
    cases = cases(:count)
  end subroutine concrete_cases

  ! ---- comprobaciones ----

  !> Comprueba los tipos declarados en `file`. `error` vuelve vacío, o con "archivo:línea: mensaje".
  subroutine check(self, file, error)
    class(project_t), intent(in) :: self
    character(len=*), intent(in) :: file
    character(len=:), allocatable, intent(out) :: error
    character(len=:), allocatable :: name, message
    integer :: i, parent, position, contract, line

    error = ''
    do i = 1, self%type_count
      if (self%types(i)%file /= file) cycle
      line = self%types(i)%line
      message = ''
      if (len(self%types(i)%parent) > 0) then
        parent = self%find(self%types(i)%parent, self%types(i)%module)
        if (parent > 0) then
          if (self%types(parent)%sealed .and. self%types(parent)%module /= self%types(i)%module) &
            message = self%types(parent)%name//' es sealed: solo se puede extender en su módulo, '//self%types(parent)%module
          if (self%types(parent)%interface .and. .not. self%types(i)%interface) &
            message = self%types(parent)%name//' es una interfaz: usa implements('//self%types(parent)%name//')'
          if (self%types(i)%interface .and. .not. self%types(parent)%interface) &
            message = 'una interfaz solo puede extender otra interfaz, y '//self%types(parent)%name//' no lo es'
        end if
      end if
      position = 1
      do while (len(message) == 0)
        name = next_word(self%types(i)%contracts, position)
        if (len(name) == 0) exit
        contract = self%find(name, self%types(i)%module)
        if (contract == 0) then
          message = 'no se conoce la interfaz '//name//': falta un use, o corre forge build desde la raíz del proyecto'
        else if (.not. self%types(contract)%interface) then
          message = name//' no es una interfaz: se declara type, interface :: '//name
        else if (self%types(contract)%sealed .and. self%types(contract)%module /= self%types(i)%module) then
          message = self%types(contract)%name//' es sealed: solo se puede implementar en su módulo, '// &
                    self%types(contract)%module
        else
          call self%check_contract(i, contract, line, message)
        end if
      end do
      if (len(message) > 0) then
        error = file//':'//number_text(line)//': '//message
        return
      end if
    end do
  end subroutine check

  !> ¿Tiene el tipo `item` cada procedimiento de `contract`, y de las interfaces que esta extiende?
  subroutine check_contract(self, item, contract, line, message)
    class(project_t), intent(in) :: self
    integer, intent(in) :: item, contract
    integer, intent(inout) :: line
    character(len=:), allocatable, intent(inout) :: message
    character(len=:), allocatable :: target
    integer :: i, j, current, owner, depth
    logical :: complete

    current = contract
    do depth = 1, MAX_DEPTH
      if (current == 0) return
      do i = 1, self%procedure_count
        if (self%procedures(i)%owner /= current) cycle
        call find_binding(self, item, self%procedures(i)%name, target, owner, complete)
        if (owner == 0) then
          if (self%types(item)%abstract .or. .not. complete) cycle
          message = self%types(item)%name//' no cumple '//self%types(contract)%name//': falta '// &
                    self%procedures(i)%name//'('//listed(self%procedures(i)%arguments)//')'
          return
        end if
        if (target == '!nopass') then
          message = self%types(item)%name//' no cumple '//self%types(contract)%name//': '//self%procedures(i)%name// &
                    ' no puede ser nopass'
          return
        end if
        do j = 1, self%procedure_count
          if (self%procedures(j)%owner /= 0 .or. self%procedures(j)%name /= target) cycle
          if (self%procedures(j)%module /= self%types(owner)%module) cycle
          call self%check_signature(i, j, message)
          if (len(message) > 0) then
            message = target//' no cumple '//self%types(contract)%name//'%'//self%procedures(i)%name//': '//message
            if (self%types(owner)%file == self%types(item)%file) line = self%procedures(j)%line
            return
          end if
          exit
        end do
      end do
      if (len(self%types(current)%parent) == 0) return
      current = self%find(self%types(current)%parent, self%types(current)%module)
    end do
  end subroutine check_contract

  !> `complete` es falso si algún ancestro no se conoce: entonces no se puede afirmar que algo falte.
  subroutine find_binding(self, item, name, target, owner, complete)
    class(project_t), intent(in) :: self
    integer, intent(in) :: item
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: target
    integer, intent(out) :: owner
    logical, intent(out) :: complete
    integer :: current, depth

    target = ''
    owner = 0
    complete = .true.
    current = item
    do depth = 1, MAX_DEPTH
      if (index(self%types(current)%bindings, NL//name//'=') > 0) then
        target = value_of(self%types(current)%bindings, name)
        owner = current
        return
      end if
      if (len(self%types(current)%parent) == 0) return
      current = self%find(self%types(current)%parent, self%types(current)%module)
      if (current == 0) then
        complete = .false.
        return
      end if
    end do
  end subroutine find_binding

  subroutine check_signature(self, expected, actual, message)
    class(project_t), intent(in) :: self
    integer, intent(in) :: expected, actual
    character(len=:), allocatable, intent(inout) :: message
    character(len=:), allocatable :: name, own_name, wanted, given, own_result
    integer :: position, own_position

    associate (contract => self%procedures(expected), own => self%procedures(actual))
      if (contract%is_function .neqv. own%is_function) then
        message = 'debe ser una subroutine'
        if (contract%is_function) message = 'debe ser una función'
        return
      end if
      position = 1
      own_position = 1
      name = next_word(own%arguments, own_position)              ! self
      if (index(contract%arguments, ' self ') == 1) name = next_word(contract%arguments, position)
      do
        name = next_word(contract%arguments, position)
        own_name = next_word(own%arguments, own_position)
        if (len(name) == 0 .and. len(own_name) == 0) exit
        if (len(name) == 0 .or. len(own_name) == 0) then
          message = 'sus argumentos deben ser self, '//listed(contract%arguments)
          return
        end if
        if (name /= own_name) then
          message = 'el argumento '//own_name//' debe llamarse '//name
          return
        end if
        wanted = value_of(contract%declarations, name)
        given = value_of(own%declarations, name)
        if (len(wanted) == 0 .or. len(given) == 0 .or. wanted == given) cycle
        message = name//' debe ser '//readable(wanted)//', y es '//readable(given)
        return
      end do
      if (.not. contract%is_function) return
      own_result = own%result
      wanted = value_of(contract%declarations, contract%result)
      given = value_of(own%declarations, own_result)
      if (len(wanted) > 0 .and. len(given) > 0 .and. wanted /= given) &
        message = 'debe devolver '//readable(wanted)//', y devuelve '//readable(given)
    end associate
  end subroutine check_signature

  ! ---- utilidades de texto ----

  !> El valor de `name` en una lista de "nombre=valor" por línea; vacío si no está.
  function value_of(list, name) result(value)
    character(len=*), intent(in) :: list, name
    character(len=:), allocatable :: value
    integer :: start
    value = ''
    start = index(list, NL//name//'=')
    if (start == 0) return
    start = start + len(name) + 2
    value = list(start:start + index(list(start:), NL) - 2)
  end function value_of

  !> "real(real64)|, intent(in)|(:)" -> "real(real64), intent(in), dimension(:)"
  function readable(declaration) result(text)
    character(len=*), intent(in) :: declaration
    character(len=:), allocatable :: text
    integer :: first, last
    first = index(declaration, '|')
    last = index(declaration, '|', back=.true.)
    text = declaration(:first - 1)//declaration(first + 1:last - 1)
    if (last < len(declaration)) text = text//', dimension'//declaration(last + 1:)
  end function readable

  !> " a b " -> "a, b"
  function listed(names) result(text)
    character(len=*), intent(in) :: names
    character(len=:), allocatable :: text, name
    integer :: position
    text = ''
    position = 1
    do
      name = next_word(names, position)
      if (len(name) == 0) return
      if (len(text) > 0) text = text//', '
      text = text//name
    end do
  end function listed

  !> "a,b" -> "a b"
  function words_of(list) result(text)
    character(len=*), intent(in) :: list
    character(len=:), allocatable :: text
    integer :: i
    text = list
    do i = 1, len(text)
      if (text(i:i) == ',') text(i:i) = ' '
    end do
  end function words_of

  function strip_blanks(text) result(compact)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: compact
    integer :: i
    compact = ''
    do i = 1, len(text)
      if (text(i:i) /= ' ') compact = compact//text(i:i)
    end do
  end function strip_blanks

  ! ---- lo que una app compone ----

  !> `modulo=procedimiento`, uno por línea y ordenados, de cada `register_x(app)` bajo `directory`.
  function registrations(self, directory) result(lines)
    class(project_t), intent(in) :: self
    character(len=*), intent(in) :: directory
    character(len=:), allocatable :: lines
    integer :: i

    lines = ''
    do i = 1, self%procedure_count
      associate (item => self%procedures(i))
        if (item%owner /= 0 .or. item%is_function) cycle
        if (index(item%name, 'register_') /= 1 .or. item%arguments /= ' app ') cycle
        if (.not. under(item%file, directory)) cycle
        call insert_sorted(lines, item%module//'='//item%name)
      end associate
    end do
  end function registrations

  !> `modulo=tipo`, ordenados, de cada tipo concreto bajo `directory` que extiende `service_t`, directo o no.
  function services(self, directory) result(lines)
    class(project_t), intent(in) :: self
    character(len=*), intent(in) :: directory
    character(len=:), allocatable :: lines
    integer :: i, current, depth
    logical :: is_service

    lines = ''
    do i = 1, self%type_count
      if (self%types(i)%abstract .or. .not. under(self%types(i)%file, directory)) cycle
      is_service = .false.
      current = i
      do depth = 1, MAX_DEPTH
        if (current == 0) exit
        if (self%types(current)%parent == 'service_t') then
          is_service = .true.
          exit
        end if
        current = parent_of(self, current)
      end do
      if (is_service) call insert_sorted(lines, self%types(i)%module//'='//to_lower(self%types(i)%name))
    end do
  end function services

  !> ¿Está `file` bajo `directory`? Sin directorio, todo lo está.
  pure logical function under(file, directory)
    character(len=*), intent(in) :: file, directory
    under = len(directory) == 0
    if (.not. under) under = index(file, directory//'/') == 1
  end function under

  !> Agrega una línea a una lista ordenada. Mismo orden en cualquier máquina: `--check` depende de eso.
  subroutine insert_sorted(lines, entry)
    character(len=:), allocatable, intent(inout) :: lines
    character(len=*), intent(in) :: entry
    integer :: start, finish

    start = 1
    do while (start <= len(lines))
      finish = start + index(lines(start:), NL) - 2
      if (lines(start:finish) == entry) return          ! ya está
      if (lgt(lines(start:finish), entry)) exit
      start = finish + 2
    end do
    lines = lines(:start - 1)//entry//NL//lines(start:)
  end subroutine insert_sorted

end module forge_types
