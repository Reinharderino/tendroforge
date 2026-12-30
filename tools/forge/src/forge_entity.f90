!> El bloque `entity` de un .f90f: declara qué expone la app de una tabla y se traduce a un módulo
!> Fortran completo (`<tabla>_entity`) que solo usa la API pública de TendroForge.
!>
!>     entity productos
!>       path('/api/productos')
!>       list   permission('productos.ver') page(20, 100)
!>       create permission('productos.editar')
!>       filter(categoria_id, activo)
!>       hook(validate)
!>     end entity productos
!>
!> Las columnas, sus tipos y lo que admite nulos salen de `schema.snapshot`: aquí no se repiten. Todo lo
!> que se pueda saber al traducir (una columna mal escrita, un `create` que nunca podría funcionar) es un
!> error con su línea, no una sorpresa en producción.
module forge_entity
  use forge_schema, only: schema_t, table_info_t
  use forge_text, only: IDENTIFIER_CHARACTERS, NL, balanced, emit, is_identifier, next_part, next_statement, next_word, &
                        number_text, skip_spaces, to_lower
  implicit none
  private
  public :: is_entity, translate_entity, ENTITY_WORDS

  integer, parameter :: OP_LIST = 1, OP_SHOW = 2, OP_CREATE = 3, OP_UPDATE = 4, OP_DELETE = 5
  character(len=*), parameter :: OPERATIONS(5) = [character(len=6) :: 'list', 'show', 'create', 'update', 'delete']
  integer, parameter :: HOOK_VALIDATE = 1, HOOK_CREATE = 2, HOOK_UPDATE = 3, HOOK_DELETE = 4
  character(len=*), parameter :: HOOKS(4) = &
    [character(len=13) :: 'validate', 'before_create', 'before_update', 'before_delete']

  !> Las palabras de esta parte del lenguaje. docs/GLOSARIO.md debe documentarlas todas: lo exige
  !> test_glossary.
  character(len=*), parameter :: ENTITY_WORDS = 'entity path list show create update delete permission public '// &
    'authenticated page filter search order_by descending ascending readonly hidden audit hook validate before_create '// &
    'before_update before_delete'

  !> Nombres que el módulo generado ya usa: una tabla que se llame igual no compilaría.
  character(len=*), parameter :: RESERVED = ' app affected audit body changes db_begin db_commit db_delete db_fetch '// &
    'db_insert db_rollback db_update error fail find_row i ilike init_ items json json_add key key_text like_pattern '// &
    'limit load_row load_timestamp load_value offset query read_field read_filter read_key read_object read_page '// &
    'read_row ready request respond_error response result row row_json search_text seen set_value to_text list_rows '// &
    'show_row create_row update_row delete_row int64 real64 tendroforge '

  integer, parameter :: MAX_TABLE_NAME = 40   !< los nombres generados deben caber en 63 caracteres
  integer, parameter :: MAX_COLUMN_NAME = 60
  integer, parameter :: MAX_SELECT = 16       !< límite de query%select
  integer, parameter :: DEFAULT_PAGE = 20, DEFAULT_MAX_PAGE = 100

  type :: operation_t
    logical :: declared = .false.
    !> Argumento `permission=` ya escrito en Fortran; vacío si la operación es pública.
    character(len=:), allocatable :: access
  end type operation_t

  type :: entity_t
    character(len=:), allocatable :: name, path
    type(table_info_t) :: table
    type(operation_t) :: operations(5)
    logical :: hooks(4) = .false.
    logical :: audited = .false.
    integer :: page_size = DEFAULT_PAGE, max_page_size = DEFAULT_MAX_PAGE
    integer :: key = 0
    logical, allocatable :: filtered(:), searched(:), read_only(:), hidden(:)
    integer, allocatable :: ordered(:)     !< columnas en orden de aparición
    logical, allocatable :: descending(:)
    integer :: order_count = 0
  end type entity_t

contains

  !> `entity nombre`, sin nada más: ninguna sentencia de Fortran tiene esa forma.
  logical function is_entity(code)
    character(len=*), intent(in) :: code
    integer :: position
    is_entity = .false.
    position = 1
    if (next_word(code, position) /= 'entity') return
    if (position > len(code)) return
    if (code(position:position) /= ' ') return
    is_entity = is_identifier(trim(adjustl(code(position:))))
  end function is_entity

  !> `position` apunta tras la sentencia `header` y queda tras `end entity`. Si algo falla, `message`
  !> trae el problema y `error_line` la línea.
  subroutine translate_entity(input, position, line_number, header, schema, generated, message, error_line)
    character(len=*), intent(in) :: input, header
    integer, intent(inout) :: position, line_number
    type(schema_t), intent(in) :: schema
    character(len=:), allocatable, intent(out) :: generated, message
    integer, intent(out) :: error_line
    type(entity_t) :: entity
    character(len=:), allocatable :: raw, code, indent, word
    integer :: header_line, cursor, columns

    generated = ''
    message = ''
    header_line = line_number
    error_line = header_line
    cursor = index(to_lower(header), 'entity') + len('entity')
    entity%name = next_word(header, cursor)
    call find_table(schema, entity, message)
    if (len(message) > 0) return
    columns = size(entity%table%columns)
    allocate (entity%filtered(columns), entity%searched(columns), entity%read_only(columns), entity%hidden(columns), &
              entity%descending(columns), source=.false.)
    allocate (entity%ordered(columns), source=0)

    do
      if (position > len(input)) then
        error_line = header_line
        message = 'falta end entity '//entity%name
        return
      end if
      error_line = line_number + 1
      call next_statement(input, position, line_number, raw, code, indent)
      if (len_trim(code) == 0) cycle
      cursor = 1
      word = next_word(code, cursor)
      if (word == 'end') then
        call check_end(code, cursor, entity%name, message)
        if (len(message) > 0) return
        exit
      end if
      call parse_statement(word, code, cursor, entity, message)
      if (len(message) > 0) return
    end do

    error_line = header_line
    call check_entity(entity, message)
    if (len(message) > 0) return
    call generate(entity, generated)
  end subroutine translate_entity

  ! ---- Lectura ----

  subroutine find_table(schema, entity, message)
    type(schema_t), intent(in) :: schema
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    integer :: table, i, keys

    message = ''
    table = schema%find(entity%name)
    if (table == 0) then
      message = 'la tabla "'//entity%name//'" no está en schema.snapshot; están: '//schema%names()
      return
    end if
    if (index(RESERVED, ' '//entity%name//' ') > 0) then
      message = 'la tabla "'//entity%name//'" tiene un nombre reservado por el código generado'
      return
    end if
    if (len(entity%name) > MAX_TABLE_NAME) then
      message = 'el nombre de la tabla supera los '//number_text(MAX_TABLE_NAME)//' caracteres'
      return
    end if
    entity%table = schema%tables(table)
    keys = 0
    do i = 1, size(entity%table%columns)
      if (.not. entity%table%columns(i)%primary_key) cycle
      keys = keys + 1
      entity%key = i
    end do
    if (keys == 1) then
      associate (key => entity%table%columns(entity%key))
        if ((key%generated .or. key%has_default) .and. index(' int int64 uuid ', ' '//key%kind//' ') > 0) return
      end associate
    end if
    message = 'la tabla "'//entity%name//'" necesita una clave primaria de una columna, entera o uuid, que genere la base'
  end subroutine find_table

  subroutine check_end(code, cursor, name, message)
    character(len=*), intent(in) :: code, name
    integer, intent(inout) :: cursor
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: closing

    message = ''
    if (next_word(code, cursor) /= 'entity') then
      message = 'se esperaba end entity '//name
      return
    end if
    closing = next_word(code, cursor)
    if (len(closing) > 0 .and. closing /= name) then
      message = 'end entity cierra "'//closing//'", pero el bloque es de "'//name//'"'
    else
      call expect_end(code, cursor, message)
    end if
  end subroutine check_end

  subroutine parse_statement(word, code, cursor, entity, message)
    character(len=*), intent(in) :: word, code
    integer, intent(inout) :: cursor
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: arguments
    integer :: operation

    message = ''
    operation = position_in(OPERATIONS, word)
    if (operation > 0) then
      call parse_operation(operation, code, cursor, entity, message)
      return
    end if
    if (word == 'audit') then
      entity%audited = .true.
      call expect_end(code, cursor, message)
      return
    end if
    select case (word)
    case ('path', 'filter', 'search', 'order_by', 'readonly', 'hidden', 'hook')
    case default
      message = 'no se entiende "'//trim(adjustl(code))//'"; se admiten path, list, show, create, update, delete, '// &
                'filter, search, order_by, readonly, hidden, audit y hook'
      return
    end select

    call skip_spaces(code, cursor)
    call balanced(code, cursor, arguments, message)
    if (len(message) > 0) return
    select case (word)
    case ('path')
      if (allocated(entity%path)) then
        message = 'path está repetido'
        return
      end if
      call parse_literal(arguments, entity%path, message)
      if (len(message) > 0) return
      if (entity%path(1:min(1, len(entity%path))) /= '/' .or. len(entity%path) < 2 .or. &
          verify(entity%path, IDENTIFIER_CHARACTERS//'/-.') /= 0) then
        message = 'path debe empezar con / y llevar solo letras, dígitos, / - _ y .'
        return
      end if
    case ('filter'); call mark_columns(arguments, entity, entity%filtered, message)
    case ('search'); call mark_columns(arguments, entity, entity%searched, message, text_only=.true.)
    case ('readonly'); call mark_columns(arguments, entity, entity%read_only, message)
    case ('hidden'); call mark_columns(arguments, entity, entity%hidden, message, may_hide=.true.)
    case ('order_by'); call parse_order(arguments, entity, message)
    case ('hook'); call parse_hooks(arguments, entity, message)
    end select
    if (len(message) == 0 .and. (word == 'filter' .or. word == 'search' .or. word == 'order_by')) then
      if (.not. entity%operations(OP_LIST)%declared) message = word//' necesita que list esté declarado antes'
    end if
    if (len(message) == 0) call expect_end(code, cursor, message)
  end subroutine parse_statement

  !> `list permission('x') page(20, 100)`: el acceso es obligatorio, para que nada quede público por olvido.
  subroutine parse_operation(operation, code, cursor, entity, message)
    integer, intent(in) :: operation
    character(len=*), intent(in) :: code
    integer, intent(inout) :: cursor
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: clause, arguments, permission, access, name
    logical :: has_access

    message = ''
    name = trim(OPERATIONS(operation))
    if (entity%operations(operation)%declared) then
      message = name//' está repetido'
      return
    end if
    has_access = .false.
    access = ''
    do
      call skip_spaces(code, cursor)
      if (cursor > len_trim(code)) exit
      clause = next_word(code, cursor)
      select case (clause)
      case ('public', 'authenticated', 'permission')
        if (has_access) then
          message = name//' admite un solo acceso: permission(...), authenticated o public'
          return
        end if
        has_access = .true.
        if (clause == 'authenticated') access = 'permission=AUTHENTICATED'
        if (clause == 'permission') then
          call balanced(code, cursor, arguments, message)
          if (len(message) == 0) call parse_literal(arguments, permission, message)
          if (len(message) > 0) return
          if (len(permission) == 0 .or. verify(permission, IDENTIFIER_CHARACTERS//'.-') /= 0) then
            message = 'el permiso solo lleva letras, dígitos, punto, guion y guion bajo'
            return
          end if
          access = "permission='"//permission//"'"
        end if
      case ('page')
        if (operation /= OP_LIST) then
          message = 'page solo vale en list'
          return
        end if
        call balanced(code, cursor, arguments, message)
        if (len(message) > 0) return
        call parse_page(arguments, entity, message)
        if (len(message) > 0) return
      case default
        message = 'no se entiende "'//trim(code(max(1, cursor - len(clause)):))//'" en '//name// &
                  '; se admiten permission(...), authenticated, public y, en list, page(...)'
        return
      end select
    end do
    if (.not. has_access) then
      message = name//" necesita un acceso: permission('...'), authenticated o public"
      return
    end if
    entity%operations(operation)%declared = .true.
    entity%operations(operation)%access = access
  end subroutine parse_operation

  subroutine parse_page(arguments, entity, message)
    character(len=*), intent(in) :: arguments
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    integer :: position, sizes(2), i, status
    character(len=:), allocatable :: part

    message = 'page espera dos enteros, el tamaño normal y el máximo, como page(20, 100)'
    position = 1
    do i = 1, 2
      if (position > len(arguments)) return
      part = trim(adjustl(next_part(arguments, position)))
      if (len(part) == 0 .or. len(part) > 6 .or. verify(part, '0123456789') /= 0) return
      read (part, *, iostat=status) sizes(i)
      if (status /= 0) return
    end do
    if (position <= len(arguments) .or. sizes(1) < 1 .or. sizes(2) < sizes(1)) return
    entity%page_size = sizes(1)
    entity%max_page_size = sizes(2)
    message = ''
  end subroutine parse_page

  subroutine mark_columns(arguments, entity, marks, message, text_only, may_hide)
    character(len=*), intent(in) :: arguments
    type(entity_t), intent(in) :: entity
    logical, intent(inout) :: marks(:)
    character(len=:), allocatable, intent(out) :: message
    logical, intent(in), optional :: text_only, may_hide
    integer :: position, column
    character(len=:), allocatable :: name

    message = ''
    position = 1
    if (len_trim(arguments) == 0) message = 'falta al menos una columna'
    do while (position <= len(arguments) .and. len(message) == 0)
      name = to_lower(trim(adjustl(next_part(arguments, position))))
      call find_column(entity, name, column, message)
      if (len(message) > 0) return
      if (present(may_hide)) then
        if (column == entity%key) message = 'la clave primaria no se puede ocultar'
      else if (entity%table%columns(column)%kind == '') then
        message = 'la columna "'//name//'" es de tipo '//entity%table%columns(column)%sql_type//', sin soporte'
      end if
      if (present(text_only)) then
        if (entity%table%columns(column)%kind /= 'text') message = 'search solo admite columnas de texto; "'//name// &
          '" es '//entity%table%columns(column)%sql_type
      end if
      marks(column) = .true.
    end do
  end subroutine mark_columns

  subroutine find_column(entity, name, column, message)
    type(entity_t), intent(in) :: entity
    character(len=*), intent(in) :: name
    integer, intent(out) :: column
    character(len=:), allocatable, intent(out) :: message
    message = ''
    column = entity%table%find(name)
    if (column == 0) message = 'la tabla no tiene la columna "'//name//'"; tiene: '//entity%table%names()
  end subroutine find_column

  subroutine parse_order(arguments, entity, message)
    character(len=*), intent(in) :: arguments
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: name, direction
    integer :: position, column

    position = 1
    name = to_lower(trim(adjustl(next_part(arguments, position))))
    call find_column(entity, name, column, message)
    if (len(message) > 0) return
    direction = 'ascending'
    if (position <= len(arguments)) direction = to_lower(trim(adjustl(arguments(position:))))
    if (direction /= 'ascending' .and. direction /= 'descending') then
      message = 'order_by acepta "descending" o "ascending" tras la columna; se recibió "'//direction//'"'
    else if (any(entity%ordered(:entity%order_count) == column)) then
      message = 'order_by repite la columna "'//name//'"'
    else
      entity%order_count = entity%order_count + 1
      entity%ordered(entity%order_count) = column
      entity%descending(entity%order_count) = direction == 'descending'
    end if
  end subroutine parse_order

  subroutine parse_hooks(arguments, entity, message)
    character(len=*), intent(in) :: arguments
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: name
    integer :: position, hook

    message = ''
    position = 1
    if (len_trim(arguments) == 0) message = 'falta al menos un gancho'
    do while (position <= len(arguments) .and. len(message) == 0)
      name = to_lower(trim(adjustl(next_part(arguments, position))))
      hook = position_in(HOOKS, name)
      if (hook == 0) then
        message = 'el gancho "'//name//'" no existe; hay validate, before_create, before_update y before_delete'
      else
        entity%hooks(hook) = .true.
      end if
    end do
  end subroutine parse_hooks

  !> Un texto entre comillas simples o dobles, sin comillas dentro.
  subroutine parse_literal(text, value, message)
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: value, message
    character(len=:), allocatable :: literal

    message = ''
    value = ''
    literal = trim(adjustl(text))
    if (len(literal) >= 2) then
      if (index('"''', literal(1:1)) > 0 .and. literal(len(literal):) == literal(1:1)) then
        value = literal(2:len(literal) - 1)
        if (scan(value, '"''') == 0) return
      end if
    end if
    message = 'se esperaba un texto entre comillas, y se recibió '//literal
  end subroutine parse_literal

  subroutine expect_end(code, cursor, message)
    character(len=*), intent(in) :: code
    integer, intent(inout) :: cursor
    character(len=:), allocatable, intent(out) :: message
    message = ''
    call skip_spaces(code, cursor)
    if (cursor <= len_trim(code)) message = 'sobra "'//trim(code(cursor:))//'"'
  end subroutine expect_end

  pure integer function position_in(words, word)
    character(len=*), intent(in) :: words(:), word
    integer :: i
    position_in = 0
    do i = 1, size(words)
      if (words(i) == word .and. len(word) > 0) position_in = i
    end do
  end function position_in

  ! ---- Comprobaciones del bloque completo ----

  subroutine check_entity(entity, message)
    type(entity_t), intent(in) :: entity
    character(len=:), allocatable, intent(out) :: message
    integer :: i
    logical :: writable

    message = ''
    if (.not. allocated(entity%path)) then
      message = "falta path('/...')"
      return
    end if
    if (.not. any(entity%operations%declared)) then
      message = 'no declara ninguna operación: list, show, create, update o delete'
      return
    end if
    do i = 1, size(entity%table%columns)
      associate (column => entity%table%columns(i))
        if (column%kind == '' .and. .not. entity%hidden(i)) then
          message = 'la columna "'//column%name//'" es de tipo '//column%sql_type//', sin soporte; decláralo con hidden('// &
                    column%name//')'
          return
        end if
        if (len(column%name) > MAX_COLUMN_NAME) then
          message = 'el nombre de la columna "'//column%name//'" es demasiado largo'
          return
        end if
        if (entity%hidden(i) .and. (entity%filtered(i) .or. entity%searched(i))) then
          message = 'la columna "'//column%name//'" está oculta: filtrar por ella la revelaría'
          return
        end if
        if (entity%filtered(i) .and. index(' q limit offset ', ' '//column%name//' ') > 0) then
          message = 'el filtro "'//column%name//'" choca con el parámetro del mismo nombre de list'
          return
        end if
        writable = .not. (entity%hidden(i) .or. entity%read_only(i))
        if (entity%operations(OP_CREATE)%declared .and. column%not_null .and. .not. column%has_default .and. &
            .not. column%generated .and. .not. writable .and. .not. entity%hooks(HOOK_CREATE)) then
          message = 'create nunca podría funcionar: "'//column%name//'" es obligatoria y no se puede escribir. '// &
                    'Dale un DEFAULT en la base o asígnala en hook(before_create)'
          return
        end if
      end associate
    end do
    if (entity%hooks(HOOK_VALIDATE) .and. .not. (entity%operations(OP_CREATE)%declared .or. &
                                                 entity%operations(OP_UPDATE)%declared)) then
      message = 'hook(validate) no se usaría: falta create o update'
    else if (entity%hooks(HOOK_CREATE) .and. .not. entity%operations(OP_CREATE)%declared) then
      message = 'hook(before_create) no se usaría: falta create'
    else if (entity%hooks(HOOK_UPDATE) .and. .not. entity%operations(OP_UPDATE)%declared) then
      message = 'hook(before_update) no se usaría: falta update'
    else if (entity%hooks(HOOK_DELETE) .and. .not. entity%operations(OP_DELETE)%declared) then
      message = 'hook(before_delete) no se usaría: falta delete'
    else if (entity%audited .and. .not. any(entity%operations(OP_CREATE:)%declared)) then
      message = 'audit no registraría nada: falta create, update o delete'
    end if
  end subroutine check_entity

  ! ---- Generación ----

  !> `init` y `column` son de table_t: una columna con ese nombre lleva un guion bajo al final.
  pure function component(name) result(text)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text
    text = name
    if (name == 'init' .or. name == 'column') text = name//'_'
  end function component

  pure function fortran_type(kind) result(text)
    character(len=*), intent(in) :: kind
    character(len=:), allocatable :: text
    select case (kind)
    case ('int'); text = 'integer'
    case ('int64'); text = 'integer(int64)'
    case ('real'); text = 'real(real64)'
    case ('logical'); text = 'logical'
    case default; text = 'character(len=:)'
    end select
  end function fortran_type

  subroutine generate(entity, output)
    type(entity_t), intent(in) :: entity
    character(len=:), allocatable, intent(out) :: output
    character(len=:), allocatable :: name, key, key_kind, kinds
    logical :: writes, creates, updates, deletes, shows, lists, finds, transactional
    integer :: i, columns

    output = ''
    name = entity%name
    columns = size(entity%table%columns)
    key = component(entity%table%columns(entity%key)%name)
    key_kind = fortran_type(entity%table%columns(entity%key)%kind)
    lists = entity%operations(OP_LIST)%declared
    shows = entity%operations(OP_SHOW)%declared
    creates = entity%operations(OP_CREATE)%declared
    updates = entity%operations(OP_UPDATE)%declared
    deletes = entity%operations(OP_DELETE)%declared
    writes = creates .or. updates
    finds = shows .or. writes .or. entity%hooks(HOOK_DELETE)
    transactional = any(entity%hooks(HOOK_CREATE:))

    call put(0, 'module '//name//'_entity')
    kinds = ''
    if (uses_kind('int64')) kinds = 'int64'
    if (uses_kind('real')) kinds = join(kinds, 'real64')
    if (len(kinds) > 0) call put(1, 'use, intrinsic :: iso_fortran_env, only: '//kinds)
    call put_uses()
    call put(1, 'implicit none')
    call put(1, 'private')
    call put(1, 'public :: '//name//', '//name//'_t, '//name//'_row_t, init_'//name//', register_'//name)
    do i = 1, size(HOOKS)
      if (entity%hooks(i)) call put(1, 'public :: '//name//'_'//trim(HOOKS(i)))
    end do
    call blank()
    call put(1, '!> La tabla, para consultas: from('//name//')%where(p => p%'//key//' == ...)')
    call put(1, 'type, extends(table_t) :: '//name//'_t')
    do i = 1, columns
      if (known(i)) call put(2, 'type(column_t) :: '//component(entity%table%columns(i)%name))
    end do
    call put(1, 'end type '//name//'_t')
    call blank()
    call put(1, '!> Una fila. Un campo sin asignar es NULL.')
    call put(1, 'type :: '//name//'_row_t')
    do i = 1, columns
      if (known(i)) call put(2, fortran_type(entity%table%columns(i)%kind)//', allocatable :: '// &
                             component(entity%table%columns(i)%name))
    end do
    call put(1, 'end type '//name//'_row_t')
    call blank()
    call put(1, 'type('//name//'_t), save :: '//name)
    call put(1, 'logical, save :: ready = .false.')
    call blank()
    if (any(entity%hooks)) call put_interfaces()
    call put(0, 'contains')
    call blank()
    call put_init()
    call put_register()
    if (lists) call put_list()
    if (shows) call put_show()
    if (creates) call put_create()
    if (updates) call put_update()
    if (deletes) call put_delete()
    if (writes) call put_read_row()
    if (finds) call put_find()
    if (lists .or. finds) call put_load()
    if (lists .or. shows .or. writes) call put_json()
    call put(0, 'end module '//name//'_entity')

  contains

    subroutine put(level, text)
      integer, intent(in) :: level
      character(len=*), intent(in) :: text
      output = output//emit(repeat('  ', level), text)
    end subroutine put

    subroutine blank()
      output = output//NL
    end subroutine blank

    logical function known(i)
      integer, intent(in) :: i
      known = entity%table%columns(i)%kind /= ''
    end function known

    logical function uses_kind(kind)
      character(len=*), intent(in) :: kind
      integer :: i
      uses_kind = .false.
      do i = 1, columns
        if (entity%table%columns(i)%kind == kind) uses_kind = .true.
      end do
    end function uses_kind

    logical function writable(i)
      integer, intent(in) :: i
      writable = known(i) .and. i /= entity%key .and. .not. entity%table%columns(i)%generated .and. &
                 .not. entity%hidden(i) .and. .not. entity%read_only(i)
    end function writable

    !> Columnas que el cliente no escribe pero un gancho sí puede.
    logical function hook_only(i)
      integer, intent(in) :: i
      hook_only = known(i) .and. i /= entity%key .and. .not. entity%table%columns(i)%generated .and. .not. writable(i)
    end function hook_only

    integer function writable_total()
      integer :: i
      writable_total = 0
      do i = 1, columns
        if (writable(i)) writable_total = writable_total + 1
      end do
    end function writable_total

    subroutine put_uses()
      character(len=:), allocatable :: names
      integer :: i
      names = 'app_t, column_t, error_t, request_t, response_t, table_t'
      do i = 1, size(OPERATIONS)
        if (.not. entity%operations(i)%declared) cycle
        if (index(entity%operations(i)%access, 'AUTHENTICATED') == 0) cycle
        names = names//', AUTHENTICATED'
        exit
      end do
      call put(1, 'use tendroforge, only: '//names)
      names = 'operator(==), respond_error'
      if (lists .or. finds) names = names//', query_t, result_t, db_fetch, load_value'
      if ((lists .or. finds) .and. uses_kind('timestamp')) names = names//', load_timestamp'
      if (lists) names = names//', read_page, to_text'
      if (lists .and. (any(entity%filtered) .or. any(entity%searched))) names = names//', read_filter'
      if (any(entity%searched)) names = names//', ilike, like_pattern, operator(.or.)'
      if (lists .or. shows .or. writes) names = names//', json_add'
      if (shows .or. updates .or. deletes) names = names//', read_key'
      if (finds .or. deletes .or. creates) names = names//', fail'
      if (writes) names = names//', changes_t, json_t, read_field, read_object, set_value'
      if (creates) names = names//', db_insert'
      if (updates) names = names//', db_update'
      if (deletes) names = names//', db_delete'
      if (transactional) names = names//', db_begin, db_commit, db_rollback'
      if (entity%audited) names = names//', audit'
      call put(1, 'use tendroforge, only: '//names)
    end subroutine put_uses

    subroutine put_interfaces()
      integer :: i
      character(len=:), allocatable :: hook
      call put(1, '! Reglas propias: se implementan en un submódulo, `submodule ('//name//'_entity) ...`.')
      call put(1, 'interface')
      do i = 1, size(HOOKS)
        if (.not. entity%hooks(i)) cycle
        hook = name//'_'//trim(HOOKS(i))
        if (i == HOOK_VALIDATE) then
          call put(2, 'module subroutine '//hook//'(row, error)')
          call put(3, 'type('//name//'_row_t), intent(in) :: row')
        else
          call put(2, 'module subroutine '//hook//'(request, row, error)')
          call put(3, 'type(request_t), intent(in) :: request')
          if (i == HOOK_DELETE) then
            call put(3, 'type('//name//'_row_t), intent(in) :: row')
          else
            call put(3, 'type('//name//'_row_t), intent(inout) :: row')
          end if
        end if
        call put(3, 'type(error_t), allocatable, intent(out) :: error')
        call put(2, 'end subroutine '//hook)
      end do
      call put(1, 'end interface')
      call blank()
    end subroutine put_interfaces

    subroutine put_init()
      integer :: i
      call put(1, '!> Prepara la tabla para usarla en consultas. Se puede llamar más de una vez.')
      call put(1, 'subroutine init_'//name//'()')
      call put(2, 'if (ready) return')
      call put(2, 'call '//name//"%init('"//name//"')")
      do i = 1, columns
        if (known(i)) call put(2, name//'%'//component(entity%table%columns(i)%name)//' = '//name//"%column('"// &
                               entity%table%columns(i)%name//"')")
      end do
      call put(2, 'ready = .true.')
      call put(1, 'end subroutine init_'//name)
      call blank()
    end subroutine put_init

    subroutine put_register()
      call put(1, 'subroutine register_'//name//'(app)')
      call put(2, 'type(app_t), intent(inout) :: app')
      call put(2, 'call init_'//name//'()')
      call put_route(OP_LIST, 'get', '', 'list_rows', 'Lista '//name//'.')
      call put_route(OP_SHOW, 'get', '/{id}', 'show_row', 'Muestra una fila de '//name//'.')
      call put_route(OP_CREATE, 'post', '', 'create_row', 'Crea una fila de '//name//'.')
      call put_route(OP_UPDATE, 'patch', '/{id}', 'update_row', 'Cambia los campos enviados de una fila de '//name//'.')
      call put_route(OP_DELETE, 'delete', '/{id}', 'delete_row', 'Borra una fila de '//name//'.')
      call put(1, 'end subroutine register_'//name)
      call blank()
    end subroutine put_register

    subroutine put_route(operation, method, suffix, handler, summary)
      integer, intent(in) :: operation
      character(len=*), intent(in) :: method, suffix, handler, summary
      character(len=:), allocatable :: call_text
      if (.not. entity%operations(operation)%declared) return
      call_text = 'call app%'//method//"('"//entity%path//suffix//"', "//handler
      if (len(entity%operations(operation)%access) > 0) call_text = call_text//', '//entity%operations(operation)%access
      call put(2, call_text//", summary='"//summary//"')")
    end subroutine put_route

    subroutine put_handler(handler)
      character(len=*), intent(in) :: handler
      call put(1, 'subroutine '//handler//'(request, response)')
      call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put(2, 'type(error_t), allocatable :: error')
    end subroutine put_handler

    subroutine put_failure()
      call put(2, 'if (allocated(error)) then')
      if (transactional) call put(3, 'call db_rollback()')
      call put(3, 'call respond_error(request, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
    end subroutine put_failure

    subroutine put_key(variable)
      character(len=*), intent(in) :: variable
      if (key_kind == 'character(len=:)') then
        call put(2, 'character(len=:), allocatable :: '//variable)
      else
        call put(2, key_kind//' :: '//variable)
      end if
    end subroutine put_key

    !> Sin select, la consulta trae todas las columnas; con más de 16 no hay otra forma.
    subroutine put_select()
      character(len=:), allocatable :: names
      integer :: i, total
      total = 0
      names = ''
      do i = 1, columns
        if (.not. known(i)) cycle
        total = total + 1
        names = join(names, name//'%'//component(entity%table%columns(i)%name))
      end do
      if (total <= MAX_SELECT) call put(2, 'call query%select('//names//')')
    end subroutine put_select

    subroutine put_list()
      character(len=:), allocatable :: condition, field
      integer :: i, n
      call put_handler('list_rows')
      call put(2, 'type(query_t) :: query')
      call put(2, 'type(result_t) :: result')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'character(len=:), allocatable :: items')
      if (any(entity%searched)) call put(2, 'character(len=:), allocatable :: search_text')
      do i = 1, columns
        if (entity%filtered(i)) call put(2, fortran_type(entity%table%columns(i)%kind)//', allocatable :: by_'// &
                                         entity%table%columns(i)%name)
      end do
      call put(2, 'integer :: limit, offset, i')
      call blank()
      call put(2, 'call read_page(request, '//number_text(entity%page_size)//', '//number_text(entity%max_page_size)// &
               ', limit, offset, error)')
      do i = 1, columns
        if (entity%filtered(i)) call put(2, "call read_filter(request, '"//entity%table%columns(i)%name//"', by_"// &
                                         entity%table%columns(i)%name//', error)')
      end do
      if (any(entity%searched)) call put(2, "call read_filter(request, 'q', search_text, error)")
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call respond_error(request, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
      call put(2, 'call query%from('//name//')')
      call put_select()
      do i = 1, columns
        if (.not. entity%filtered(i)) cycle
        field = entity%table%columns(i)%name
        call put(2, 'if (allocated(by_'//field//')) call query%where('//name//'%'//component(field)//' == by_'//field//')')
      end do
      if (any(entity%searched)) then
        condition = ''
        do i = 1, columns
          if (.not. entity%searched(i)) cycle
          if (len(condition) > 0) condition = condition//' .or. '
          condition = condition//'ilike('//name//'%'//component(entity%table%columns(i)%name)//', like_pattern(search_text))'
        end do
        call put(2, 'if (allocated(search_text)) call query%where('//condition//')')
      end if
      do n = 1, entity%order_count
        field = name//'%'//component(entity%table%columns(entity%ordered(n))%name)
        if (entity%descending(n)) field = field//', descending=.true.'
        call put(2, 'call query%order_by('//field//')')
      end do
      ! La clave al final hace el orden total: sin ella, paginar podría repetir o saltar filas.
      if (.not. any(entity%ordered(:entity%order_count) == entity%key)) call put(2, 'call query%order_by('//name//'%'//key//')')
      call put(2, 'call query%limit(limit + 1)  ! una de más: dice si queda otra página')
      call put(2, 'call query%offset(offset)')
      call put(2, 'call db_fetch(query, result, error)')
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call respond_error(request, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
      call put(2, "items = ''")
      call put(2, 'do i = 1, min(result%rows(), limit)')
      call put(3, 'call load_row(result, i, row)')
      call put(3, "if (i > 1) items = items//','")
      call put(3, 'items = items//row_json(row)')
      call put(2, 'end do')
      call put(2, "call response%json('{""items"":['//items//'],""limit"":'//to_text(limit)// "// &
               "',""offset"":'//to_text(offset)// "// &
               "',""has_more"":'//trim(merge('true ', 'false', result%rows() > limit))//'}')")
      call put(1, 'end subroutine list_rows')
      call blank()
    end subroutine put_list

    subroutine put_show()
      call put_handler('show_row')
      call put(2, 'type('//name//'_row_t) :: row')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call respond_error(request, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
      call put(2, 'call response%json(row_json(row))')
      call put(1, 'end subroutine show_row')
      call blank()
    end subroutine put_show

    subroutine put_body_variables()
      call put(2, 'type(json_t) :: body')
      call put(2, 'type(changes_t) :: changes')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'logical :: seen('//number_text(max(writable_total(), 1))//')')
    end subroutine put_body_variables

    function writable_names() result(names)
      character(len=:), allocatable :: names
      integer :: i
      names = ''
      do i = 1, columns
        if (.not. writable(i)) cycle
        if (len(names) > 0) names = names//' '
        names = names//entity%table%columns(i)%name
      end do
    end function writable_names

    subroutine put_create()
      integer :: i, n
      character(len=:), allocatable :: field, condition
      call put_handler('create_row')
      call put_body_variables()
      call put(2, 'type(result_t) :: result')
      call put_key('key')
      call blank()
      call put(2, "call read_object(request, '"//writable_names()//"', body, error)")
      call put(2, 'call read_row(body, row, seen, .true., error)')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_begin(error)')
      if (entity%hooks(HOOK_CREATE)) call put(2, 'if (.not. allocated(error)) call '//name// &
                                              '_before_create(request, row, error)')
      if (entity%hooks(HOOK_VALIDATE)) call put(2, 'if (.not. allocated(error)) call '//name//'_validate(row, error)')
      call put_failure()
      n = 0
      do i = 1, columns
        field = component(entity%table%columns(i)%name)
        if (writable(i)) then
          n = n + 1
          condition = 'seen('//number_text(n)//')'
          if (entity%hooks(HOOK_CREATE)) condition = condition//' .or. allocated(row%'//field//')'
        else if (hook_only(i) .and. entity%hooks(HOOK_CREATE)) then
          condition = 'allocated(row%'//field//')'
        else
          cycle
        end if
        call put(2, 'if ('//condition//') call set_value(changes, '//name//'%'//field//', row%'//field//')')
      end do
      call put(2, 'if (changes%count() == 0) then')
      call put(3, "call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')")
      call put(2, 'else')
      call put(3, 'call db_insert('//name//', changes, error, returning='//name//'%'//key//', result=result)')
      call put(2, 'end if')
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, 'key = result%'//key_reader()//"(1, '"//entity%table%columns(entity%key)%name//"')")
      call put(3, 'call find_row(key, row, error)')
      call put(2, 'end if')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_commit(error)')
      call put_failure()
      if (entity%audited) call put_audit('creado', "result%as_text(1, '"//entity%table%columns(entity%key)%name//"')")
      call put(2, "call response%add_header('Location', '"//entity%path//"/'//result%as_text(1, '"// &
               entity%table%columns(entity%key)%name//"'))")
      call put(2, 'call response%json(row_json(row), 201)')
      call put(1, 'end subroutine create_row')
      call blank()
    end subroutine put_create

    function key_reader() result(reader)
      character(len=:), allocatable :: reader
      select case (entity%table%columns(entity%key)%kind)
      case ('int'); reader = 'as_int'
      case ('int64'); reader = 'as_int64'
      case default; reader = 'as_text'
      end select
    end function key_reader

    subroutine put_audit(action, id)
      character(len=*), intent(in) :: action, id
      call put(2, "call audit(request, '"//name//'.'//action//"', '"//name//"', "//id//')')
    end subroutine put_audit

    subroutine put_update()
      integer :: i, n
      character(len=:), allocatable :: field
      call put(1, '!> Solo cambia los campos que llegan; un null los deja en NULL.')
      call put_handler('update_row')
      call put_body_variables()
      call put_key('key')
      call put(2, 'integer :: affected')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, "call read_object(request, '"//writable_names()//"', body, error)")
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_begin(error)')
      call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put(2, 'call read_row(body, row, seen, .false., error)')
      if (entity%hooks(HOOK_UPDATE)) call put(2, 'if (.not. allocated(error)) call '//name// &
                                              '_before_update(request, row, error)')
      if (entity%hooks(HOOK_VALIDATE)) call put(2, 'if (.not. allocated(error)) call '//name//'_validate(row, error)')
      call put_failure()
      n = 0
      do i = 1, columns
        field = component(entity%table%columns(i)%name)
        if (writable(i)) then
          n = n + 1
          call put(2, 'if (seen('//number_text(n)//')) call set_value(changes, '//name//'%'//field//', row%'//field//')')
        else if (hook_only(i) .and. entity%hooks(HOOK_UPDATE)) then
          call put(2, 'call set_value(changes, '//name//'%'//field//', row%'//field//')')
        end if
      end do
      call put(2, 'if (changes%count() > 0) then')
      call put(3, 'call db_update('//name//', changes, '//name//'%'//key//' == key, error, affected)')
      call put(3, 'if (.not. allocated(error) .and. affected == 0) then')
      call put(4, "call fail(error, 'entity.not_found', 'El recurso no existe')")
      call put(3, 'end if')
      call put(3, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put(2, 'end if')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_commit(error)')
      call put_failure()
      if (entity%audited) then
        call put(2, 'if (changes%count() > 0) then')
        call put(3, "call audit(request, '"//name//".modificado', '"//name//"', request%param('id'))")
        call put(2, 'end if')
      end if
      call put(2, 'call response%json(row_json(row))')
      call put(1, 'end subroutine update_row')
      call blank()
    end subroutine put_update

    subroutine put_delete()
      call put_handler('delete_row')
      if (entity%hooks(HOOK_DELETE)) call put(2, 'type('//name//'_row_t) :: row')
      call put_key('key')
      call put(2, 'integer :: affected')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_begin(error)')
      if (entity%hooks(HOOK_DELETE)) then
        call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
        call put(2, 'if (.not. allocated(error)) call '//name//'_before_delete(request, row, error)')
      end if
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, 'call db_delete('//name//', '//name//'%'//key//' == key, error, affected)')
      call put(3, 'if (.not. allocated(error) .and. affected == 0) then')
      call put(4, "call fail(error, 'entity.not_found', 'El recurso no existe')")
      call put(3, 'end if')
      call put(2, 'end if')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_commit(error)')
      call put_failure()
      if (entity%audited) call put_audit('borrado', "request%param('id')")
      call put(2, 'response%status = 204')
      call put(1, 'end subroutine delete_row')
      call blank()
    end subroutine put_delete

    subroutine put_read_row()
      integer :: i, n
      character(len=:), allocatable :: text
      call put(1, '!> Lee los campos que el cliente puede escribir. Al crear exige los obligatorios.')
      call put(1, 'subroutine read_row(body, row, seen, creating, error)')
      call put(2, 'type(json_t), intent(in) :: body')
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      call put(2, 'logical, intent(out) :: seen(:)')
      call put(2, 'logical, intent(in) :: creating')
      call put(2, 'type(error_t), allocatable, intent(inout) :: error')
      call put(2, 'seen = .false.')
      n = 0
      do i = 1, columns
        if (.not. writable(i)) cycle
        n = n + 1
        associate (column => entity%table%columns(i))
          text = "call read_field(body, '"//column%name//"', row%"//component(column%name)//', seen('// &
                 number_text(n)//'), error'
          if (column%not_null .and. .not. column%has_default) text = text//', required=creating'
          if (column%not_null) text = text//', not_null=.true.'
          if (column%max_length > 0) text = text//', max_length='//number_text(column%max_length)
        end associate
        call put(2, text//')')
      end do
      call put(1, 'end subroutine read_row')
      call blank()
    end subroutine put_read_row

    subroutine put_find()
      call put(1, 'subroutine find_row(key, row, error)')
      if (key_kind == 'character(len=:)') then
        call put(2, 'character(len=*), intent(in) :: key')
      else
        call put(2, key_kind//', intent(in) :: key')
      end if
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      call put(2, 'type(error_t), allocatable, intent(out) :: error')
      call put(2, 'type(query_t) :: query')
      call put(2, 'type(result_t) :: result')
      call put(2, 'call query%from('//name//')')
      call put_select()
      call put(2, 'call query%where('//name//'%'//key//' == key)')
      call put(2, 'call db_fetch(query, result, error)')
      call put(2, 'if (allocated(error)) return')
      call put(2, 'if (result%rows() == 0) then')
      call put(3, "call fail(error, 'entity.not_found', 'El recurso no existe')")
      call put(2, 'else')
      call put(3, 'call load_row(result, 1, row)')
      call put(2, 'end if')
      call put(1, 'end subroutine find_row')
      call blank()
    end subroutine put_find

    subroutine put_load()
      integer :: i
      character(len=:), allocatable :: loader
      call put(1, 'subroutine load_row(result, i, row)')
      call put(2, 'type(result_t), intent(in) :: result')
      call put(2, 'integer, intent(in) :: i')
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      do i = 1, columns
        if (.not. known(i)) cycle
        loader = 'load_value'
        if (entity%table%columns(i)%kind == 'timestamp') loader = 'load_timestamp'
        call put(2, 'call '//loader//"(result, i, '"//entity%table%columns(i)%name//"', row%"// &
                 component(entity%table%columns(i)%name)//')')
      end do
      call put(1, 'end subroutine load_row')
      call blank()
    end subroutine put_load

    subroutine put_json()
      integer :: i
      call put(1, 'function row_json(row) result(json)')
      call put(2, 'type('//name//'_row_t), intent(in) :: row')
      call put(2, 'character(len=:), allocatable :: json')
      call put(2, "json = ''")
      do i = 1, columns
        if (.not. known(i) .or. entity%hidden(i)) cycle
        call put(2, "call json_add(json, '"//entity%table%columns(i)%name//"', row%"// &
                 component(entity%table%columns(i)%name)//')')
      end do
      call put(2, "json = '{'//json//'}'")
      call put(1, 'end function row_json')
      call blank()
    end subroutine put_json

  end subroutine generate

  pure function join(list, item) result(text)
    character(len=*), intent(in) :: list, item
    character(len=:), allocatable :: text
    text = item
    if (len(list) > 0) text = list//', '//item
  end function join

end module forge_entity
