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
  use forge_entity_code, only: generate
  use forge_proto, only: render_proto
  use forge_entity_model
  use forge_schema, only: schema_t
  use forge_text, only: IDENTIFIER_CHARACTERS, balanced, is_identifier, next_part, next_statement, next_word, &
                        number_text, skip_spaces, to_lower
  implicit none
  private
  public :: is_entity, translate_entity, ENTITY_WORDS

  !> Las palabras de esta parte del lenguaje. docs/GLOSARIO.md debe documentarlas todas: lo exige
  !> test_glossary.
  character(len=*), parameter :: ENTITY_WORDS = 'entity path list show create update delete permission public '// &
    'authenticated page filter search order_by descending ascending readonly hidden audit hook validate before_create '// &
    'before_update before_delete pages title label columns reference'

  !> Nombres que el módulo generado ya usa: una tabla que se llame igual no compilaría.
  character(len=*), parameter :: RESERVED = ' action_notice app affected audit body cell change_row changes create_row '// &
    'creating current_user_id db_begin db_commit db_delete db_fetch db_insert db_rollback db_update delete_page '// &
    'delete_row delete_submit edit_page edit_submit entity_error_page entity_form entity_page error error_response fail '// &
    'fetch_rows filter_field find_row form form_field form_fields form_value has_permission html i id ilike input '// &
    'input_field insert_row items json json_add key like_pattern limit link_to list_page list_rows load_options load_row '// &
    'load_timestamp load_value message new_page new_submit notice_html offset option_cell pager query read_entity_form '// &
    'read_field read_filter read_form_row read_key read_object read_page read_row ready remove_row request respond_error '// &
    'response result row row_json row_values rows search_text seen set_value show_form show_row static_field status '// &
    'tendroforge to_text update_row values int64 real64 connect_get connect_list row_proto row_connect_json '// &
    'connect_decode connect_fail connect_add pb_writer_t '

  integer, parameter :: MAX_TABLE_NAME = 40   !< los nombres generados deben caber en 63 caracteres
  integer, parameter :: MAX_COLUMN_NAME = 60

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
  subroutine translate_entity(input, position, line_number, header, schema, generated, message, error_line, package, source, proto)
    character(len=*), intent(in) :: input, header
    character(len=*), intent(in), optional :: package, source  !< con `proto`: el paquete del .proto y el .f90f de origen
    !> Con `package`: "tabla" NUL "texto del .proto" NUL. Lo escribe render_proto desde el snapshot y las columnas hidden.
    character(len=:), allocatable, intent(out), optional :: proto
    character(len=:), allocatable :: proto_text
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
    allocate (entity%ordered(columns), entity%shown(columns), source=0)
    allocate (entity%labels(columns), entity%reference_label(columns))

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
      call parse_statement(word, code, cursor, entity, schema, message)
      if (len(message) > 0) return
    end do

    error_line = header_line
    call check_entity(entity, message)
    if (len(message) > 0) return
    if (present(package)) then
      call generate(entity, generated, package)
    else
      call generate(entity, generated)
    end if
    if (present(package) .and. present(source) .and. present(proto)) then
      call render_proto(package, source, entity, proto_text, message)
      if (len(message) > 0) return
      proto = entity%name//achar(0)//proto_text//achar(0)
    end if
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

  subroutine parse_statement(word, code, cursor, entity, schema, message)
    character(len=*), intent(in) :: word, code
    integer, intent(inout) :: cursor
    type(entity_t), intent(inout) :: entity
    type(schema_t), intent(in) :: schema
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
    case ('path', 'filter', 'search', 'order_by', 'readonly', 'hidden', 'hook', 'pages', 'title', 'label', 'columns', &
          'reference')
    case default
      message = 'no se entiende "'//trim(adjustl(code))//'"; se admiten path, list, show, create, update, delete, '// &
                'filter, search, order_by, readonly, hidden, audit, hook, pages, title, label, columns y reference'
      return
    end select

    call skip_spaces(code, cursor)
    call balanced(code, cursor, arguments, message)
    if (len(message) > 0) return
    select case (word)
    case ('path'); call parse_route(word, arguments, entity%path, message)
    case ('pages'); call parse_route(word, arguments, entity%pages, message)
    case ('title')
      if (allocated(entity%title)) then
        message = 'title está repetido'
        return
      end if
      call parse_literal(arguments, entity%title, message)
    case ('label'); call parse_label(arguments, entity, message)
    case ('columns'); call parse_columns(arguments, entity, message)
    case ('reference'); call parse_reference(arguments, entity, schema, message)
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
    if (index(' title label columns reference ', ' '//word//' ') > 0) entity%page_words = .true.
    if (len(message) == 0) call expect_end(code, cursor, message)
  end subroutine parse_statement

  subroutine parse_route(word, arguments, route, message)
    character(len=*), intent(in) :: word, arguments
    character(len=:), allocatable, intent(inout) :: route
    character(len=:), allocatable, intent(out) :: message

    message = ''
    if (allocated(route)) then
      message = word//' está repetido'
      return
    end if
    call parse_literal(arguments, route, message)
    if (len(message) > 0) return
    if (route(1:min(1, len(route))) /= '/' .or. len(route) < 2 .or. verify(route, IDENTIFIER_CHARACTERS//'/-.') /= 0) then
      message = word//' debe empezar con / y llevar solo letras, dígitos, / - _ y .'
    end if
  end subroutine parse_route

  subroutine parse_label(arguments, entity, message)
    character(len=*), intent(in) :: arguments
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: name
    integer :: position, column

    position = 1
    name = to_lower(trim(adjustl(next_part(arguments, position))))
    call find_column(entity, name, column, message)
    if (len(message) > 0) return
    if (position > len(arguments)) then
      message = "label espera una columna y su texto, como label(precio, 'Precio de venta')"
      return
    end if
    call parse_literal(arguments(position:), entity%labels(column)%text, message)
  end subroutine parse_label

  subroutine parse_columns(arguments, entity, message)
    character(len=*), intent(in) :: arguments
    type(entity_t), intent(inout) :: entity
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: name
    integer :: position, column

    message = ''
    position = 1
    if (len_trim(arguments) == 0) message = 'falta al menos una columna'
    do while (position <= len(arguments) .and. len(message) == 0)
      name = to_lower(trim(adjustl(next_part(arguments, position))))
      call find_column(entity, name, column, message)
      if (len(message) > 0) return
      if (any(entity%shown(:entity%shown_count) == column)) then
        message = 'columns repite "'//name//'"'
        return
      end if
      entity%shown_count = entity%shown_count + 1
      entity%shown(entity%shown_count) = column
    end do
  end subroutine parse_columns

  !> `reference(categoria_id, nombre)`: la clave foránea se elige por el texto de la tabla referida.
  subroutine parse_reference(arguments, entity, schema, message)
    character(len=*), intent(in) :: arguments
    type(entity_t), intent(inout) :: entity
    type(schema_t), intent(in) :: schema
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: name, label
    integer :: position, column, table, target

    position = 1
    name = to_lower(trim(adjustl(next_part(arguments, position))))
    call find_column(entity, name, column, message)
    if (len(message) > 0) return
    label = ''
    if (position <= len(arguments)) label = to_lower(trim(adjustl(arguments(position:))))
    associate (reference => entity%table%columns(column)%reference)
      if (len(reference) == 0) then
        message = '"'//name//'" no es una clave foránea'
        return
      end if
      table = schema%find(reference(:index(reference, '.') - 1))
      if (table == 0) then
        message = 'la tabla "'//reference(:index(reference, '.') - 1)//'" no está en schema.snapshot'
        return
      end if
    end associate
    target = schema%tables(table)%find(label)
    if (target == 0) then
      message = 'la tabla "'//schema%tables(table)%name//'" no tiene la columna "'//label//'"; tiene: '// &
                schema%tables(table)%names()
    else if (schema%tables(table)%columns(target)%kind /= 'text') then
      message = 'reference muestra una columna de texto; "'//label//'" es '//schema%tables(table)%columns(target)%sql_type
    else
      entity%reference_label(column)%text = label
    end if
  end subroutine parse_reference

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
        if (entity%hidden(i) .and. any(entity%shown(:entity%shown_count) == i)) then
          message = 'la columna "'//column%name//'" está oculta y no puede ir en columns'
          return
        end if
        if (entity%filtered(i) .and. index(' q limit offset aviso ', ' '//column%name//' ') > 0) then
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
    if (allocated(entity%pages)) then
      if (.not. entity%operations(OP_LIST)%declared) then
        message = 'pages necesita list: es la página de entrada'
        return
      end if
      if (entity%pages == entity%path) then
        message = 'pages necesita una ruta distinta de path'
        return
      end if
    else if (entity%page_words) then
      message = 'title, label, columns y reference son de las páginas: falta pages'
      return
    end if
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

end module forge_entity
