!> El esquema de la base tal como lo ve el generador: se lee de `schema.snapshot`, nunca de PostgreSQL,
!> para que compilar no necesite una base. Lo escribe `forge schema` (forge_schema_export).
!>
!>     version 1
!>     table productos
!>       column id bigint not_null generated primary_key
!>       column nombre varchar(80) not_null
!>       column categoria_id bigint references(categorias.id)
module forge_schema
  use forge_text, only: is_identifier, next_line, number_text
  implicit none
  private
  public :: schema_t, table_info_t, column_info_t, parse_schema, SNAPSHOT_NAME, SNAPSHOT_VERSION

  character(len=*), parameter :: SNAPSHOT_NAME = 'schema.snapshot'
  character(len=*), parameter :: SNAPSHOT_VERSION = 'version 1'

  type :: column_info_t
    character(len=:), allocatable :: name
    character(len=:), allocatable :: sql_type
    !> text, uuid, date, timestamp, decimal, int, int64, real, logical; vacío si no se sabe representar.
    character(len=:), allocatable :: kind
    character(len=:), allocatable :: reference  !< "tabla.columna" si es clave foránea; vacío si no
    integer :: max_length = 0  !< de varchar(n) y char(n); 0 es sin límite
    logical :: not_null = .false., has_default = .false., generated = .false., primary_key = .false.
  end type column_info_t

  type :: table_info_t
    character(len=:), allocatable :: name
    type(column_info_t), allocatable :: columns(:)
  contains
    procedure :: find => find_column
    procedure :: names => column_names
  end type table_info_t

  type :: schema_t
    type(table_info_t), allocatable :: tables(:)
  contains
    procedure :: find => find_table
    procedure :: names => table_names
  end type schema_t

contains

  !> `error` vuelve vacío, o con "schema.snapshot:línea: mensaje".
  subroutine parse_schema(text, schema, error)
    character(len=*), intent(in) :: text
    type(schema_t), intent(out) :: schema
    character(len=:), allocatable, intent(out) :: error
    character(len=:), allocatable :: line, word
    integer :: position, line_number, table, column, cursor
    logical :: versioned

    error = ''
    allocate (schema%tables(count_tables(text)))
    position = 1
    line_number = 0
    table = 0
    column = 0
    versioned = .false.
    do while (position <= len(text))
      call next_line(text, position, line)
      line_number = line_number + 1
      cursor = 1
      word = next_token(line, cursor)
      if (len(word) == 0) cycle
      if (word(1:1) == '#') cycle
      if (.not. versioned) then
        if (trim(line) /= SNAPSHOT_VERSION) then
          error = at_line('se esperaba "'//SNAPSHOT_VERSION//'"; regenera con forge schema')
          return
        end if
        versioned = .true.
        cycle
      end if
      select case (word)
      case ('table')
        table = table + 1
        column = 0
        schema%tables(table)%name = next_token(line, cursor)
        allocate (schema%tables(table)%columns(count_columns(text, position)))
      case ('column')
        if (table == 0) then
          error = at_line('columna fuera de una tabla')
          return
        end if
        column = column + 1
        call parse_column(line, cursor, schema%tables(table)%columns(column), word)
        if (len(word) > 0) then
          error = at_line(word)
          return
        end if
      case default
        error = at_line('no se entiende "'//word//'"')
        return
      end select
    end do
    if (.not. versioned) error = SNAPSHOT_NAME//': está vacío; regenera con forge schema'

  contains

    function at_line(message) result(located)
      character(len=*), intent(in) :: message
      character(len=:), allocatable :: located
      located = SNAPSHOT_NAME//':'//number_text(line_number)//': '//message
    end function at_line

  end subroutine parse_schema

  subroutine parse_column(line, cursor, column, message)
    character(len=*), intent(in) :: line
    integer, intent(inout) :: cursor
    type(column_info_t), intent(inout) :: column
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: word

    message = ''
    column%name = next_token(line, cursor)
    column%sql_type = next_token(line, cursor)
    if (len(column%name) == 0 .or. len(column%sql_type) == 0) then
      message = 'una columna necesita nombre y tipo'
      return
    end if
    call classify(column)
    column%reference = ''
    do
      word = next_token(line, cursor)
      select case (word)
      case (''); return
      case ('not_null'); column%not_null = .true.
      case ('default'); column%has_default = .true.
      case ('generated'); column%generated = .true.
      case ('primary_key'); column%primary_key = .true.
      case default
        if (index(word, 'references(') /= 1) then
          message = 'no se entiende "'//word//'"'
          return
        end if
        column%reference = word(len('references(') + 1:len(word) - 1)
      end select
    end do
  end subroutine parse_column

  subroutine classify(column)
    type(column_info_t), intent(inout) :: column
    character(len=:), allocatable :: base
    integer :: parenthesis, status

    parenthesis = index(column%sql_type, '(')
    base = column%sql_type
    if (parenthesis > 0) base = column%sql_type(:parenthesis - 1)
    select case (base)
    case ('varchar', 'char')
      column%kind = 'text'
      if (parenthesis > 0) then
        read (column%sql_type(parenthesis + 1:len(column%sql_type) - 1), *, iostat=status) column%max_length
        if (status /= 0) column%max_length = 0
      end if
    case ('text'); column%kind = 'text'
    case ('smallint', 'integer'); column%kind = 'int'
    case ('bigint'); column%kind = 'int64'
    case ('real', 'double'); column%kind = 'real'
    case ('numeric'); column%kind = 'decimal'
    case ('boolean'); column%kind = 'logical'
    case ('date'); column%kind = 'date'
    case ('timestamp', 'timestamptz'); column%kind = 'timestamp'
    case ('uuid'); column%kind = 'uuid'
    case default; column%kind = ''
    end select
    if (.not. is_identifier(column%name)) column%kind = ''
  end subroutine classify

  integer function count_tables(text)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: line
    integer :: position
    count_tables = 0
    position = 1
    do while (position <= len(text))
      call next_line(text, position, line)
      if (index(adjustl(line), 'table ') == 1) count_tables = count_tables + 1
    end do
  end function count_tables

  !> Columnas desde `start` hasta la tabla siguiente.
  integer function count_columns(text, start)
    character(len=*), intent(in) :: text
    integer, intent(in) :: start
    character(len=:), allocatable :: line
    integer :: position
    count_columns = 0
    position = start
    do while (position <= len(text))
      call next_line(text, position, line)
      if (index(adjustl(line), 'table ') == 1) return
      if (index(adjustl(line), 'column ') == 1) count_columns = count_columns + 1
    end do
  end function count_columns

  function next_token(line, cursor) result(token)
    character(len=*), intent(in) :: line
    integer, intent(inout) :: cursor
    character(len=:), allocatable :: token
    integer :: start
    do while (cursor <= len(line))
      if (line(cursor:cursor) /= ' ') exit
      cursor = cursor + 1
    end do
    start = cursor
    do while (cursor <= len(line))
      if (line(cursor:cursor) == ' ') exit
      cursor = cursor + 1
    end do
    token = line(start:cursor - 1)
  end function next_token

  pure integer function find_table(self, name)
    class(schema_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer :: i
    find_table = 0
    do i = 1, size(self%tables)
      if (self%tables(i)%name == name) find_table = i
    end do
  end function find_table

  pure integer function find_column(self, name)
    class(table_info_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer :: i
    find_column = 0
    do i = 1, size(self%columns)
      if (self%columns(i)%name == name) find_column = i
    end do
  end function find_column

  function table_names(self) result(names)
    class(schema_t), intent(in) :: self
    character(len=:), allocatable :: names
    integer :: i
    names = ''
    do i = 1, size(self%tables)
      if (i > 1) names = names//', '
      names = names//self%tables(i)%name
    end do
  end function table_names

  function column_names(self) result(names)
    class(table_info_t), intent(in) :: self
    character(len=:), allocatable :: names
    integer :: i
    names = ''
    do i = 1, size(self%columns)
      if (i > 1) names = names//', '
      names = names//self%columns(i)%name
    end do
  end function column_names

end module forge_schema
