!> El esquema de la base tal como lo ve el generador: se lee de `schema.snapshot`, nunca de PostgreSQL,
!> para que compilar no necesite una base. Lo escribe `forge schema` (forge_schema_export).
!>
!>     version 1
!>     table productos
!>       column id bigint not_null generated primary_key
!>       column nombre varchar(80) not_null
!>       column categoria_id bigint references(categorias.id)
module forge_schema
  use forge_text, only: NL, is_identifier, next_line, number_text
  implicit none
  private
  public :: schema_t, table_info_t, column_info_t, parse_schema, number_snapshot, SNAPSHOT_NAME, SNAPSHOT_VERSION

  character(len=*), parameter :: SNAPSHOT_NAME = 'schema.snapshot'
  character(len=*), parameter :: SNAPSHOT_VERSION = 'version 1'

  type :: column_info_t
    character(len=:), allocatable :: name
    character(len=:), allocatable :: sql_type
    !> text, uuid, date, timestamp, decimal, int, int64, real, logical; vacío si no se sabe representar.
    character(len=:), allocatable :: kind
    character(len=:), allocatable :: reference  !< "tabla.columna" si es clave foránea; vacío si no
    integer :: max_length = 0  !< de varchar(n) y char(n); 0 es sin límite
    integer :: field = 0       !< número de campo del .proto, estable entre migraciones; 0 si el snapshot no los trae
    logical :: not_null = .false., has_default = .false., generated = .false., primary_key = .false.
  end type column_info_t

  type :: table_info_t
    character(len=:), allocatable :: name
    type(column_info_t), allocatable :: columns(:)
    character(len=:), allocatable :: reserved  !< "número nombre", uno por línea: columnas borradas, que no se reutilizan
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
        schema%tables(table)%reserved = ''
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
      case ('reserved')
        if (table == 0) then
          error = at_line('reserved fuera de una tabla')
          return
        end if
        schema%tables(table)%reserved = schema%tables(table)%reserved//trim(adjustl(line(cursor:)))//NL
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

  !> `fresh`, lo que escribió `forge schema`, con el número de campo de cada columna: el que tenía en `previous`
  !> (el snapshot anterior, o vacío), o el siguiente libre. Una columna que ya no está queda como `reserved` y su número
  !> no se reutiliza, como pide un .proto compatible hacia atrás. Un snapshot anterior sin números cuenta cada columna
  !> por su posición. Aplicarla dos veces da lo mismo.
  function number_snapshot(fresh, previous) result(numbered)
    character(len=*), intent(in) :: fresh, previous
    character(len=:), allocatable :: numbered
    type(schema_t) :: old
    character(len=:), allocatable :: line, word, name, names, error
    integer :: position, cursor, old_table, column, taken, number, i
    logical :: open_table

    call parse_schema(previous, old, error)
    if (len(error) > 0) then
      deallocate (old%tables)
      allocate (old%tables(0))
    end if
    do i = 1, size(old%tables)
      do column = 1, size(old%tables(i)%columns)
        if (old%tables(i)%columns(column)%field == 0) old%tables(i)%columns(column)%field = column
      end do
    end do

    numbered = ''
    old_table = 0
    names = ' '
    taken = 0
    open_table = .false.
    position = 1
    do while (position <= len(fresh))
      call next_line(fresh, position, line)
      cursor = 1
      word = next_token(line, cursor)
      select case (word)
      case ('table')
        call close_table()
        name = next_token(line, cursor)
        old_table = old%find(name)
        names = ' '
        taken = highest(old, old_table)
        open_table = .true.
        numbered = numbered//line//NL
      case ('column')
        name = next_token(line, cursor)
        names = names//name//' '
        number = 0
        if (old_table > 0) then
          column = old%tables(old_table)%find(name)
          if (column > 0) number = old%tables(old_table)%columns(column)%field
        end if
        if (number == 0) then
          taken = taken + 1
          number = taken
        end if
        numbered = numbered//line//' field '//number_text(number)//NL
      case ('')
        call close_table()
        numbered = numbered//line//NL
      case default
        numbered = numbered//line//NL
      end select
    end do
    call close_table()

  contains

    !> Lo que la tabla tenía y ya no tiene, más lo que ya estaba reservado.
    subroutine close_table()
      character(len=:), allocatable :: kept, rest
      integer :: at

      if (.not. open_table) return
      open_table = .false.
      if (old_table == 0) return
      kept = old%tables(old_table)%reserved
      at = 1
      do while (at <= len(kept))
        rest = kept(at:at + index(kept(at:), NL) - 2)
        numbered = numbered//'  reserved '//rest//NL
        at = at + len(rest) + 1
      end do
      do column = 1, size(old%tables(old_table)%columns)
        associate (gone => old%tables(old_table)%columns(column))
          if (index(names, ' '//gone%name//' ') == 0) then
            numbered = numbered//'  reserved '//number_text(gone%field)//' '//gone%name//NL
          end if
        end associate
      end do
    end subroutine close_table

  end function number_snapshot

  !> El mayor número usado en una tabla, vivo o reservado.
  integer function highest(schema, table)
    type(schema_t), intent(in) :: schema
    integer, intent(in) :: table
    character(len=:), allocatable :: kept, rest
    integer :: i, at, number, status

    highest = 0
    if (table == 0) return
    do i = 1, size(schema%tables(table)%columns)
      highest = max(highest, schema%tables(table)%columns(i)%field)
    end do
    kept = schema%tables(table)%reserved
    at = 1
    do while (at <= len(kept))
      rest = kept(at:at + index(kept(at:), NL) - 2)
      read (rest, *, iostat=status) number
      if (status == 0) highest = max(highest, number)
      at = at + len(rest) + 1
    end do
  end function highest

  subroutine parse_column(line, cursor, column, message)
    character(len=*), intent(in) :: line
    integer, intent(inout) :: cursor
    type(column_info_t), intent(inout) :: column
    character(len=:), allocatable, intent(out) :: message
    character(len=:), allocatable :: word
    integer :: status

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
      case ('field')
        word = next_token(line, cursor)
        read (word, *, iostat=status) column%field
        if (status /= 0 .or. column%field < 1) then
          message = 'field necesita un número positivo'
          return
        end if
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
