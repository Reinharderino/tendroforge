!> Query builder: consultas armadas con objetos y operadores, no con texto.
!>
!>     call q%from(p)
!>     call q%where(p%precio > minimo .and. p%nombre == busqueda)
!>     call db_fetch(q, result, error)
!>
!> Cada valor se convierte en un parámetro ($1, $2...) al construir la condición: no hay texto donde
!> concatenar input. Los nombres de tablas y columnas se validan al definirlos y siempre se citan.
!> Es lo que genera `forge build` a partir de la sintaxis `p => ...` de los archivos .f90f.
!>
!> Nada aquí usa constructores de arreglos con tipos que tengan componentes allocatable: gfortran
!> pierde memoria con ellos (ver tendroforge_database).
module tendroforge_query
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t
  use tendroforge_text, only: to_text
  implicit none
  private
  public :: table_t, column_t, condition_t, query_t, changes_t
  public :: operator(==), operator(/=), operator(<), operator(<=), operator(>), operator(>=)
  public :: operator(.and.), operator(.or.), operator(.not.)
  public :: is_null, is_not_null, like, ilike
  public :: db_fetch, db_insert, db_update, db_delete

  !> Marca el lugar de un parámetro hasta numerarlo al final. Ningún identificador válido la contiene.
  character(len=1), parameter :: MARK = achar(1)
  integer, parameter :: MAX_IDENTIFIER = 63  !< límite de PostgreSQL
  character(len=*), parameter :: IDENTIFIER_START = 'abcdefghijklmnopqrstuvwxyz_'
  character(len=*), parameter :: IDENTIFIER_REST = IDENTIFIER_START//'0123456789'

  !> Base de las tablas. Una tabla concreta la extiende con sus columnas como componentes.
  !> Lo privado lleva el prefijo tf_: Fortran no deja que una columna repita un nombre del tipo padre,
  !> ni aunque sea privado, y `name` es una columna de lo más común. Quedan reservados `init` y `column`.
  type :: table_t
    private
    character(len=:), allocatable :: tf_name
  contains
    procedure :: init => table_init
    procedure :: column => table_column
    procedure, private :: tf_quoted => table_quoted
  end type table_t

  type :: column_t
    private
    character(len=:), allocatable :: table, name
  contains
    procedure :: qualified
    procedure, private :: bare
  end type column_t

  !> Fragmento de WHERE con sus valores, en el orden en que aparecen.
  type :: condition_t
    private
    character(len=:), allocatable :: sql
    type(sql_params_t) :: params
  end type condition_t

  type :: query_t
    private
    character(len=:), allocatable :: table, columns, filter, order
    type(sql_params_t) :: params
    integer :: row_limit = -1, row_offset = -1
  contains
    procedure :: from => query_from
    procedure :: select => query_select
    procedure :: where => query_where
    procedure :: order_by => query_order_by
    procedure :: limit => query_limit
    procedure :: offset => query_offset
    procedure :: reset => query_reset
    procedure :: to_sql => query_to_sql
    procedure :: parameters => query_parameters
  end type query_t

  !> Columnas y valores para INSERT y UPDATE.
  type :: changes_t
    private
    character(len=:), allocatable :: table, names, assignments
    type(sql_params_t) :: params
    integer :: total = 0
  contains
    generic :: set => set_int, set_int64, set_real, set_text, set_logical
    procedure :: set_null
    procedure :: reset => changes_reset
    procedure :: count => count_changes
    procedure :: insert_sql
    procedure :: update_sql
    procedure, private :: set_int, set_int64, set_real, set_text, set_logical
    procedure, private :: record
  end type changes_t

  interface operator(==)
    module procedure eq_int, eq_int64, eq_real, eq_text, eq_logical
  end interface operator(==)
  interface operator(/=)
    module procedure ne_int, ne_int64, ne_real, ne_text, ne_logical
  end interface operator(/=)
  interface operator(<)
    module procedure lt_int, lt_int64, lt_real, lt_text
  end interface operator(<)
  interface operator(<=)
    module procedure le_int, le_int64, le_real, le_text
  end interface operator(<=)
  interface operator(>)
    module procedure gt_int, gt_int64, gt_real, gt_text
  end interface operator(>)
  interface operator(>=)
    module procedure ge_int, ge_int64, ge_real, ge_text
  end interface operator(>=)

  interface operator(.and.)
    module procedure both
  end interface operator(.and.)

  interface operator(.or.)
    module procedure either
  end interface operator(.or.)

  interface operator(.not.)
    module procedure negate
  end interface operator(.not.)

contains

  ! ---- Tablas y columnas ----

  subroutine table_init(self, name)
    class(table_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    call require_identifier(name)
    self%tf_name = name
  end subroutine table_init

  function table_column(self, name) result(column)
    class(table_t), intent(in) :: self
    character(len=*), intent(in) :: name
    type(column_t) :: column
    if (.not. allocated(self%tf_name)) error stop 'tendroforge: llama a init antes de definir columnas'
    call require_identifier(name)
    column%table = self%tf_name
    column%name = name
  end function table_column

  function table_quoted(self) result(text)
    class(table_t), intent(in) :: self
    character(len=:), allocatable :: text
    if (.not. allocated(self%tf_name)) error stop 'tendroforge: tabla sin init'
    text = '"'//self%tf_name//'"'
  end function table_quoted

  function qualified(self) result(text)
    class(column_t), intent(in) :: self
    character(len=:), allocatable :: text
    if (.not. allocated(self%name)) error stop 'tendroforge: columna sin definir'
    text = '"'//self%table//'"."'//self%name//'"'
  end function qualified

  function bare(self) result(text)
    class(column_t), intent(in) :: self
    character(len=:), allocatable :: text
    if (.not. allocated(self%name)) error stop 'tendroforge: columna sin definir'
    text = '"'//self%name//'"'
  end function bare

  !> Solo minúsculas, dígitos y guion bajo: así citarlo nunca cambia su significado. Un nombre
  !> inválido es un error de programación, no de datos.
  subroutine require_identifier(name)
    character(len=*), intent(in) :: name
    logical :: valid
    valid = len(name) > 0 .and. len(name) <= MAX_IDENTIFIER
    if (valid) valid = index(IDENTIFIER_START, name(1:1)) > 0 .and. verify(name, IDENTIFIER_REST) == 0
    if (.not. valid) error stop 'tendroforge: identificador SQL inválido: "'//name//'"'
  end subroutine require_identifier

  subroutine require_table(table, column)
    character(len=*), intent(in) :: table
    type(column_t), intent(in) :: column
    if (column%table == table .and. len(column%table) == len(table)) return
    error stop 'tendroforge: la columna "'//column%name//'" es de "'//column%table//'", no de "'//table//'"'
  end subroutine require_table

  ! ---- Condiciones ----

  function eq_int(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' = '//MARK
    call condition%params%add(value)
  end function eq_int
  function eq_int64(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer(int64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' = '//MARK
    call condition%params%add(value)
  end function eq_int64
  function eq_real(column, value) result(condition)
    type(column_t), intent(in) :: column
    real(real64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' = '//MARK
    call condition%params%add(value)
  end function eq_real
  function eq_text(column, value) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' = '//MARK
    call condition%params%add(value)
  end function eq_text
  function eq_logical(column, value) result(condition)
    type(column_t), intent(in) :: column
    logical, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' = '//MARK
    call condition%params%add(value)
  end function eq_logical
  function ne_int(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <> '//MARK
    call condition%params%add(value)
  end function ne_int
  function ne_int64(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer(int64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <> '//MARK
    call condition%params%add(value)
  end function ne_int64
  function ne_real(column, value) result(condition)
    type(column_t), intent(in) :: column
    real(real64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <> '//MARK
    call condition%params%add(value)
  end function ne_real
  function ne_text(column, value) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <> '//MARK
    call condition%params%add(value)
  end function ne_text
  function ne_logical(column, value) result(condition)
    type(column_t), intent(in) :: column
    logical, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <> '//MARK
    call condition%params%add(value)
  end function ne_logical
  function lt_int(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' < '//MARK
    call condition%params%add(value)
  end function lt_int
  function lt_int64(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer(int64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' < '//MARK
    call condition%params%add(value)
  end function lt_int64
  function lt_real(column, value) result(condition)
    type(column_t), intent(in) :: column
    real(real64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' < '//MARK
    call condition%params%add(value)
  end function lt_real
  function lt_text(column, value) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' < '//MARK
    call condition%params%add(value)
  end function lt_text
  function le_int(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <= '//MARK
    call condition%params%add(value)
  end function le_int
  function le_int64(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer(int64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <= '//MARK
    call condition%params%add(value)
  end function le_int64
  function le_real(column, value) result(condition)
    type(column_t), intent(in) :: column
    real(real64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <= '//MARK
    call condition%params%add(value)
  end function le_real
  function le_text(column, value) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' <= '//MARK
    call condition%params%add(value)
  end function le_text
  function gt_int(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' > '//MARK
    call condition%params%add(value)
  end function gt_int
  function gt_int64(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer(int64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' > '//MARK
    call condition%params%add(value)
  end function gt_int64
  function gt_real(column, value) result(condition)
    type(column_t), intent(in) :: column
    real(real64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' > '//MARK
    call condition%params%add(value)
  end function gt_real
  function gt_text(column, value) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' > '//MARK
    call condition%params%add(value)
  end function gt_text
  function ge_int(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer, intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' >= '//MARK
    call condition%params%add(value)
  end function ge_int
  function ge_int64(column, value) result(condition)
    type(column_t), intent(in) :: column
    integer(int64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' >= '//MARK
    call condition%params%add(value)
  end function ge_int64
  function ge_real(column, value) result(condition)
    type(column_t), intent(in) :: column
    real(real64), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' >= '//MARK
    call condition%params%add(value)
  end function ge_real
  function ge_text(column, value) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: value
    type(condition_t) :: condition
    condition%sql = column%qualified()//' >= '//MARK
    call condition%params%add(value)
  end function ge_text

  function both(left, right) result(condition)
    type(condition_t), intent(in) :: left, right
    type(condition_t) :: condition
    condition%sql = '('//left%sql//' AND '//right%sql//')'
    condition%params = left%params
    call condition%params%append(right%params)
  end function both

  function either(left, right) result(condition)
    type(condition_t), intent(in) :: left, right
    type(condition_t) :: condition
    condition%sql = '('//left%sql//' OR '//right%sql//')'
    condition%params = left%params
    call condition%params%append(right%params)
  end function either

  function negate(inner) result(condition)
    type(condition_t), intent(in) :: inner
    type(condition_t) :: condition
    condition%sql = 'NOT ('//inner%sql//')'
    condition%params = inner%params
  end function negate

  function is_null(column) result(condition)
    type(column_t), intent(in) :: column
    type(condition_t) :: condition
    condition%sql = column%qualified()//' IS NULL'
  end function is_null

  function is_not_null(column) result(condition)
    type(column_t), intent(in) :: column
    type(condition_t) :: condition
    condition%sql = column%qualified()//' IS NOT NULL'
  end function is_not_null

  !> El patrón es un valor más: % y _ del usuario actúan como comodines, pero no pueden alterar el SQL.
  function like(column, pattern) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: pattern
    type(condition_t) :: condition
    condition%sql = column%qualified()//' LIKE '//MARK
    call condition%params%add(pattern)
  end function like

  function ilike(column, pattern) result(condition)
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: pattern
    type(condition_t) :: condition
    condition%sql = column%qualified()//' ILIKE '//MARK
    call condition%params%add(pattern)
  end function ilike

  ! ---- SELECT ----

  subroutine query_from(self, table)
    class(query_t), intent(inout) :: self
    class(table_t), intent(in) :: table
    if (.not. allocated(table%tf_name)) error stop 'tendroforge: tabla sin init'
    self%table = table%tf_name
  end subroutine query_from

  !> Deja la consulta vacía para armar otra con la misma variable.
  subroutine query_reset(self)
    class(query_t), intent(inout) :: self
    type(sql_params_t) :: none
    if (allocated(self%table)) deallocate (self%table)
    if (allocated(self%columns)) deallocate (self%columns)
    if (allocated(self%filter)) deallocate (self%filter)
    if (allocated(self%order)) deallocate (self%order)
    self%params = none
    self%row_limit = -1
    self%row_offset = -1
  end subroutine query_reset

  !> Hasta 16 columnas; sin ninguna, SELECT *.
  subroutine query_select(self, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16)
    class(query_t), intent(inout) :: self
    type(column_t), intent(in) :: c1
    type(column_t), intent(in), optional :: c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16

    self%columns = ''
    call add(c1)
    if (present(c2)) call add(c2)
    if (present(c3)) call add(c3)
    if (present(c4)) call add(c4)
    if (present(c5)) call add(c5)
    if (present(c6)) call add(c6)
    if (present(c7)) call add(c7)
    if (present(c8)) call add(c8)
    if (present(c9)) call add(c9)
    if (present(c10)) call add(c10)
    if (present(c11)) call add(c11)
    if (present(c12)) call add(c12)
    if (present(c13)) call add(c13)
    if (present(c14)) call add(c14)
    if (present(c15)) call add(c15)
    if (present(c16)) call add(c16)

  contains

    subroutine add(column)
      type(column_t), intent(in) :: column
      call require_from(self)
      call require_table(self%table, column)
      if (len(self%columns) > 0) self%columns = self%columns//', '
      self%columns = self%columns//column%qualified()
    end subroutine add

  end subroutine query_select

  !> Llamarla varias veces combina las condiciones con AND.
  subroutine query_where(self, condition)
    class(query_t), intent(inout) :: self
    type(condition_t), intent(in) :: condition

    call require_from(self)
    if (allocated(self%filter)) then
      self%filter = self%filter//' AND '//condition%sql
    else
      self%filter = condition%sql
    end if
    call self%params%append(condition%params)
  end subroutine query_where

  subroutine query_order_by(self, column, descending)
    class(query_t), intent(inout) :: self
    type(column_t), intent(in) :: column
    logical, intent(in), optional :: descending
    character(len=:), allocatable :: term

    call require_from(self)
    call require_table(self%table, column)
    term = column%qualified()
    if (present(descending)) then
      if (descending) term = term//' DESC'
    end if
    if (allocated(self%order)) then
      self%order = self%order//', '//term
    else
      self%order = term
    end if
  end subroutine query_order_by

  subroutine query_limit(self, rows)
    class(query_t), intent(inout) :: self
    integer, intent(in) :: rows
    if (rows < 0) error stop 'tendroforge: limit negativo'
    self%row_limit = rows
  end subroutine query_limit

  subroutine query_offset(self, rows)
    class(query_t), intent(inout) :: self
    integer, intent(in) :: rows
    if (rows < 0) error stop 'tendroforge: offset negativo'
    self%row_offset = rows
  end subroutine query_offset

  function query_to_sql(self) result(sql)
    class(query_t), intent(in) :: self
    character(len=:), allocatable :: sql

    call require_from(self)
    sql = 'SELECT '
    if (allocated(self%columns)) then
      sql = sql//self%columns
    else
      sql = sql//'*'
    end if
    sql = sql//' FROM "'//self%table//'"'
    if (allocated(self%filter)) sql = sql//' WHERE '//self%filter
    if (allocated(self%order)) sql = sql//' ORDER BY '//self%order
    if (self%row_limit >= 0) sql = sql//' LIMIT '//to_text(self%row_limit)
    if (self%row_offset >= 0) sql = sql//' OFFSET '//to_text(self%row_offset)
    sql = numbered(sql)
  end function query_to_sql

  function query_parameters(self) result(params)
    class(query_t), intent(in) :: self
    type(sql_params_t) :: params
    params = self%params
  end function query_parameters

  subroutine require_from(query)
    class(query_t), intent(in) :: query
    if (.not. allocated(query%table)) error stop 'tendroforge: falta from(tabla) en la consulta'
  end subroutine require_from

  !> Cambia cada marca por $1, $2... en orden de aparición, que es el orden de los parámetros.
  function numbered(sql) result(text)
    character(len=*), intent(in) :: sql
    character(len=:), allocatable :: text
    integer :: i, start, count

    text = ''
    start = 1
    count = 0
    do i = 1, len(sql)
      if (sql(i:i) /= MARK) cycle
      count = count + 1
      text = text//sql(start:i - 1)//'$'//to_text(count)
      start = i + 1
    end do
    text = text//sql(start:)
  end function numbered

  subroutine db_fetch(query, result, error)
    type(query_t), intent(in) :: query
    type(result_t), intent(out) :: result
    type(error_t), allocatable, intent(out) :: error
    call db_query(query%to_sql(), query%params, result, error)
  end subroutine db_fetch

  ! ---- INSERT, UPDATE, DELETE ----

  subroutine set_int(self, column, value)
    class(changes_t), intent(inout) :: self
    type(column_t), intent(in) :: column
    integer, intent(in) :: value
    call self%record(column)
    call self%params%add(value)
  end subroutine set_int

  subroutine set_int64(self, column, value)
    class(changes_t), intent(inout) :: self
    type(column_t), intent(in) :: column
    integer(int64), intent(in) :: value
    call self%record(column)
    call self%params%add(value)
  end subroutine set_int64

  subroutine set_real(self, column, value)
    class(changes_t), intent(inout) :: self
    type(column_t), intent(in) :: column
    real(real64), intent(in) :: value
    call self%record(column)
    call self%params%add(value)
  end subroutine set_real

  subroutine set_text(self, column, value)
    class(changes_t), intent(inout) :: self
    type(column_t), intent(in) :: column
    character(len=*), intent(in) :: value
    call self%record(column)
    call self%params%add(value)
  end subroutine set_text

  subroutine set_logical(self, column, value)
    class(changes_t), intent(inout) :: self
    type(column_t), intent(in) :: column
    logical, intent(in) :: value
    call self%record(column)
    call self%params%add(value)
  end subroutine set_logical

  subroutine set_null(self, column)
    class(changes_t), intent(inout) :: self
    type(column_t), intent(in) :: column
    call self%record(column)
    call self%params%add_null()
  end subroutine set_null

  subroutine record(self, column)
    class(changes_t), intent(inout) :: self
    type(column_t), intent(in) :: column

    if (.not. allocated(self%table)) then
      self%table = column%table
      self%names = ''
      self%assignments = ''
    end if
    call require_table(self%table, column)
    if (self%total > 0) then
      self%names = self%names//', '
      self%assignments = self%assignments//', '
    end if
    self%names = self%names//column%bare()
    self%assignments = self%assignments//column%bare()//' = '//MARK
    self%total = self%total + 1
  end subroutine record

  subroutine changes_reset(self)
    class(changes_t), intent(inout) :: self
    type(sql_params_t) :: none
    if (allocated(self%table)) deallocate (self%table)
    if (allocated(self%names)) deallocate (self%names)
    if (allocated(self%assignments)) deallocate (self%assignments)
    self%params = none
    self%total = 0
  end subroutine changes_reset

  pure integer function count_changes(self)
    class(changes_t), intent(in) :: self
    count_changes = self%total
  end function count_changes

  function insert_sql(self, table) result(sql)
    class(changes_t), intent(in) :: self
    class(table_t), intent(in) :: table
    character(len=:), allocatable :: sql, marks
    integer :: i

    call require_changes(self, table)
    marks = ''
    do i = 1, self%total
      if (i > 1) marks = marks//', '
      marks = marks//MARK
    end do
    sql = numbered('INSERT INTO '//table%tf_quoted()//' ('//self%names//') VALUES ('//marks//')')
  end function insert_sql

  !> Los parámetros del SET van primero y los del WHERE después, como en el texto.
  function update_sql(self, table, condition) result(sql)
    class(changes_t), intent(in) :: self
    class(table_t), intent(in) :: table
    type(condition_t), intent(in) :: condition
    character(len=:), allocatable :: sql

    call require_changes(self, table)
    sql = numbered('UPDATE '//table%tf_quoted()//' SET '//self%assignments//' WHERE '//condition%sql)
  end function update_sql

  subroutine require_changes(changes, table)
    type(changes_t), intent(in) :: changes
    class(table_t), intent(in) :: table
    if (changes%total == 0) error stop 'tendroforge: no hay columnas que cambiar'
    if (changes%table /= table%tf_name .or. len(changes%table) /= len(table%tf_name)) then
      error stop 'tendroforge: los cambios son de "'//changes%table//'", no de "'//table%tf_name//'"'
    end if
  end subroutine require_changes

  !> `returning` pide de vuelta una columna de la fila insertada (el id, típicamente) en `result`.
  subroutine db_insert(table, changes, error, returning, result)
    class(table_t), intent(in) :: table
    type(changes_t), intent(in) :: changes
    type(error_t), allocatable, intent(out) :: error
    type(column_t), intent(in), optional :: returning
    type(result_t), intent(out), optional :: result
    type(result_t) :: ignored

    if (present(returning)) then
      if (.not. present(result)) error stop 'tendroforge: returning necesita result'
      call require_table(table%tf_name, returning)
      call db_query(changes%insert_sql(table)//' RETURNING '//returning%bare(), changes%params, result, error)
    else
      call db_execute(changes%insert_sql(table), changes%params, error)
      if (present(result)) result = ignored
    end if
  end subroutine db_insert

  !> La condición es obligatoria: un UPDATE sin WHERE por descuido cambia la tabla entera.
  subroutine db_update(table, changes, condition, error, affected)
    class(table_t), intent(in) :: table
    type(changes_t), intent(in) :: changes
    type(condition_t), intent(in) :: condition
    type(error_t), allocatable, intent(out) :: error
    integer, intent(out), optional :: affected
    type(sql_params_t) :: params

    params = changes%params
    call params%append(condition%params)
    call db_execute(changes%update_sql(table, condition), params, error, affected)
  end subroutine db_update

  subroutine db_delete(table, condition, error, affected)
    class(table_t), intent(in) :: table
    type(condition_t), intent(in) :: condition
    type(error_t), allocatable, intent(out) :: error
    integer, intent(out), optional :: affected
    call db_execute(numbered('DELETE FROM '//table%tf_quoted()//' WHERE '//condition%sql), condition%params, &
                    error, affected)
  end subroutine db_delete

end module tendroforge_query
