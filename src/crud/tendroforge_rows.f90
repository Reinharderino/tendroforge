!> Lo que hay detrás de db%query, db%one, db%value y db%run en un .f90f: ejecuta y entrega cada fila como
!> `fields_t`, para que un `type, json` se llene solo.
!>
!> La columna `precio_total` llena el campo `precioTotal`, o el campo `precio_total`.
module tendroforge_rows
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t
  use tendroforge_entity, only: iso_timestamp
  use tendroforge_error, only: error_t, fail
  use tendroforge_fields, only: fields_t, parse_int, parse_integer, parse_logical, parse_real, FIELD_ABSENT, &
                                FIELD_NULL, FIELD_PRESENT
  use tendroforge_query, only: query_t, db_fetch
  use tendroforge_text, only: to_text
  implicit none
  private
  public :: rows_t

  integer, parameter :: OID_TIMESTAMP = 1114, OID_TIMESTAMPTZ = 1184

  type, extends(fields_t) :: rows_t
    private
    type(result_t) :: result
    integer :: row = 1
    integer :: total = 0
  contains
    generic :: open => open_sql, open_query
    procedure :: count => count_rows
    procedure :: go
    procedure :: first
    procedure, nopass :: execute
    !> La primera columna de la primera fila.
    generic :: read_value => value_text, value_int, value_int64, value_real, value_logical
    procedure :: lookup
    procedure :: missing
    procedure :: mistyped
    procedure, private :: open_sql, open_query, single, text_at
    procedure, private :: value_text, value_int, value_int64, value_real, value_logical
  end type rows_t

contains

  subroutine open_sql(self, sql, error, params)
    class(rows_t), intent(inout) :: self
    character(len=*), intent(in) :: sql
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t), intent(in), optional :: params
    self%row = 1
    call db_query(sql, params, self%result, error)
    self%total = 0
    if (.not. allocated(error)) self%total = self%result%rows()
  end subroutine open_sql

  subroutine open_query(self, query, error)
    class(rows_t), intent(inout) :: self
    type(query_t), intent(in) :: query
    type(error_t), allocatable, intent(out) :: error
    self%row = 1
    call db_fetch(query, self%result, error)
    self%total = 0
    if (.not. allocated(error)) self%total = self%result%rows()
  end subroutine open_query

  subroutine execute(sql, error, params, affected)
    character(len=*), intent(in) :: sql
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t), intent(in), optional :: params
    integer, intent(out), optional :: affected
    call db_execute(sql, params, error, affected)
  end subroutine execute

  !> 0 si la consulta falló.
  integer function count_rows(self)
    class(rows_t), intent(in) :: self
    count_rows = self%total
  end function count_rows

  subroutine go(self, row)
    class(rows_t), intent(inout) :: self
    integer, intent(in) :: row
    self%row = row
  end subroutine go

  !> Para db%one: sin filas, el recurso no existe.
  subroutine first(self, error)
    class(rows_t), intent(inout) :: self
    type(error_t), allocatable, intent(inout) :: error
    self%row = 1
    if (self%total == 0) call fail(error, 'entity.not_found', 'El recurso no existe')
  end subroutine first

  function text_at(self, column) result(text)
    class(rows_t), intent(in) :: self
    integer, intent(in) :: column
    character(len=:), allocatable :: text
    text = self%result%cell_text(self%row, column)
    if (self%result%column_type(column) == OID_TIMESTAMP .or. self%result%column_type(column) == OID_TIMESTAMPTZ) then
      text = iso_timestamp(text)
    end if
  end function text_at

  subroutine lookup(self, name, text, state)
    class(rows_t), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: text
    integer, intent(out) :: state
    integer :: column

    column = self%result%find_column(snake_case(name))
    if (column == 0) column = self%result%find_column(name)
    text = ''
    if (column == 0) then
      state = FIELD_ABSENT
    else if (self%result%cell_is_null(self%row, column)) then
      state = FIELD_NULL
    else
      state = FIELD_PRESENT
      text = self%text_at(column)
    end if
  end subroutine lookup

  !> "precioTotal" -> "precio_total".
  pure function snake_case(name) result(text)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text
    integer :: i
    text = ''
    do i = 1, len(name)
      if (name(i:i) >= 'A' .and. name(i:i) <= 'Z') then
        if (i > 1) text = text//'_'
        text = text//achar(iachar(name(i:i)) + 32)
      else
        text = text//name(i:i)
      end if
    end do
  end function snake_case

  subroutine missing(self, name, state, error)
    class(rows_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer, intent(in) :: state
    type(error_t), allocatable, intent(inout) :: error
    if (state == FIELD_ABSENT) then
      call fail(error, 'db.missing_column', 'La consulta no trae una columna para el campo "'//name//'"')
    else
      call fail(error, 'db.unexpected_null', 'La fila '//to_text(self%row)//' trae NULL en "'//name// &
                '": declara el campo con optional')
    end if
  end subroutine missing

  subroutine mistyped(self, name, expected, error)
    class(rows_t), intent(in) :: self
    character(len=*), intent(in) :: name, expected
    type(error_t), allocatable, intent(inout) :: error
    call fail(error, 'db.unexpected_type', 'La fila '//to_text(self%row)//' no trae '//expected//' en "'//name//'"')
  end subroutine mistyped

  ! ---- db%value ----

  !> Texto del único valor. `empty` si es NULL.
  subroutine single(self, text, empty, error)
    class(rows_t), intent(inout) :: self
    character(len=:), allocatable, intent(out) :: text
    logical, intent(out) :: empty
    type(error_t), allocatable, intent(inout) :: error
    text = ''
    empty = .true.
    if (allocated(error)) return
    call self%first(error)
    if (allocated(error)) return
    empty = self%result%cell_is_null(1, 1)
    if (.not. empty) text = self%text_at(1)
  end subroutine single

  !> Con NULL, queda sin asignar.
  subroutine value_text(self, value, error)
    class(rows_t), intent(inout) :: self
    character(len=:), allocatable, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    logical :: empty
    call self%single(text, empty, error)
    if (.not. empty) call move_alloc(text, value)
  end subroutine value_text

  subroutine value_int(self, value, error)
    class(rows_t), intent(inout) :: self
    integer, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    logical :: empty, ok
    value = 0
    call self%single(text, empty, error)
    if (allocated(error)) return
    if (empty) then
      call fail(error, 'db.unexpected_null', 'db%value recibió NULL: usa coalesce en la consulta')
      return
    end if
    call parse_int(text, value, ok)
    if (.not. ok) call fail(error, 'db.unexpected_type', 'db%value no recibió un entero de 32 bits')
  end subroutine value_int

  subroutine value_int64(self, value, error)
    class(rows_t), intent(inout) :: self
    integer(int64), intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    logical :: empty, ok
    value = 0
    call self%single(text, empty, error)
    if (allocated(error)) return
    if (empty) then
      call fail(error, 'db.unexpected_null', 'db%value recibió NULL: usa coalesce en la consulta')
      return
    end if
    call parse_integer(text, value, ok)
    if (.not. ok) call fail(error, 'db.unexpected_type', 'db%value no recibió un entero')
  end subroutine value_int64

  subroutine value_real(self, value, error)
    class(rows_t), intent(inout) :: self
    real(real64), intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    logical :: empty, ok
    value = 0
    call self%single(text, empty, error)
    if (allocated(error)) return
    if (empty) then
      call fail(error, 'db.unexpected_null', 'db%value recibió NULL: usa coalesce en la consulta')
      return
    end if
    call parse_real(text, value, ok)
    if (.not. ok) call fail(error, 'db.unexpected_type', 'db%value no recibió un número')
  end subroutine value_real

  subroutine value_logical(self, value, error)
    class(rows_t), intent(inout) :: self
    logical, intent(out) :: value
    type(error_t), allocatable, intent(inout) :: error
    character(len=:), allocatable :: text
    logical :: empty, ok
    value = .false.
    call self%single(text, empty, error)
    if (allocated(error)) return
    if (empty) then
      call fail(error, 'db.unexpected_null', 'db%value recibió NULL: usa coalesce en la consulta')
      return
    end if
    call parse_logical(text, value, ok)
    if (.not. ok) call fail(error, 'db.unexpected_type', 'db%value no recibió un logical')
  end subroutine value_logical

end module tendroforge_rows
