!> PostgreSQL. Cada worker tiene una conexión propia, que se abre en la primera consulta: así nunca
!> se abre en el maestro antes del fork, donde la compartirían varios procesos.
!>
!> Los parámetros viajan aparte del SQL (`$1`, `$2`...): un valor nunca se interpreta como código.
!> Se arman con `sql_params_t` y no con un arreglo `[...]`: gfortran 13 y 14 pierden memoria con los
!> constructores de arreglos de tipos con componentes allocatable, y en un servidor eso no tiene techo.
!> Los resultados se copian a Fortran y se libera la memoria de libpq en el acto.
!>
!> Si la conexión se corta, la consulta en curso falla con `db.unavailable` y la siguiente reconecta.
!> No se reintenta sola: la sentencia pudo haberse aplicado antes del corte.
module tendroforge_database
  use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_int, c_null_char, c_null_ptr, c_ptr
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use tendroforge_app, only: app_t, next_t
  use tendroforge_config, only: config_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_health, only: add_readiness_check
  use tendroforge_http, only: request_t, response_t
  use tendroforge_log, only: log_error, log_info
  use tendroforge_text, only: from_c_buffer, from_c_string, string_t, to_text
  implicit none
  private
  public :: sql_params_t, result_t, use_database
  public :: db_query, db_execute, db_begin, db_commit, db_rollback, run_migrations, db_disconnect

  integer, parameter :: NOT_IN_TRANSACTION = 0, FAILED_TRANSACTION = 2
  integer, parameter :: INITIAL_PARAMS = 8, INITIAL_BUFFER = 256

  !> Valores para `$1`, `$2`... en orden. Por dentro, solo arreglos intrínsecos: cada valor va en
  !> `buffer` terminado en nulo, como lo pide libpq.
  type :: sql_params_t
    private
    character(len=:), allocatable :: buffer
    integer(c_int), allocatable :: offsets(:), nulls(:)
    integer :: used = 0
    integer :: total = 0
    integer :: invalid = 0  !< primer parámetro con un byte nulo, que PostgreSQL no admite en texto
  contains
    generic :: add => add_text, add_int, add_int64, add_real, add_logical
    procedure :: add_value
    procedure :: add_null
    procedure :: append
    procedure :: count => count_params
    procedure :: value_at
    procedure :: is_null_at
    procedure, private :: add_text, add_int, add_int64, add_real, add_logical
    procedure, private :: push
  end type sql_params_t

  !> Filas de una consulta. Pedir una columna que no existe, o leer un NULL sin mirar `is_null`, son
  !> errores de programación y detienen el proceso.
  type :: result_t
    private
    type(string_t), allocatable :: names(:)
    type(string_t), allocatable :: cells(:, :)  !< (columna, fila)
    logical, allocatable :: nulls(:, :)
    integer, allocatable :: types(:)           !< OID del tipo de cada columna
  contains
    procedure :: rows
    procedure :: columns
    procedure :: is_null
    procedure :: as_text
    procedure :: as_int
    procedure :: as_int64
    procedure :: as_real
    procedure :: as_logical
    procedure :: find_column     !< posición de una columna, o 0
    procedure :: column_type
    procedure :: cell_text       !< por posición: para leer muchas filas sin buscar la columna en cada una
    procedure :: cell_is_null
    procedure, private :: cell
    procedure, private :: column_of
  end type result_t

  ! Estado del worker. Atiende una petición a la vez, así que basta una conexión sin bloqueos.
  type(c_ptr), save :: connection = c_null_ptr
  logical, save :: configured = .false.
  character(len=:), allocatable, save :: url
  integer, save :: connect_timeout_s = 0, statement_timeout_ms = 0

  interface
    type(c_ptr) function tendroforge_pg_connect(url, connect_timeout_s) bind(C)
      import :: c_char, c_int, c_ptr
      character(kind=c_char), intent(in) :: url(*)
      integer(c_int), value :: connect_timeout_s
    end function tendroforge_pg_connect
    integer(c_int) function tendroforge_pg_is_ok(connection) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: connection
    end function tendroforge_pg_is_ok
    type(c_ptr) function tendroforge_pg_exec(connection, sql, count, values, offsets, nulls) bind(C)
      import :: c_char, c_int, c_ptr
      type(c_ptr), value :: connection
      character(kind=c_char), intent(in) :: sql(*), values(*)
      integer(c_int), value :: count
      integer(c_int), intent(in) :: offsets(*), nulls(*)
    end function tendroforge_pg_exec
    integer(c_int) function tendroforge_pg_succeeded(result) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: result
    end function tendroforge_pg_succeeded
    type(c_ptr) function tendroforge_pg_sqlstate(result) bind(C)
      import :: c_ptr
      type(c_ptr), value :: result
    end function tendroforge_pg_sqlstate
    integer(c_int) function tendroforge_pg_transaction_state(connection) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: connection
    end function tendroforge_pg_transaction_state

    subroutine pq_reset(connection) bind(C, name='PQreset')
      import :: c_ptr
      type(c_ptr), value :: connection
    end subroutine pq_reset
    type(c_ptr) function pq_error_message(connection) bind(C, name='PQerrorMessage')
      import :: c_ptr
      type(c_ptr), value :: connection
    end function pq_error_message
    type(c_ptr) function pq_result_error_message(result) bind(C, name='PQresultErrorMessage')
      import :: c_ptr
      type(c_ptr), value :: result
    end function pq_result_error_message
    subroutine pq_clear(result) bind(C, name='PQclear')
      import :: c_ptr
      type(c_ptr), value :: result
    end subroutine pq_clear
    integer(c_int) function pq_ntuples(result) bind(C, name='PQntuples')
      import :: c_int, c_ptr
      type(c_ptr), value :: result
    end function pq_ntuples
    integer(c_int) function pq_nfields(result) bind(C, name='PQnfields')
      import :: c_int, c_ptr
      type(c_ptr), value :: result
    end function pq_nfields
    type(c_ptr) function pq_fname(result, column) bind(C, name='PQfname')
      import :: c_int, c_ptr
      type(c_ptr), value :: result
      integer(c_int), value :: column
    end function pq_fname
    integer(c_int) function pq_ftype(result, column) bind(C, name='PQftype')
      import :: c_int, c_ptr
      type(c_ptr), value :: result
      integer(c_int), value :: column
    end function pq_ftype
    type(c_ptr) function pq_getvalue(result, row, column) bind(C, name='PQgetvalue')
      import :: c_int, c_ptr
      type(c_ptr), value :: result
      integer(c_int), value :: row, column
    end function pq_getvalue
    integer(c_int) function pq_getlength(result, row, column) bind(C, name='PQgetlength')
      import :: c_int, c_ptr
      type(c_ptr), value :: result
      integer(c_int), value :: row, column
    end function pq_getlength
    integer(c_int) function pq_getisnull(result, row, column) bind(C, name='PQgetisnull')
      import :: c_int, c_ptr
      type(c_ptr), value :: result
      integer(c_int), value :: row, column
    end function pq_getisnull
    type(c_ptr) function pq_cmd_tuples(result) bind(C, name='PQcmdTuples')
      import :: c_ptr
      type(c_ptr), value :: result
    end function pq_cmd_tuples
    !> Protocolo simple: admite varias sentencias en un texto, pero no parámetros. Solo para migraciones.
    type(c_ptr) function pq_exec(connection, sql) bind(C, name='PQexec')
      import :: c_char, c_ptr
      type(c_ptr), value :: connection
      character(kind=c_char), intent(in) :: sql(*)
    end function pq_exec
    subroutine pq_finish(connection) bind(C, name='PQfinish')
      import :: c_ptr
      type(c_ptr), value :: connection
    end subroutine pq_finish
  end interface

  interface
    !> Aplica las migraciones pendientes de `directory` (implementada en tendroforge_migrations).
    module subroutine run_migrations(directory, error)
      character(len=*), intent(in) :: directory
      type(error_t), allocatable, intent(out) :: error
    end subroutine run_migrations
  end interface

contains

  !> Activa la base si DATABASE_URL está definida; si no, no hace nada. Registra un middleware que
  !> revierte las transacciones que un handler deje abiertas, y la comprobación de /health/ready.
  !> Después aplica las migraciones pendientes (salvo DATABASE_MIGRATE=false): llámala en main, antes
  !> de run_server, para que corran una vez en el maestro y no en cada worker.
  subroutine use_database(app, config, error)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    type(error_t), allocatable, intent(out) :: error

    if (.not. allocated(config%database_url)) return
    if (len(config%database_url) == 0) return
    url = config%database_url
    connect_timeout_s = config%database_connect_timeout_s
    statement_timeout_ms = config%database_statement_timeout_ms
    configured = .true.
    call app%use(guard_transaction)
    call add_readiness_check(is_reachable)
    if (config%database_migrate .and. allocated(config%migrations_dir)) then
      call run_migrations(config%migrations_dir, error)
    end if
  end subroutine use_database

  subroutine db_query(sql, params, result, error)
    character(len=*), intent(in) :: sql
    type(sql_params_t), intent(in), optional :: params
    type(result_t), intent(out) :: result
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: none

    call ensure_connection(error)
    if (allocated(error)) return
    if (present(params)) then
      call run(sql, params, error, result=result)
    else
      call run(sql, none, error, result=result)
    end if
  end subroutine db_query

  !> Para sentencias sin filas de vuelta. `affected` cuenta las filas insertadas, cambiadas o borradas.
  subroutine db_execute(sql, params, error, affected)
    character(len=*), intent(in) :: sql
    type(sql_params_t), intent(in), optional :: params
    type(error_t), allocatable, intent(out) :: error
    integer, intent(out), optional :: affected
    type(sql_params_t) :: none

    call ensure_connection(error)
    if (allocated(error)) return
    if (present(params)) then
      call run(sql, params, error, affected=affected)
    else
      call run(sql, none, error, affected=affected)
    end if
  end subroutine db_execute

  subroutine db_begin(error)
    type(error_t), allocatable, intent(out) :: error
    call db_execute('BEGIN', error=error)
  end subroutine db_begin

  !> Si algo falló dentro de la transacción, PostgreSQL convierte el COMMIT en ROLLBACK sin avisar.
  !> Aquí se avisa: `error` vuelve con `db.rolled_back`.
  subroutine db_commit(error)
    type(error_t), allocatable, intent(out) :: error

    call ensure_connection(error)
    if (allocated(error)) return
    if (tendroforge_pg_transaction_state(connection) == FAILED_TRANSACTION) then
      call db_rollback()
      call fail(error, 'db.rolled_back', 'La transacción falló antes del COMMIT y se revirtió')
      return
    end if
    call db_execute('COMMIT', error=error)
  end subroutine db_commit

  !> Cierra la conexión de este proceso; la próxima consulta abre otra. El maestro la llama antes del
  !> fork para que ningún worker herede su socket.
  subroutine db_disconnect()
    if (.not. c_associated(connection)) return
    call pq_finish(connection)
    connection = c_null_ptr
  end subroutine db_disconnect

  !> No falla: si no hay transacción o la conexión se cortó, no queda nada que revertir.
  subroutine db_rollback()
    type(error_t), allocatable :: error
    type(sql_params_t) :: none

    if (.not. c_associated(connection)) return
    if (tendroforge_pg_transaction_state(connection) == NOT_IN_TRANSACTION) return
    call run('ROLLBACK', none, error)
  end subroutine db_rollback

  recursive subroutine guard_transaction(request, response, next)
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    class(next_t), intent(in) :: next

    call next%run(request, response)
    if (.not. c_associated(connection)) return
    if (tendroforge_pg_transaction_state(connection) == NOT_IN_TRANSACTION) return
    call log_error('request '//request%id//' left a transaction open; rolled back')
    call db_rollback()
  end subroutine guard_transaction

  logical function is_reachable()
    type(error_t), allocatable :: error
    call db_execute('SELECT 1', error=error)
    is_reachable = .not. allocated(error)
  end function is_reachable

  subroutine ensure_connection(error)
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: none

    if (.not. configured) then
      call fail(error, 'db.not_configured', 'La base de datos no está activada: falta use_database o DATABASE_URL')
      return
    end if
    if (c_associated(connection)) then
      if (tendroforge_pg_is_ok(connection) /= 0) return
      call pq_reset(connection)
    else
      connection = tendroforge_pg_connect(url//c_null_char, int(connect_timeout_s, c_int))
      if (.not. c_associated(connection)) error stop 'tendroforge: sin memoria para conectar a PostgreSQL'
    end if
    if (tendroforge_pg_is_ok(connection) == 0) then
      call fail(error, 'db.unavailable', 'No se pudo conectar a PostgreSQL: '// &
                first_line(from_c_string(pq_error_message(connection))))
      return
    end if
    if (statement_timeout_ms > 0) then
      call run('SET statement_timeout = '//to_text(statement_timeout_ms), none, error)
    end if
  end subroutine ensure_connection

  !> Ejecuta con la conexión ya abierta.
  subroutine run(sql, params, error, result, affected)
    character(len=*), intent(in) :: sql
    type(sql_params_t), intent(in) :: params
    type(error_t), allocatable, intent(out) :: error
    type(result_t), intent(out), optional :: result
    integer, intent(out), optional :: affected
    character(len=:), allocatable :: count_text
    integer(c_int) :: no_offsets(1), no_nulls(1)
    type(c_ptr) :: answer
    integer :: status

    if (params%invalid > 0) then
      call fail(error, 'db.invalid_parameter', 'El parámetro $'//to_text(params%invalid)//' contiene un byte nulo')
      return
    end if
    if (params%total == 0) then
      no_offsets = 0
      no_nulls = 0
      answer = tendroforge_pg_exec(connection, sql//c_null_char, 0_c_int, c_null_char, no_offsets, no_nulls)
    else
      answer = tendroforge_pg_exec(connection, sql//c_null_char, int(params%total, c_int), params%buffer, &
                                   params%offsets, params%nulls)
    end if
    if (.not. c_associated(answer)) then
      call fail(error, 'db.unavailable', first_line(from_c_string(pq_error_message(connection))))
      return
    end if
    if (tendroforge_pg_succeeded(answer) == 0) then
      call fail(error, error_code(from_c_string(tendroforge_pg_sqlstate(answer))), &
                first_line(from_c_string(pq_result_error_message(answer))))
      call pq_clear(answer)
      return
    end if
    if (present(result)) call copy_rows(answer, result)
    if (present(affected)) then
      count_text = from_c_string(pq_cmd_tuples(answer))
      affected = 0
      if (len(count_text) > 0) read (count_text, *, iostat=status) affected
    end if
    call pq_clear(answer)
  end subroutine run

  subroutine copy_rows(answer, result)
    type(c_ptr), intent(in) :: answer
    type(result_t), intent(out) :: result
    integer :: row, column, total_rows, total_columns

    total_rows = pq_ntuples(answer)
    total_columns = pq_nfields(answer)
    allocate (result%names(total_columns), result%cells(total_columns, total_rows), &
              result%nulls(total_columns, total_rows), result%types(total_columns))
    do column = 1, total_columns
      result%names(column)%text = from_c_string(pq_fname(answer, int(column - 1, c_int)))
      result%types(column) = int(pq_ftype(answer, int(column - 1, c_int)))
    end do
    do row = 1, total_rows
      do column = 1, total_columns
        result%nulls(column, row) = pq_getisnull(answer, int(row - 1, c_int), int(column - 1, c_int)) /= 0
        if (result%nulls(column, row)) then
          result%cells(column, row)%text = ''
        else
          result%cells(column, row)%text = from_c_buffer(pq_getvalue(answer, int(row - 1, c_int), &
            int(column - 1, c_int)), int(pq_getlength(answer, int(row - 1, c_int), int(column - 1, c_int))))
        end if
      end do
    end do
  end subroutine copy_rows

  !> Códigos estables para los SQLSTATE que un handler suele querer distinguir.
  function error_code(sqlstate) result(code)
    character(len=*), intent(in) :: sqlstate
    character(len=:), allocatable :: code

    if (len(sqlstate) /= 5) then
      code = 'db.unavailable'  ! sin SQLSTATE: el error no vino del servidor
      return
    end if
    select case (sqlstate)
    case ('23505'); code = 'db.unique_violation'
    case ('23503'); code = 'db.foreign_key_violation'
    case ('23502'); code = 'db.not_null_violation'
    case ('23514'); code = 'db.check_violation'
    case ('57014'); code = 'db.timeout'
    case ('40001'); code = 'db.serialization_failure'
    case ('40P01'); code = 'db.deadlock'
    case ('57P01', '57P02', '57P03'); code = 'db.unavailable'
    case default
      if (sqlstate(1:2) == '08') then
        code = 'db.unavailable'
      else if (sqlstate(1:2) == '22') then
        code = 'db.invalid_value'  ! fecha imposible, número fuera de rango, uuid mal formado...
      else
        code = 'db.error'
      end if
    end select
  end function error_code

  !> Los mensajes de libpq traen saltos de línea y detalles en varias líneas; para el log basta la primera.
  pure function first_line(text) result(line)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: line
    integer :: newline
    newline = index(text, achar(10))
    if (newline > 0) then
      line = text(:newline - 1)
    else
      line = trim(text)
    end if
  end function first_line

  ! ---- Parámetros ----

  subroutine add_text(self, value)
    class(sql_params_t), intent(inout) :: self
    character(len=*), intent(in) :: value
    if (self%invalid == 0 .and. index(value, char(0)) > 0) self%invalid = self%total + 1
    call self%push(value, .false.)
  end subroutine add_text

  subroutine add_int(self, value)
    class(sql_params_t), intent(inout) :: self
    integer, intent(in) :: value
    call self%push(to_text(value), .false.)
  end subroutine add_int

  subroutine add_int64(self, value)
    class(sql_params_t), intent(inout) :: self
    integer(int64), intent(in) :: value
    character(len=24) :: buffer
    write (buffer, '(i0)') value
    call self%push(trim(buffer), .false.)
  end subroutine add_int64

  !> 17 cifras significativas: un real64 vuelve idéntico de la base.
  subroutine add_real(self, value)
    class(sql_params_t), intent(inout) :: self
    real(real64), intent(in) :: value
    character(len=32) :: buffer
    write (buffer, '(es26.17e3)') value
    call self%push(trim(adjustl(buffer)), .false.)
  end subroutine add_real

  subroutine add_logical(self, value)
    class(sql_params_t), intent(inout) :: self
    logical, intent(in) :: value
    if (value) then
      call self%push('true', .false.)
    else
      call self%push('false', .false.)
    end if
  end subroutine add_logical

  !> Cualquier valor simple. Un `allocatable` sin asignar llega como argumento ausente, y va como NULL.
  subroutine add_value(self, value)
    class(sql_params_t), intent(inout) :: self
    class(*), intent(in), optional :: value
    if (.not. present(value)) then
      call self%add_null()
      return
    end if
    select type (value)
    type is (character(len=*)); call self%add(value)
    type is (integer(int32)); call self%add(value)
    type is (integer(int64)); call self%add(value)
    type is (real(real64)); call self%add(value)
    type is (real(real32)); call self%add(real(value, real64))
    type is (logical); call self%add(value)
    type is (string_t); call self%add(value%text)
    class default; error stop 'tendroforge: un parámetro de db% debe ser un número, un texto o un logical'
    end select
  end subroutine add_value

  subroutine add_null(self)
    class(sql_params_t), intent(inout) :: self
    call self%push('', .true.)
  end subroutine add_null

  !> Agrega al final los valores de `other`, en orden. Lo usa el query builder al combinar condiciones.
  subroutine append(self, other)
    class(sql_params_t), intent(inout) :: self
    type(sql_params_t), intent(in) :: other
    integer :: i

    do i = 1, other%total
      if (self%invalid == 0 .and. other%invalid == i) self%invalid = self%total + 1
      call self%push(other%value_at(i), other%nulls(i) /= 0)
    end do
  end subroutine append

  !> Valor del parámetro `$position` tal como se enviará; vacío si es NULL.
  function value_at(self, position) result(value)
    class(sql_params_t), intent(in) :: self
    integer, intent(in) :: position
    character(len=:), allocatable :: value
    integer :: start, finish

    if (position < 1 .or. position > self%total) error stop 'tendroforge: parámetro fuera de rango'
    start = self%offsets(position) + 1
    finish = start + index(self%buffer(start:self%used), c_null_char) - 2
    value = self%buffer(start:finish)
  end function value_at

  logical function is_null_at(self, position)
    class(sql_params_t), intent(in) :: self
    integer, intent(in) :: position
    if (position < 1 .or. position > self%total) error stop 'tendroforge: parámetro fuera de rango'
    is_null_at = self%nulls(position) /= 0
  end function is_null_at

  pure integer function count_params(self)
    class(sql_params_t), intent(in) :: self
    count_params = self%total
  end function count_params

  !> Duplicar capacidad deja en lineal el costo de agregar muchos valores.
  subroutine push(self, value, is_null)
    class(sql_params_t), intent(inout) :: self
    character(len=*), intent(in) :: value
    logical, intent(in) :: is_null
    character(len=:), allocatable :: wider
    integer(c_int), allocatable :: longer(:)

    if (.not. allocated(self%offsets)) then
      allocate (self%offsets(INITIAL_PARAMS), self%nulls(INITIAL_PARAMS))
      allocate (character(len=INITIAL_BUFFER) :: self%buffer)
    end if
    if (self%total == size(self%offsets)) then
      allocate (longer(2*size(self%offsets)))
      longer(:self%total) = self%offsets(:self%total)
      call move_alloc(longer, self%offsets)
      allocate (longer(2*size(self%nulls)))
      longer(:self%total) = self%nulls(:self%total)
      call move_alloc(longer, self%nulls)
    end if
    if (self%used + len(value) + 1 > len(self%buffer)) then
      allocate (character(len=2*(self%used + len(value) + 1)) :: wider)
      wider(:self%used) = self%buffer(:self%used)
      call move_alloc(wider, self%buffer)
    end if
    self%total = self%total + 1
    self%offsets(self%total) = self%used
    self%nulls(self%total) = merge(1, 0, is_null)
    self%buffer(self%used + 1:self%used + len(value) + 1) = value//c_null_char
    self%used = self%used + len(value) + 1
  end subroutine push

  ! ---- Lectura de resultados ----

  pure integer function rows(self)
    class(result_t), intent(in) :: self
    rows = 0
    if (allocated(self%cells)) rows = size(self%cells, 2)
  end function rows

  pure integer function columns(self)
    class(result_t), intent(in) :: self
    columns = 0
    if (allocated(self%names)) columns = size(self%names)
  end function columns

  integer function column_of(self, name)
    class(result_t), intent(in) :: self
    character(len=*), intent(in) :: name
    column_of = self%find_column(name)
    if (column_of == 0) error stop 'tendroforge: la consulta no tiene la columna "'//name//'"'
  end function column_of

  pure integer function find_column(self, name)
    class(result_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer :: i

    find_column = 0
    do i = 1, size(self%names)
      if (len(self%names(i)%text) /= len(name)) cycle
      if (self%names(i)%text /= name) cycle
      find_column = i
      return
    end do
  end function find_column

  pure integer function column_type(self, column)
    class(result_t), intent(in) :: self
    integer, intent(in) :: column
    column_type = self%types(column)
  end function column_type

  pure function cell_text(self, row, column) result(text)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row, column
    character(len=:), allocatable :: text
    text = self%cells(column, row)%text
  end function cell_text

  pure logical function cell_is_null(self, row, column)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row, column
    cell_is_null = self%nulls(column, row)
  end function cell_is_null

  logical function is_null(self, row, name)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    integer :: column

    column = self%column_of(name)
    if (row < 1 .or. row > self%rows()) error stop 'tendroforge: fila '//to_text(row)//' fuera del resultado'
    is_null = self%nulls(column, row)
  end function is_null

  function cell(self, row, name) result(text)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text

    if (self%is_null(row, name)) error stop 'tendroforge: la columna "'//name//'" es NULL; consulta is_null antes'
    text = self%cells(self%column_of(name), row)%text
  end function cell

  function as_text(self, row, name) result(text)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text
    text = self%cell(row, name)
  end function as_text

  integer function as_int(self, row, name)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    integer(int64) :: wide

    wide = self%as_int64(row, name)
    if (wide < -huge(as_int) - 1 .or. wide > huge(as_int)) error stop 'tendroforge: "'//name//'" no cabe en integer'
    as_int = int(wide)
  end function as_int

  integer(int64) function as_int64(self, row, name)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text
    integer :: status

    text = self%cell(row, name)
    status = 1
    ! `read` aceptaría "1 2" o "3*4": antes se exige un entero con signo opcional.
    if (len(text) > 0) then
      if (verify(text(2:), '0123456789') == 0 .and. verify(text(1:1), '-0123456789') == 0) then
        read (text, *, iostat=status) as_int64
      end if
    end if
    if (status /= 0) error stop 'tendroforge: la columna "'//name//'" no es entera: "'//text//'"'
  end function as_int64

  real(real64) function as_real(self, row, name)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text
    integer :: status

    text = self%cell(row, name)
    read (text, *, iostat=status) as_real
    if (status /= 0) error stop 'tendroforge: la columna "'//name//'" no es numérica: "'//text//'"'
  end function as_real

  logical function as_logical(self, row, name)
    class(result_t), intent(in) :: self
    integer, intent(in) :: row
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text

    text = self%cell(row, name)
    if (text == 't' .and. len(text) == 1) then
      as_logical = .true.
    else if (text == 'f' .and. len(text) == 1) then
      as_logical = .false.
    else
      error stop 'tendroforge: la columna "'//name//'" no es booleana: "'//text//'"'
    end if
  end function as_logical

end module tendroforge_database
