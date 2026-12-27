!> Necesita un PostgreSQL de pruebas en DATABASE_URL. Sin él falla, no se omite: una prueba omitida en
!> silencio es una prueba que nadie corre.
program test_database
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_begin, db_commit, db_execute, db_query, db_rollback, result_t, sql_params_t, &
                                  use_database
  use tendroforge_error, only: error_t
  use tendroforge_health, only: register_health
  use tendroforge_http, only: new_request, request_t, response_t
  implicit none

  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error
  type(result_t) :: result

  call db_query('select 1', result=result, error=error)
  call check('sin use_database no hay base', has_code(error, 'db.not_configured'))

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_database necesita DATABASE_URL (un PostgreSQL de pruebas)'
  config%database_statement_timeout_ms = 300
  call use_database(app, config, error)
  if (allocated(error)) error stop 'use_database'
  call register_health(app)
  call app%get('/olvida', forget_transaction)

  call test_types()
  call test_injection()
  call test_constraints()
  call test_transactions()
  call test_transaction_guard()
  call test_timeout()
  call test_readiness()
  call test_reconnect()
  call finish()

contains

  logical function has_code(error, code)
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: code
    has_code = allocated(error)
    if (has_code) has_code = error%code == code
  end function has_code

  subroutine must(error, step)
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: step
    if (allocated(error)) then
      call check(step//': '//error%code//' '//error%message, .false.)
      call finish()
    end if
  end subroutine must

  subroutine test_types()
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(sql_params_t) :: params, zero_byte

    call params%add('José ñandú 日本')
    call params%add(-42)
    call params%add(9007199254740993_int64)
    call params%add(1.5_real64)
    call params%add(.true.)
    call params%add_null()
    call db_query('select $1::text as texto, $2::int as entero, $3::bigint as grande, $4::float8 as real, '// &
                  '$5::bool as logico, $6::text as nulo', params, result, error)
    call must(error, 'tipos')
    call check('una fila', result%rows() == 1 .and. result%columns() == 6)
    call check_text('texto UTF-8', result%as_text(1, 'texto'), 'José ñandú 日本')
    call check('entero', result%as_int(1, 'entero') == -42)
    call check('bigint sin perder precision', result%as_int64(1, 'grande') == 9007199254740993_int64)
    call check('real', abs(result%as_real(1, 'real') - 1.5_real64) < 1e-12_real64)
    call check('logico', result%as_logical(1, 'logico'))
    call check('nulo', result%is_null(1, 'nulo') .and. .not. result%is_null(1, 'texto'))

    call test_many_params()
    call db_query('select generate_series(1, 3) as n', result=result, error=error)
    call must(error, 'varias filas')
    call check('tres filas', result%rows() == 3 .and. result%as_int(3, 'n') == 3)
    call db_query('select 1 as n where false', result=result, error=error)
    call check('sin filas', .not. allocated(error) .and. result%rows() == 0)

    call zero_byte%add('a'//char(0)//'b')
    call db_query('select $1::text', zero_byte, result, error)
    call check('rechaza bytes nulos', has_code(error, 'db.invalid_parameter'))
    call db_query('select from_tabla_que_no_existe', result=result, error=error)
    call check('SQL invalido es error', has_code(error, 'db.error'))
  end subroutine test_types

  subroutine test_many_params()
    type(sql_params_t) :: many
    type(error_t), allocatable :: error
    type(result_t) :: result
    character(len=:), allocatable :: sql
    character(len=8) :: number
    integer :: i

    sql = 'select 0'
    do i = 1, 40
      call many%add(i)
      write (number, '(i0)') i
      sql = sql//' + $'//trim(number)//'::int'
    end do
    call db_query(sql//' as total', many, result, error)
    call must(error, 'muchos parametros')
    call check('40 parametros', result%as_int(1, 'total') == 820)
    call db_query(sql//' as total', many, result, error)
    call check('los parametros se pueden reutilizar', .not. allocated(error) .and. result%as_int(1, 'total') == 820)
  end subroutine test_many_params

  subroutine test_injection()
    character(len=*), parameter :: ATTACK = "x'); drop table notas; --"
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(sql_params_t) :: two, one
    integer :: affected

    call db_execute('create temp table notas (id serial primary key, texto text not null unique)', error=error)
    call must(error, 'crear tabla')
    call two%add(ATTACK)
    call two%add('otra')
    call db_execute('insert into notas (texto) values ($1), ($2)', two, error, affected)
    call must(error, 'insertar')
    call check('filas afectadas', affected == 2)
    call one%add(ATTACK)
    call db_query('select texto from notas where texto = $1', one, result, error)
    call must(error, 'leer')
    call check('el parametro es dato, no SQL', result%rows() == 1)
    if (result%rows() == 1) call check_text('se guarda literal', result%as_text(1, 'texto'), ATTACK)
  end subroutine test_injection

  subroutine test_constraints()
    type(error_t), allocatable :: error
    type(sql_params_t) :: duplicate, missing
    call duplicate%add('otra')
    call db_execute('insert into notas (texto) values ($1)', duplicate, error)
    call check('violacion de unicidad', has_code(error, 'db.unique_violation'))
    call missing%add_null()
    call db_execute('insert into notas (texto) values ($1)', missing, error)
    call check('violacion de no nulo', has_code(error, 'db.not_null_violation'))
  end subroutine test_constraints

  integer function count_notes()
    type(error_t), allocatable :: error
    type(result_t) :: result
    call db_query('select count(*) as n from notas', result=result, error=error)
    call must(error, 'contar')
    count_notes = result%as_int(1, 'n')
  end function count_notes

  subroutine test_transactions()
    type(error_t), allocatable :: error
    type(sql_params_t) :: duplicate
    integer :: before

    call duplicate%add('otra')
    before = count_notes()
    call db_begin(error)
    call must(error, 'begin')
    call db_execute("insert into notas (texto) values ('revertida')", error=error)
    call db_rollback()
    call check('rollback descarta', count_notes() == before)

    call db_begin(error)
    call db_execute("insert into notas (texto) values ('confirmada')", error=error)
    call db_commit(error)
    call check('commit guarda', .not. allocated(error) .and. count_notes() == before + 1)

    call db_begin(error)
    call db_execute("insert into notas (texto) values ('perdida')", error=error)
    call db_execute('insert into notas (texto) values ($1)', duplicate, error)
    call db_commit(error)
    call check('commit tras un error avisa que se revirtio', has_code(error, 'db.rolled_back'))
    call check('y no guarda nada', count_notes() == before + 1)
  end subroutine test_transactions

  subroutine forget_transaction(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    call db_begin(error)
    call db_execute("insert into notas (texto) values ('olvidada')", error=error)
    if (request%method /= '') call response%text('ok')
  end subroutine forget_transaction

  subroutine test_transaction_guard()
    type(request_t) :: request
    type(response_t) :: response
    integer :: before

    before = count_notes()
    request = new_request('GET', '/olvida')
    call app%handle(request, response)
    call check('una transaccion olvidada se revierte al terminar la peticion', count_notes() == before)
  end subroutine test_transaction_guard

  subroutine test_timeout()
    type(error_t), allocatable :: error
    type(result_t) :: result
    call db_query('select pg_sleep(2)', result=result, error=error)
    call check('statement_timeout corta consultas lentas', has_code(error, 'db.timeout'))
    call db_query('select 1 as n', result=result, error=error)
    call check('y la conexion sigue sirviendo', .not. allocated(error))
  end subroutine test_timeout

  subroutine test_readiness()
    type(request_t) :: request
    type(response_t) :: response
    request = new_request('GET', '/health/ready')
    call app%handle(request, response)
    call check('ready con base disponible', response%status == 200)
  end subroutine test_readiness

  subroutine test_reconnect()
    type(error_t), allocatable :: error
    type(result_t) :: result
    call db_query('select pg_terminate_backend(pg_backend_pid())', result=result, error=error)
    call check('una conexion cortada es db.unavailable', has_code(error, 'db.unavailable'))
    call db_query('select 1 as n', result=result, error=error)
    call check('la siguiente consulta reconecta', .not. allocated(error))
  end subroutine test_reconnect

end program test_database
