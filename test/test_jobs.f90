module job_probes
  use tendroforge_app, only: job_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_database, only: db_begin, db_execute
  implicit none
  private
  public :: succeed, flake, leave_open, ran, last_payload

  integer, save :: ran = 0
  character(len=:), allocatable, save :: last_payload

contains

  subroutine succeed(job, error)
    type(job_t), intent(in) :: job
    type(error_t), allocatable, intent(out) :: error
    ran = ran + 1
    last_payload = job%payload
    if (job%id < 0) call fail(error, 'probe.never', 'no pasa')
  end subroutine succeed

  subroutine flake(job, error)
    type(job_t), intent(in) :: job
    type(error_t), allocatable, intent(out) :: error
    ran = ran + 1
    call fail(error, 'probe.broken', 'falla el intento '//achar(48 + job%attempts))
  end subroutine flake

  !> Deja una transacción abierta con un cambio: el worker debe revertirlo y seguir.
  subroutine leave_open(job, error)
    type(job_t), intent(in) :: job
    type(error_t), allocatable, intent(out) :: error
    ran = ran + 1
    if (job%id < 0) return
    call db_begin(error)
    if (.not. allocated(error)) call db_execute('INSERT INTO tf_jobs (kind) VALUES (''fantasma'')', error=error)
  end subroutine leave_open
end module job_probes

!> La cola de trabajos contra PostgreSQL (DATABASE_URL), en un esquema propio.
program test_jobs
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, check_text, finish
  use job_probes, only: flake, last_payload, leave_open, ran, succeed
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_begin, db_execute, db_query, db_rollback, result_t, sql_params_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_jobs, only: configure_jobs, delete_job, enqueue_job, enqueue_scheduled, retry_job, run_next_job
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_trabajos_test'
  type(config_t) :: config
  type(error_t), allocatable :: error

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_jobs necesita DATABASE_URL'
  call prepare()
  call run()
  call finish()

contains

  subroutine prepare()
    type(app_t) :: app

    if (index(config%database_url, '?') > 0) then
      config%database_url = config%database_url//'&options=-csearch_path%3D'//SCHEMA
    else
      config%database_url = config%database_url//'?options=-csearch_path%3D'//SCHEMA
    end if
    config%migrations_dir = '/no/existe'
    config%database_migrate = .false.
    call use_database(app, config, error)
    call db_execute('drop schema if exists '//SCHEMA//' cascade', error=error)
    call db_execute('create schema '//SCHEMA, error=error)
    config%database_migrate = .true.
    call use_database(app, config, error)
    if (allocated(error)) error stop 'migraciones'
    config%job_backoff_s = 10
    config%job_timeout_s = 300
    call configure_jobs(config)
  end subroutine prepare

  subroutine run()
    type(app_t) :: app
    type(error_t), allocatable :: failure
    integer(int64) :: id, second, third
    logical :: did, found
    integer :: i

    call app%job('ok', succeed)
    call app%job('flaky', flake)
    call app%job('open', leave_open)

    ! ---- encolar ----
    call enqueue_job('ok', '{"n": 1}', failure, id=id)
    call check('encolar devuelve su id', .not. allocated(failure) .and. id > 0)
    call check_text('un trabajo nuevo está pendiente', value_of(id, 'status'), 'pending')
    call enqueue_job('', '{}', failure)
    call check('un tipo vacío se rechaza', allocated(failure))
    call enqueue_job('ok', 'esto no es json', failure)
    call check('un payload que no es JSON se rechaza', allocated(failure))
    call enqueue_job('ok', '{}', failure, max_attempts=0)
    call check('max_attempts debe ser al menos 1', allocated(failure))
    call enqueue_job('ok', '{}', failure, delay_s=-1)
    call check('delay_s no puede ser negativo', allocated(failure))

    ! ---- ejecutar ----
    ran = 0
    call run_next_job(app, 'test-1', did, failure)
    call check('ejecuta el trabajo pendiente', did .and. .not. allocated(failure) .and. ran == 1)
    call check_text('el handler recibe el payload', last_payload, '{"n": 1}')
    call check_text('queda terminado', value_of(id, 'status'), 'done')
    call check_text('con un intento', value_of(id, 'attempts'), '1')
    call run_next_job(app, 'test-1', did, failure)
    call check('sin nada vencido no ejecuta', .not. did .and. .not. allocated(failure))

    ! ---- el orden y la espera ----
    call enqueue_job('ok', '{"n": "tarde"}', failure, delay_s=3600, id=third)
    call enqueue_job('ok', '{"n": "primero"}', failure, id=id)
    call enqueue_job('ok', '{"n": "segundo"}', failure, id=second)
    call run_next_job(app, 'test-1', did, failure)
    call check_text('sale primero el que se encoló antes', last_payload, '{"n": "primero"}')
    call run_next_job(app, 'test-1', did, failure)
    call check_text('y después el siguiente', last_payload, '{"n": "segundo"}')
    call run_next_job(app, 'test-1', did, failure)
    call check('un trabajo con delay_s no corre antes de tiempo', .not. did)
    call check_text('sigue pendiente', value_of(third, 'status'), 'pending')

    ! ---- fallar, esperar y morir ----
    call enqueue_job('flaky', '{}', failure, max_attempts=3, id=id)
    ran = 0
    call run_next_job(app, 'test-1', did, failure)
    call check('un handler que falla no es un error de la cola', did .and. .not. allocated(failure))
    call check_text('vuelve a la cola', value_of(id, 'status'), 'pending')
    call check_text('con el intento gastado', value_of(id, 'attempts'), '1')
    call check('con el motivo guardado', index(value_of(id, 'last_error'), 'probe.broken') > 0)
    call check('esperando el backoff (10 s)', value_of(id, 'wait_s') /= '' .and. int_of(id, 'wait_s') >= 8)
    call run_next_job(app, 'test-1', did, failure)
    call check('mientras espera no se ejecuta', .not. did .and. ran == 1)
    do i = 2, 3
      call db_execute('UPDATE tf_jobs SET run_at = now() WHERE id = '//itoa(id), error=failure)
      call run_next_job(app, 'test-1', did, failure)
    end do
    call check('agotados los intentos corrieron tres veces', ran == 3)
    call check_text('queda dead', value_of(id, 'status'), 'dead')
    call check_text('con tres intentos', value_of(id, 'attempts'), '3')
    call db_execute('UPDATE tf_jobs SET run_at = now() WHERE id = '//itoa(id), error=failure)
    call run_next_job(app, 'test-1', did, failure)
    call check('un dead no vuelve solo', .not. did)

    ! ---- sin handler ----
    call enqueue_job('nadie', '{}', failure, max_attempts=1, id=id)
    call run_next_job(app, 'test-1', did, failure)
    call check_text('un tipo sin handler agota sus intentos', value_of(id, 'status'), 'dead')
    call check('y dice por qué', index(value_of(id, 'last_error'), 'jobs.no_handler') > 0)

    ! ---- un worker que cae ----
    call enqueue_job('ok', '{"n": "perdido"}', failure, max_attempts=2, id=id)
    call db_execute('UPDATE tf_jobs SET status = ''running'', attempts = 1, locked_by = ''muerto'', '// &
                    'locked_until = now() - interval ''1 minute'' WHERE id = '//itoa(id), error=failure)
    ran = 0
    call run_next_job(app, 'test-2', did, failure)
    call check('otro worker retoma un trabajo cuyo plazo venció', did .and. ran == 1)
    call check_text('cuenta el intento', value_of(id, 'attempts'), '2')
    call check_text('y lo termina', value_of(id, 'status'), 'done')
    call enqueue_job('ok', '{}', failure, max_attempts=1, id=id)
    call db_execute('UPDATE tf_jobs SET status = ''running'', attempts = 1, locked_by = ''muerto'', '// &
                    'locked_until = now() - interval ''1 minute'' WHERE id = '//itoa(id), error=failure)
    call run_next_job(app, 'test-2', did, failure)
    call check_text('si ya gastó sus intentos no se retoma: dead', value_of(id, 'status'), 'dead')
    call check('sin ejecutarse otra vez', .not. did)

    ! ---- una transacción olvidada ----
    call enqueue_job('open', '{}', failure, id=id)
    call run_next_job(app, 'test-1', did, failure)
    call check('un handler que deja una transacción abierta no rompe la cola', did .and. .not. allocated(failure))
    call check_text('el trabajo termina', value_of(id, 'status'), 'done')
    call check_text('y lo que dejó a medias se revirtió', count_of('kind = ''fantasma'''), '0')

    ! ---- encolar es transaccional ----
    call db_begin(failure)
    call enqueue_job('ok', '{}', failure, id=id)
    call db_rollback()
    call check_text('si la transacción se revierte, el trabajo no existe', count_of('id = '//itoa(id)), '0')

    ! ---- tareas periódicas ----
    call enqueue_scheduled('informe', 3600, failure)
    call check('la tarea periódica se encola', .not. allocated(failure) .and. count_of('kind = ''informe''') == '1')
    call enqueue_scheduled('informe', 3600, failure)
    call check_text('no se duplica mientras haya uno pendiente', count_of('kind = ''informe'''), '1')
    call db_execute('UPDATE tf_jobs SET status = ''done'', finished_at = now() WHERE kind = ''informe''', error=failure)
    call enqueue_scheduled('informe', 3600, failure)
    call check_text('ni dentro del intervalo, aunque ya terminó', count_of('kind = ''informe'''), '1')
    call db_execute('UPDATE tf_jobs SET created_at = now() - interval ''2 hours'' WHERE kind = ''informe''', error=failure)
    call enqueue_scheduled('informe', 3600, failure)
    call check_text('pasado el intervalo, se encola otra', count_of('kind = ''informe'''), '2')

    ! ---- administración ----
    call db_execute('UPDATE tf_jobs SET status = ''done'' WHERE status = ''pending''', error=failure)  ! el resto de la cola no estorba
    call enqueue_job('flaky', '{}', failure, max_attempts=1, id=id)
    call run_next_job(app, 'test-1', did, failure)
    call check_text('un trabajo dead', value_of(id, 'status'), 'dead')
    call retry_job(id, found, failure)
    call check('reintentarlo lo devuelve a la cola', found .and. value_of(id, 'status') == 'pending' .and. &
               value_of(id, 'attempts') == '0')
    call run_next_job(app, 'test-1', did, failure)
    call delete_job(id, found, failure)
    call check('borrarlo lo quita', found .and. count_of('id = '//itoa(id)) == '0')
    call retry_job(-1_int64, found, failure)
    call check('reintentar uno que no existe no es un error', .not. found .and. .not. allocated(failure))
  end subroutine run

  function value_of(id, column) result(text)
    integer(int64), intent(in) :: id
    character(len=*), intent(in) :: column
    character(len=:), allocatable :: text
    type(result_t) :: result
    type(error_t), allocatable :: failure
    character(len=:), allocatable :: expression

    expression = column
    if (column == 'wait_s') expression = 'extract(epoch from run_at - now())::int::text'
    call db_query('SELECT ('//expression//')::text AS v FROM tf_jobs WHERE id = '//itoa(id), result=result, error=failure)
    text = ''
    if (allocated(failure)) return
    if (result%rows() == 1) text = result%as_text(1, 'v')
  end function value_of

  integer function int_of(id, column) result(number)
    integer(int64), intent(in) :: id
    character(len=*), intent(in) :: column
    character(len=:), allocatable :: text
    integer :: status

    text = value_of(id, column)
    read (text, *, iostat=status) number
    if (status /= 0) number = -1
  end function int_of

  function count_of(condition) result(text)
    character(len=*), intent(in) :: condition
    character(len=:), allocatable :: text
    type(result_t) :: result
    type(error_t), allocatable :: failure

    call db_query('SELECT count(*)::text AS n FROM tf_jobs WHERE '//condition, result=result, error=failure)
    text = '?'
    if (.not. allocated(failure)) text = result%as_text(1, 'n')
  end function count_of

  function itoa(number) result(text)
    integer(int64), intent(in) :: number
    character(len=:), allocatable :: text
    character(len=24) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function itoa

end program test_jobs
