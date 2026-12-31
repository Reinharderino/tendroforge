!> Trabajos en segundo plano con una cola en PostgreSQL (`tf_jobs`), sin otro servicio que mantener.
!>
!>     call app%job('correo.enviar', enviar_correo)           ! quién lo ejecuta (en register_x, antes del fork)
!>     call app%every('informe.diario', 86400)                ! uno cada 24 h, sin duplicarse entre réplicas
!>     call enqueue_job('correo.enviar', '{"para":"a@b.cl"}', error)   ! desde un handler, o desde otro trabajo
!>
!> Garantías, y sus límites:
!> - **Al menos una vez.** Un worker reclama con `FOR UPDATE SKIP LOCKED` y le pone un plazo (`JOB_TIMEOUT_S`). Si muere
!>   o tarda más, otro lo retoma: un handler debe poder repetirse sin daño.
!> - **Reintentos.** Si el handler devuelve un error, el trabajo espera (`JOB_BACKOFF_S`, el doble en cada intento, hasta
!>   una hora) y vuelve a la cola; agotados `max_attempts`, queda `dead` con su último error, a la vista en /admin/jobs.
!> - **Encolar es transaccional.** Dentro de `db_begin`/`db_commit`, el trabajo existe solo si el resto se confirma.
!> - **Los workers de trabajos son procesos aparte** (`JOB_WORKERS`), supervisados por el mismo maestro: un trabajo lento
!>   no ocupa un worker HTTP. Sin trabajos registrados o sin base de datos no se lanza ninguno.
module tendroforge_jobs
  use, intrinsic :: iso_c_binding, only: c_int
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_app, only: app_t, job_t, MAX_JOB_KIND
  use tendroforge_config, only: config_t
  use tendroforge_database, only: db_execute, db_query, db_rollback, result_t, sql_params_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_log, only: log_error, log_info
  use tendroforge_text, only: to_text
  implicit none
  private
  public :: enqueue_job, run_next_job, run_job_worker, configure_jobs, retry_job, delete_job, enqueue_scheduled
  public :: DEFAULT_MAX_ATTEMPTS

  integer, parameter :: DEFAULT_MAX_ATTEMPTS = 5
  integer, parameter :: CLEANUP_EVERY_S = 600, BACKOFF_CAP_S = 3600, SLICE_MS = 100
  integer, parameter :: MAX_ERROR_CHARS = 2000

  ! Una configuración por proceso: la fija configure_jobs (el worker, o una prueba).
  integer, save :: timeout_s = 300, backoff_s = 10, keep_days = 7, poll_ms = 1000

  interface
    integer(c_int) function tendroforge_server_stop_requested() bind(C)
      import :: c_int
    end function tendroforge_server_stop_requested
    subroutine tendroforge_sleep_ms(milliseconds) bind(C)
      import :: c_int
      integer(c_int), value :: milliseconds
    end subroutine tendroforge_sleep_ms
    integer(c_int) function tendroforge_process_id() bind(C)
      import :: c_int
    end function tendroforge_process_id
  end interface

contains

  subroutine configure_jobs(config)
    type(config_t), intent(in) :: config
    timeout_s = config%job_timeout_s
    backoff_s = config%job_backoff_s
    keep_days = config%job_keep_days
    poll_ms = config%job_poll_ms
  end subroutine configure_jobs

  ! ---- Encolar ----

  !> `payload` es JSON (`'{}'` si no hay datos). `delay_s` pospone la primera ejecución. `id` devuelve el del trabajo.
  subroutine enqueue_job(kind, payload, error, delay_s, max_attempts, id)
    character(len=*), intent(in) :: kind, payload
    type(error_t), allocatable, intent(out) :: error
    integer, intent(in), optional :: delay_s, max_attempts
    integer(int64), intent(out), optional :: id
    type(sql_params_t) :: params
    type(result_t) :: result
    type(json_t) :: document
    type(error_t), allocatable :: invalid
    integer :: delay, attempts

    delay = 0
    attempts = DEFAULT_MAX_ATTEMPTS
    if (present(delay_s)) delay = delay_s
    if (present(max_attempts)) attempts = max_attempts
    if (present(id)) id = 0
    if (len(kind) < 1 .or. len(kind) > MAX_JOB_KIND) then
      call fail(error, 'jobs.invalid_kind', 'El tipo de un trabajo mide entre 1 y 100 caracteres')
      return
    end if
    if (delay < 0 .or. attempts < 1) then
      call fail(error, 'jobs.invalid_options', 'delay_s no puede ser negativo y max_attempts es al menos 1')
      return
    end if
    call json_parse(payload, document, invalid)
    if (allocated(invalid)) then
      call fail(error, 'jobs.invalid_payload', 'El payload del trabajo no es JSON: '//invalid%message)
      return
    end if

    call params%add(kind)
    call params%add(payload)
    call params%add(delay)
    call params%add(attempts)
    call db_query('INSERT INTO tf_jobs (kind, payload, run_at, max_attempts) '// &
                  'VALUES ($1, $2::jsonb, now() + ($3::int * interval ''1 second''), $4::int) RETURNING id', params, result, error)
    if (allocated(error)) return
    if (present(id)) id = result%as_int64(1, 'id')
  end subroutine enqueue_job

  ! ---- Ejecutar ----

  !> Reclama y ejecuta un trabajo vencido, si lo hay. `ran` dice si hubo uno (y no hay que esperar para el siguiente).
  !> Un error de base de datos vuelve en `error`; el de un handler no: eso es un reintento y queda en la cola.
  subroutine run_next_job(app, worker, ran, error)
    type(app_t), intent(in) :: app
    character(len=*), intent(in) :: worker
    logical, intent(out) :: ran
    type(error_t), allocatable, intent(out) :: error
    type(job_t) :: job
    type(error_t), allocatable :: failure
    logical :: found, handled
    integer(int64) :: started, finished, rate

    ran = .false.
    call give_up_lost(error)
    if (allocated(error)) return
    call claim(worker, job, found, error)
    if (allocated(error) .or. .not. found) return
    ran = .true.

    call system_clock(started, rate)
    call app%run_job(job, failure, handled)
    ! Un handler que dejó una transacción abierta no puede contaminar al siguiente trabajo.
    call db_rollback()
    if (.not. handled) call fail(failure, 'jobs.no_handler', 'Ningún handler registrado para '//job%kind)
    call system_clock(finished)

    if (allocated(failure)) then
      call log_error('job '//id_text(job%id)//' '//job%kind//' failed (attempt '//to_text(job%attempts)//' of '// &
                     to_text(job%max_attempts)//'): '//failure%code//': '//failure%message)
      call finish_failed(job, failure%code//': '//failure%message, error)
    else
      call log_info('job '//id_text(job%id)//' '//job%kind//' done in '//to_text(int((finished - started)*1000/rate))//' ms')
      call finish_done(job, error)
    end if
  end subroutine run_next_job

  !> Reclamo atómico: el trabajo pasa a `running` con un plazo, o lo retoma si el plazo de otro venció.
  subroutine claim(worker, job, found, error)
    character(len=*), intent(in) :: worker
    type(job_t), intent(out) :: job
    logical, intent(out) :: found
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    type(result_t) :: result

    call params%add(worker)
    call params%add(timeout_s)
    call db_query('UPDATE tf_jobs SET status = ''running'', attempts = attempts + 1, locked_by = $1, '// &
                  'locked_until = now() + ($2::int * interval ''1 second'') '// &
                  'WHERE id = (SELECT id FROM tf_jobs WHERE (status = ''pending'' AND run_at <= now()) '// &
                  'OR (status = ''running'' AND locked_until < now()) ORDER BY run_at, id LIMIT 1 FOR UPDATE SKIP LOCKED) '// &
                  'RETURNING id, kind, payload::text AS payload, attempts, max_attempts', params, result, error)
    found = .false.
    if (allocated(error)) return
    found = result%rows() == 1
    if (.not. found) return
    job%id = result%as_int64(1, 'id')
    job%kind = result%as_text(1, 'kind')
    job%payload = result%as_text(1, 'payload')
    job%attempts = result%as_int(1, 'attempts')
    job%max_attempts = result%as_int(1, 'max_attempts')
  end subroutine claim

  !> Un trabajo cuyo plazo venció y ya agotó sus intentos no se retoma: queda `dead`.
  subroutine give_up_lost(error)
    type(error_t), allocatable, intent(out) :: error
    call db_execute('UPDATE tf_jobs SET status = ''dead'', locked_until = NULL, locked_by = NULL, finished_at = now(), '// &
                    'last_error = ''no terminó antes de vencer su plazo (¿el worker cayó?)'' '// &
                    'WHERE status = ''running'' AND locked_until < now() AND attempts >= max_attempts', error=error)
  end subroutine give_up_lost

  subroutine finish_done(job, error)
    type(job_t), intent(in) :: job
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params

    call params%add(job%id)
    call db_execute('UPDATE tf_jobs SET status = ''done'', finished_at = now(), locked_until = NULL, locked_by = NULL, '// &
                    'last_error = '''' WHERE id = $1', params, error)
  end subroutine finish_done

  !> Con intentos por gastar vuelve a la cola esperando `backoff * 2^(intento-1)` s; si no, queda `dead`.
  subroutine finish_failed(job, message, error)
    type(job_t), intent(in) :: job
    character(len=*), intent(in) :: message
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params

    call params%add(job%id)
    call params%add(message(:min(len(message), MAX_ERROR_CHARS)))
    call params%add(backoff_s)
    call params%add(BACKOFF_CAP_S)
    call db_execute('UPDATE tf_jobs SET status = CASE WHEN attempts >= max_attempts THEN ''dead'' ELSE ''pending'' END, '// &
                    'run_at = now() + (LEAST($4::int, $3::int * power(2, attempts - 1)) * interval ''1 second''), '// &
                    'locked_until = NULL, locked_by = NULL, last_error = $2, '// &
                    'finished_at = CASE WHEN attempts >= max_attempts THEN now() END WHERE id = $1', params, error)
  end subroutine finish_failed

  ! ---- Administración ----

  !> Un trabajo `dead` (o `done`) vuelve a la cola con sus intentos en cero. `found` es falso si no existía o estaba en curso.
  subroutine retry_job(id, found, error)
    integer(int64), intent(in) :: id
    logical, intent(out) :: found
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    integer :: affected

    call params%add(id)
    call db_execute('UPDATE tf_jobs SET status = ''pending'', attempts = 0, run_at = now(), locked_until = NULL, '// &
                    'locked_by = NULL, finished_at = NULL WHERE id = $1 AND status IN (''dead'', ''done'')', &
                    params, error, affected)
    found = .not. allocated(error) .and. affected == 1
  end subroutine retry_job

  subroutine delete_job(id, found, error)
    integer(int64), intent(in) :: id
    logical, intent(out) :: found
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    integer :: affected

    call params%add(id)
    call db_execute('DELETE FROM tf_jobs WHERE id = $1 AND status <> ''running''', params, error, affected)
    found = .not. allocated(error) .and. affected == 1
  end subroutine delete_job

  ! ---- El worker ----

  !> Vida de un worker de trabajos. Corre hasta SIGTERM, termina el trabajo en curso y vuelve; el maestro lo reemplaza si
  !> muere. Con la base caída espera y reintenta: no gira.
  subroutine run_job_worker(app, config)
    type(app_t), intent(in) :: app
    type(config_t), intent(in) :: config
    character(len=:), allocatable :: worker
    integer(int64) :: next_tick(max(app%schedule_count(), 1)), next_cleanup, now
    type(error_t), allocatable :: error
    logical :: ran

    call configure_jobs(config)
    worker = 'pid-'//to_text(int(tendroforge_process_id()))
    call log_info('job worker started')
    call system_clock(now)
    next_tick = now
    next_cleanup = now
    do while (tendroforge_server_stop_requested() == 0)
      ran = .false.
      call run_next_job(app, worker, ran, error)
      if (allocated(error)) then
        call log_error('job worker: '//error%code//': '//error%message)
        call sleep_unless_stopped(5*poll_ms)
        cycle
      end if
      if (ran) cycle   ! hay más: sin esperar
      call tick_schedules(app, next_tick)
      call clean_up(next_cleanup)
      call sleep_unless_stopped(poll_ms)
    end do
    call log_info('job worker stopped')
  end subroutine run_job_worker

  !> Encola las tareas periódicas que ya tocan. `next_tick` guarda, por tarea, el próximo instante en tics de system_clock.
  subroutine tick_schedules(app, next_tick)
    type(app_t), intent(in) :: app
    integer(int64), intent(inout) :: next_tick(:)
    integer(int64) :: now, rate
    type(error_t), allocatable :: error
    integer :: i

    call system_clock(now, rate)
    do i = 1, app%schedule_count()
      if (now < next_tick(i)) cycle
      next_tick(i) = now + int(app%schedule_interval(i), int64)*rate
      call enqueue_scheduled(app%schedule_kind(i), app%schedule_interval(i), error)
      if (allocated(error)) call log_error('every '//app%schedule_kind(i)//': '//error%code//': '//error%message)
    end do
  end subroutine tick_schedules

  !> Un lock consultivo serializa a las réplicas: solo una inserta, y las demás ven el trabajo ya creado.
  subroutine enqueue_scheduled(kind, interval_s, error)
    character(len=*), intent(in) :: kind
    integer, intent(in) :: interval_s
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params

    call params%add(kind)
    call params%add(interval_s)
    call db_execute('WITH got AS (SELECT pg_try_advisory_xact_lock(hashtext(''tf_every:'' || $1)) AS ok) '// &
                    'INSERT INTO tf_jobs (kind) SELECT $1 FROM got WHERE got.ok AND NOT EXISTS (SELECT 1 FROM tf_jobs '// &
                    'WHERE kind = $1 AND (status IN (''pending'', ''running'') '// &
                    'OR created_at > now() - ($2::int * interval ''1 second'')))', params, error)
  end subroutine enqueue_scheduled

  !> Borra los terminados con más de JOB_KEEP_DAYS. Los `dead` se quedan: alguien debe verlos.
  subroutine clean_up(next_cleanup)
    integer(int64), intent(inout) :: next_cleanup
    integer(int64) :: now, rate
    type(sql_params_t) :: params
    type(error_t), allocatable :: error

    call system_clock(now, rate)
    if (now < next_cleanup) return
    next_cleanup = now + int(CLEANUP_EVERY_S, int64)*rate
    call params%add(keep_days)
    call db_execute('DELETE FROM tf_jobs WHERE status = ''done'' AND finished_at < now() - ($1::int * interval ''1 day'')', &
                    params, error)
    if (allocated(error)) call log_error('job cleanup: '//error%code//': '//error%message)
  end subroutine clean_up

  function id_text(id) result(text)
    integer(int64), intent(in) :: id
    character(len=:), allocatable :: text
    character(len=24) :: buffer
    write (buffer, '(i0)') id
    text = trim(buffer)
  end function id_text

  !> Duerme en tajadas para atender SIGTERM sin esperar el intervalo entero.
  subroutine sleep_unless_stopped(milliseconds)
    integer, intent(in) :: milliseconds
    integer :: waited

    waited = 0
    do while (waited < milliseconds .and. tendroforge_server_stop_requested() == 0)
      call tendroforge_sleep_ms(int(min(SLICE_MS, milliseconds - waited), c_int))
      waited = waited + SLICE_MS
    end do
  end subroutine sleep_unless_stopped

end module tendroforge_jobs
