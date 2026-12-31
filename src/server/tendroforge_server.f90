!> Servidor embebido: conecta libmicrohttpd con la aplicación y gobierna arranque y apagado.
!>
!> Modelo prefork: el proceso que llama a `run_server` es el maestro. Abre el puerto, lanza
!> `config%workers` procesos que atienden peticiones y reemplaza a los que mueren. Un handler lento
!> ocupa solo a su worker; Fortran nunca corre en más de un hilo.
module tendroforge_server
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char, c_ptr, c_signed_char
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_app, only: app_t, route_info_t
  use tendroforge_config, only: config_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_health, only: is_health_path
  use tendroforge_jobs, only: run_job_worker
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_log, only: log_error, log_info, log_request
  use tendroforge_text, only: from_buffer => from_c_buffer, from_c => from_c_string, to_text
  implicit none
  private
  public :: run_server, served_routes

  integer, parameter :: POLL_MS = 1000, DRAIN_POLL_MS = 50, SUPERVISE_POLL_MS = 100
  !> Un worker que muere antes de este plazo espera lo mismo antes de volver: evita un bucle de fork.
  integer, parameter :: RESPAWN_DELAY_MS = 1000
  !> Tiempo extra que el maestro concede a los workers por encima de su plazo de gracia.
  integer, parameter :: SHUTDOWN_MARGIN_S = 5
  integer, parameter :: MAX_REQUEST_ID = 64, RANDOM_ID_BYTES = 16
  character(len=*), parameter :: ID_CHARACTERS = &
    'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_.'

  ! El callback de C no recibe contexto; hay un servidor por worker.
  type(app_t), pointer :: active_app => null()
  character(len=:), allocatable :: forwarded_ip_header  !< cabecera con la IP real, si hay un proxy de confianza
  character(len=*), parameter :: IP_CHARACTERS = '0123456789abcdefABCDEF.:'

  interface
    subroutine tendroforge_trap_signals() bind(C)
    end subroutine tendroforge_trap_signals
    integer(c_int) function tendroforge_listen(host, port) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: host(*)
      integer(c_int), value :: port
    end function tendroforge_listen
    integer(c_int) function tendroforge_spawn_worker() bind(C)
      import :: c_int
    end function tendroforge_spawn_worker
    integer(c_int) function tendroforge_reap_worker(status) bind(C)
      import :: c_int
      integer(c_int), intent(out) :: status
    end function tendroforge_reap_worker
    subroutine tendroforge_stop_worker(pid, force) bind(C)
      import :: c_int
      integer(c_int), value :: pid, force
    end subroutine tendroforge_stop_worker
    subroutine tendroforge_close_socket(socket) bind(C)
      import :: c_int
      integer(c_int), value :: socket
    end subroutine tendroforge_close_socket
    subroutine tendroforge_sleep_ms(milliseconds) bind(C)
      import :: c_int
      integer(c_int), value :: milliseconds
    end subroutine tendroforge_sleep_ms

    integer(c_int) function tendroforge_server_start(listener, max_body, max_connections, idle_timeout_s) bind(C)
      import :: c_int
      integer(c_int), value :: listener, max_body, max_connections, idle_timeout_s
    end function tendroforge_server_start
    integer(c_int) function tendroforge_server_poll(timeout_ms) bind(C)
      import :: c_int
      integer(c_int), value :: timeout_ms
    end function tendroforge_server_poll
    integer(c_int) function tendroforge_server_stop_requested() bind(C)
      import :: c_int
    end function tendroforge_server_stop_requested
    integer(c_int) function tendroforge_server_in_flight() bind(C)
      import :: c_int
    end function tendroforge_server_in_flight
    subroutine tendroforge_server_close_listener() bind(C)
    end subroutine tendroforge_server_close_listener
    subroutine tendroforge_server_stop() bind(C)
    end subroutine tendroforge_server_stop

    type(c_ptr) function tendroforge_request_method(exchange) bind(C)
      import :: c_ptr
      type(c_ptr), value :: exchange
    end function tendroforge_request_method
    type(c_ptr) function tendroforge_request_target(exchange) bind(C)
      import :: c_ptr
      type(c_ptr), value :: exchange
    end function tendroforge_request_target
    type(c_ptr) function tendroforge_request_client_ip(exchange) bind(C)
      import :: c_ptr
      type(c_ptr), value :: exchange
    end function tendroforge_request_client_ip
    type(c_ptr) function tendroforge_request_body(exchange) bind(C)
      import :: c_ptr
      type(c_ptr), value :: exchange
    end function tendroforge_request_body
    integer(c_int) function tendroforge_request_body_length(exchange) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: exchange
    end function tendroforge_request_body_length
    integer(c_int) function tendroforge_request_too_large(exchange) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: exchange
    end function tendroforge_request_too_large
    integer(c_int) function tendroforge_request_header_count(exchange) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: exchange
    end function tendroforge_request_header_count
    type(c_ptr) function tendroforge_request_header_name(exchange, i) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: exchange
      integer(c_int), value :: i
    end function tendroforge_request_header_name
    type(c_ptr) function tendroforge_request_header_value(exchange, i) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: exchange
      integer(c_int), value :: i
    end function tendroforge_request_header_value

    integer(c_int) function tendroforge_reply_open(exchange, body, length) bind(C)
      import :: c_char, c_int, c_ptr
      type(c_ptr), value :: exchange
      character(kind=c_char), intent(in) :: body(*)
      integer(c_int), value :: length
    end function tendroforge_reply_open
    integer(c_int) function tendroforge_reply_header(exchange, name, value) bind(C)
      import :: c_char, c_int, c_ptr
      type(c_ptr), value :: exchange
      character(kind=c_char), intent(in) :: name(*), value(*)
    end function tendroforge_reply_header
    integer(c_int) function tendroforge_reply_send(exchange, status) bind(C)
      import :: c_int, c_ptr
      type(c_ptr), value :: exchange
      integer(c_int), value :: status
    end function tendroforge_reply_send

    integer(c_int) function tendroforge_random_bytes(bytes, length) bind(C)
      import :: c_int, c_signed_char
      integer(c_signed_char), intent(out) :: bytes(*)
      integer(c_int), value :: length
    end function tendroforge_random_bytes
    type(c_ptr) function strerror(code) bind(C)
      import :: c_int, c_ptr
      integer(c_int), value :: code
    end function strerror
  end interface

contains

  !> Las rutas que atiende este proceso, con su permiso: para armar menús según lo que cada sesión puede abrir. Fuera
  !> del servidor (en una prueba, por ejemplo) está vacía.
  function served_routes() result(routes)
    type(route_info_t), allocatable :: routes(:)
    if (associated(active_app)) then
      routes = active_app%routes_info()
    else
      allocate (routes(0))
    end if
  end function served_routes

  !> Bloquea hasta recibir SIGTERM o SIGINT y que todos los workers terminen lo que tenían en curso.
  subroutine run_server(app, config, error)
    type(app_t), intent(in), target :: app
    type(config_t), intent(in) :: config
    type(error_t), allocatable, intent(out) :: error
    integer(c_int) :: listener

    active_app => app
    call tendroforge_trap_signals()
    listener = tendroforge_listen(config%bind_address//c_null_char, int(config%port, c_int))
    if (listener < 0) then
      call fail(error, 'server.start', 'No se pudo escuchar en '//config%bind_address//':'// &
                to_text(config%port)//': '//from_c(strerror(-listener)))
      return
    end if
    call log_info('listening on '//config%bind_address//':'//to_text(config%port)//' with '// &
                  to_text(config%workers)//' workers and '//to_text(job_worker_count(config))//' job workers')
    call supervise(listener, config)
    call log_info('stopped')
  end subroutine run_server

  !> Mantiene vivos los workers hasta la señal de parada; luego los apaga y espera.
  subroutine supervise(listener, config)
    integer(c_int), intent(in) :: listener
    type(config_t), intent(in) :: config
    integer(c_int) :: pids(config%workers + job_worker_count(config)), pid, status
    integer(int64) :: started(config%workers + job_worker_count(config)), not_before(config%workers + job_worker_count(config)), now
    integer :: slot

    pids = 0
    not_before = 0
    do while (tendroforge_server_stop_requested() == 0)
      call system_clock(now)
      do slot = 1, size(pids)
        if (pids(slot) == 0 .and. now >= not_before(slot)) call spawn(slot)
      end do
      pid = tendroforge_reap_worker(status)
      if (pid == 0) then
        call tendroforge_sleep_ms(int(SUPERVISE_POLL_MS, c_int))
        cycle
      end if
      slot = findloc(pids, pid, 1)
      if (slot == 0) cycle
      call log_error('worker '//to_text(int(pid))//' exited with status '//to_text(int(status)))
      pids(slot) = 0
      if (elapsed_ms(started(slot)) < RESPAWN_DELAY_MS) not_before(slot) = now + ticks(RESPAWN_DELAY_MS)
    end do

    call log_info('stopping workers')
    ! El puerto se cierra cuando lo cierran el maestro y todos los workers.
    call tendroforge_close_socket(listener)
    call stop_workers(pids, 1000_int64*(config%shutdown_grace_s + SHUTDOWN_MARGIN_S))

  contains

    subroutine spawn(slot)
      integer, intent(in) :: slot
      integer(c_int) :: pid

      pid = tendroforge_spawn_worker()
      if (pid == 0) then
        if (slot > config%workers) call serve_jobs(listener, config)
        call serve(listener, config)
      end if
      if (pid < 0) then
        call log_error('could not start a worker: '//from_c(strerror(-pid)))
        not_before(slot) = now + ticks(RESPAWN_DELAY_MS)
        return
      end if
      pids(slot) = pid
      call system_clock(started(slot))
    end subroutine spawn

  end subroutine supervise

  !> Pide a cada worker que termine y espera; pasado `limit_ms`, los mata.
  subroutine stop_workers(pids, limit_ms)
    integer(c_int), intent(inout) :: pids(:)
    integer(int64), intent(in) :: limit_ms
    integer(c_int) :: pid, status
    integer(int64) :: start
    integer :: slot

    do slot = 1, size(pids)
      if (pids(slot) /= 0) call tendroforge_stop_worker(pids(slot), 0_c_int)
    end do
    call system_clock(start)
    do while (any(pids /= 0))
      pid = tendroforge_reap_worker(status)
      if (pid /= 0) then
        where (pids == pid) pids = 0
        if (status /= 0) call log_error('worker '//to_text(int(pid))//' exited with status '//to_text(int(status)))
      else if (elapsed_ms(start) < limit_ms) then
        call tendroforge_sleep_ms(int(SUPERVISE_POLL_MS, c_int))
      else
        call log_error('killing '//to_text(count(pids /= 0))//' workers that did not stop in time')
        do slot = 1, size(pids)
          if (pids(slot) /= 0) call tendroforge_stop_worker(pids(slot), 1_c_int)
        end do
        call system_clock(start)  ! SIGKILL no se puede ignorar; solo falta recogerlos
      end if
    end do
  end subroutine stop_workers

  !> Los procesos de trabajos en segundo plano: `JOB_WORKERS`, o uno si hay base de datos y la app registró trabajos o
  !> tareas periódicas. Sin base de datos no hay cola: ninguno.
  pure integer function job_worker_count(config) result(count)
    type(config_t), intent(in) :: config

    count = max(config%job_workers, 0)
    if (config%job_workers >= 0) return
    if (len(config%database_url) == 0 .or. .not. associated(active_app)) return
    if (active_app%job_count() + active_app%schedule_count() > 0) count = 1
  end function job_worker_count

  !> Vida de un worker de trabajos. Nunca vuelve: el proceso termina aquí.
  subroutine serve_jobs(listener, config)
    integer(c_int), intent(in) :: listener
    type(config_t), intent(in) :: config

    call tendroforge_close_socket(listener)  ! no atiende peticiones: que el puerto lo cierre el maestro
    call run_job_worker(active_app, config)
    stop 0, quiet=.true.
  end subroutine serve_jobs

  !> Vida de un worker. Nunca vuelve: el proceso termina aquí.
  subroutine serve(listener, config)
    integer(c_int), intent(in) :: listener
    type(config_t), intent(in) :: config
    integer(c_int) :: status

    forwarded_ip_header = config%forwarded_ip_header
    status = tendroforge_server_start(listener, int(config%max_body_bytes, c_int), &
                                      int(config%max_connections, c_int), int(config%idle_timeout_s, c_int))
    if (status /= 0) then
      call log_error('worker could not start: '//from_c(strerror(status)))
      stop 1, quiet=.true.
    end if
    call log_info('worker started')
    do while (tendroforge_server_stop_requested() == 0)
      if (tendroforge_server_poll(POLL_MS) /= 0) cycle
      call log_error('El bucle de red falló')
      call tendroforge_server_stop()
      stop 1, quiet=.true.
    end do
    call drain(config%shutdown_grace_s)
    call tendroforge_server_stop()
    stop 0, quiet=.true.
  end subroutine serve

  subroutine drain(grace_s)
    integer, intent(in) :: grace_s
    integer(int64) :: start

    call log_info('shutting down')
    call tendroforge_server_close_listener()
    call system_clock(start)
    do while (tendroforge_server_in_flight() > 0 .and. elapsed_ms(start) < 1000_int64*grace_s)
      if (tendroforge_server_poll(DRAIN_POLL_MS) == 0) exit
    end do
    if (tendroforge_server_in_flight() > 0) then
      call log_error('grace period expired with '//to_text(int(tendroforge_server_in_flight()))//' requests in flight')
    end if
  end subroutine drain

  subroutine tendroforge_dispatch(exchange) bind(C)
    type(c_ptr), value :: exchange
    type(request_t) :: request
    type(response_t) :: response
    integer(int64) :: start

    call system_clock(start)
    request = read_request(exchange)
    if (tendroforge_request_too_large(exchange) /= 0) then
      call response%problem(413, 'El cuerpo supera el tamaño permitido')
      call response%add_header('X-Request-Id', request%id)
    else
      call active_app%handle(request, response)
    end if

    if (.not. send_response(exchange, response)) then
      call log_error('invalid response from handler, request_id '//request%id)
      response = internal_error()
      if (.not. send_response(exchange, response)) call log_error('could not send response')
    end if
    ! Las sondas llegan cada pocos segundos y solo aportarían ruido.
    if (is_health_path(request%path) .and. response%status == 200) return
    call log_request(request%method, request%path, response%status, int(elapsed_ms(start)), request%id)
  end subroutine tendroforge_dispatch

  function internal_error() result(response)
    type(response_t) :: response
    call response%problem(500, 'Error interno')
  end function internal_error

  function read_request(exchange) result(request)
    type(c_ptr), intent(in) :: exchange
    type(request_t) :: request
    integer(c_int) :: i

    request = new_request(from_c(tendroforge_request_method(exchange)), from_c(tendroforge_request_target(exchange)), &
                          from_buffer(tendroforge_request_body(exchange), int(tendroforge_request_body_length(exchange))))
    do i = 0, tendroforge_request_header_count(exchange) - 1
      call request%add_header(from_c(tendroforge_request_header_name(exchange, i)), &
                              from_c(tendroforge_request_header_value(exchange, i)))
    end do
    request%id = request%header('x-request-id')
    if (.not. is_valid_id(request%id)) request%id = random_id()
    request%client_ip = from_c(tendroforge_request_client_ip(exchange))
    if (allocated(forwarded_ip_header)) call use_forwarded_ip(request)
  end function read_request

  !> Detrás de un proxy todas las conexiones llegan desde él. Solo si se configuró FORWARDED_IP_HEADER se
  !> confía en esa cabecera, que el proxy debe sobrescribir siempre (nginx: X-Real-IP $remote_addr). De
  !> una lista ("cliente, proxy1") vale la primera; algo que no parece una IP se ignora.
  subroutine use_forwarded_ip(request)
    type(request_t), intent(inout) :: request
    character(len=:), allocatable :: forwarded
    integer :: comma

    if (len(forwarded_ip_header) == 0) return
    forwarded = request%header(forwarded_ip_header)
    comma = index(forwarded, ',')
    if (comma > 0) forwarded = forwarded(:comma - 1)
    forwarded = trim(adjustl(forwarded))
    if (len(forwarded) > 0 .and. len(forwarded) <= 45 .and. verify(forwarded, IP_CHARACTERS) == 0) then
      request%client_ip = forwarded
    end if
  end subroutine use_forwarded_ip

  logical function send_response(exchange, response) result(sent)
    type(c_ptr), intent(in) :: exchange
    type(response_t), intent(in) :: response
    integer :: i

    if (response%status == 204 .or. response%status == 304) then
      sent = tendroforge_reply_open(exchange, '', 0_c_int) /= 0
    else
      sent = tendroforge_reply_open(exchange, response%body, len(response%body, c_int)) /= 0
    end if
    if (.not. sent) return
    if (len(response%content_type) > 0) then
      sent = tendroforge_reply_header(exchange, 'Content-Type'//c_null_char, response%content_type//c_null_char) /= 0
    end if
    do i = 1, response%headers%count()
      if (.not. sent) return
      sent = tendroforge_reply_header(exchange, response%headers%name_at(i)//c_null_char, &
                                response%headers%value_at(i)//c_null_char) /= 0
    end do
    if (sent) sent = tendroforge_reply_send(exchange, int(response%status, c_int)) /= 0
  end function send_response

  !> Solo se acepta un id ajeno si es corto e inofensivo para los logs.
  pure logical function is_valid_id(id)
    character(len=*), intent(in) :: id
    is_valid_id = len(id) > 0 .and. len(id) <= MAX_REQUEST_ID .and. verify(id, ID_CHARACTERS) == 0
  end function is_valid_id

  function random_id() result(id)
    character(len=2*RANDOM_ID_BYTES) :: id
    integer(c_signed_char) :: bytes(RANDOM_ID_BYTES)
    integer :: i

    if (tendroforge_random_bytes(bytes, int(RANDOM_ID_BYTES, c_int)) == 0) error stop 'tendroforge: sin aleatoriedad del sistema'
    write (id, '(*(z2.2))') (bytes(i), i=1, RANDOM_ID_BYTES)
  end function random_id

  integer(int64) function ticks(milliseconds)
    integer, intent(in) :: milliseconds
    integer(int64) :: rate
    call system_clock(count_rate=rate)
    ticks = milliseconds*rate/1000
  end function ticks

  integer(int64) function elapsed_ms(start)
    integer(int64), intent(in) :: start
    integer(int64) :: now, rate
    call system_clock(now, rate)
    elapsed_ms = (now - start)*1000/rate
  end function elapsed_ms

end module tendroforge_server
