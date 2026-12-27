!> Servidor embebido: conecta libmicrohttpd con la aplicación y gobierna arranque y apagado.
module tendroforge_server
  use, intrinsic :: iso_c_binding, only: c_char, c_f_pointer, c_int, c_null_char, c_ptr, c_size_t, &
                                         c_signed_char, c_associated
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_health, only: is_health_path
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_log, only: log_error, log_info, log_request
  use tendroforge_text, only: to_text
  implicit none
  private
  public :: run_server

  integer, parameter :: POLL_MS = 1000, DRAIN_POLL_MS = 50
  integer, parameter :: MAX_REQUEST_ID = 64, RANDOM_ID_BYTES = 16
  character(len=*), parameter :: ID_CHARACTERS = &
    'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_.'

  ! El callback de C no recibe contexto; hay un servidor por proceso.
  type(app_t), pointer :: active_app => null()

  interface
    integer(c_int) function tendroforge_server_start(host, port, max_body, max_connections, idle_timeout_s) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: host(*)
      integer(c_int), value :: port, max_body, max_connections, idle_timeout_s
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
    integer(c_size_t) function strlen(text) bind(C)
      import :: c_ptr, c_size_t
      type(c_ptr), value :: text
    end function strlen
    type(c_ptr) function strerror(code) bind(C)
      import :: c_int, c_ptr
      integer(c_int), value :: code
    end function strerror
  end interface

contains

  !> Bloquea hasta recibir SIGTERM o SIGINT y terminar las peticiones en curso.
  subroutine run_server(app, config, error)
    type(app_t), intent(in), target :: app
    type(config_t), intent(in) :: config
    type(error_t), allocatable, intent(out) :: error
    integer(c_int) :: status

    active_app => app
    status = tendroforge_server_start(config%host//c_null_char, int(config%port, c_int), &
                                int(config%max_body_bytes, c_int), int(config%max_connections, c_int), &
                                int(config%idle_timeout_s, c_int))
    if (status /= 0) then
      call fail(error, 'server.start', 'No se pudo escuchar en '//config%host//':'// &
                to_text(config%port)//': '//from_c(strerror(status)))
      return
    end if
    call log_info('listening on '//config%host//':'//to_text(config%port))

    do while (tendroforge_server_stop_requested() == 0)
      if (tendroforge_server_poll(POLL_MS) /= 0) cycle
      call fail(error, 'server.poll', 'El bucle de red falló')
      exit
    end do
    if (.not. allocated(error)) call drain(config%shutdown_grace_s)
    call tendroforge_server_stop()
    call log_info('stopped')
  end subroutine run_server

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
  end function read_request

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

  function from_c(text) result(copy)
    type(c_ptr), intent(in) :: text
    character(len=:), allocatable :: copy
    copy = from_buffer(text, int(strlen(text)))
  end function from_c

  function from_buffer(data, length) result(copy)
    type(c_ptr), intent(in) :: data
    integer, intent(in) :: length
    character(len=:), allocatable :: copy
    character(kind=c_char), pointer :: characters(:)
    integer :: i

    allocate (character(len=length) :: copy)
    if (length == 0 .or. .not. c_associated(data)) return
    call c_f_pointer(data, characters, [length])
    do i = 1, length
      copy(i:i) = characters(i)
    end do
  end function from_buffer

  integer(int64) function elapsed_ms(start)
    integer(int64), intent(in) :: start
    integer(int64) :: now, rate
    call system_clock(now, rate)
    elapsed_ms = (now - start)*1000/rate
  end function elapsed_ms

end module tendroforge_server
