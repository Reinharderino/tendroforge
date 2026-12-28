!> Arnés de las pruebas de punta a punta: lanzar el binario real, hablarle por HTTP o por un socket
!> crudo, mandarle señales y leer sus logs. Todo en Fortran; e2e_shim.c solo expone POSIX.
module e2e_harness
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, c_null_char
  use, intrinsic :: iso_fortran_env, only: int64, output_unit
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: to_lower, to_text
  implicit none
  private
  public :: server_t, reply_t, check, finish, start_server, launch_server, wait_listening, run_once, request
  public :: connect_raw, send_raw, read_all, shutdown_write, close_raw, now_ms, sleep_ms, children_of
  public :: process_exists, signal_process, contains_text, count_text, header_of
  public :: SIGNAL_TERM, SIGNAL_KILL, SIGNAL_STOP, SIGNAL_CONT, NL, CRLF

  character(len=*), parameter :: NL = achar(10), CRLF = achar(13)//achar(10)
  integer, parameter :: SIGNAL_TERM = 0, SIGNAL_KILL = 1, SIGNAL_STOP = 2, SIGNAL_CONT = 3
  integer, parameter :: CHUNK = 65536

  integer, save :: passed = 0, failed = 0

  !> Un proceso del binario bajo prueba, con el puerto en que escucha y todo lo que escribió.
  type :: server_t
    integer :: pid = 0, port = 0, output_fd = -1, exit_code = -1
    character(len=:), allocatable :: output
  contains
    procedure :: drain
    procedure :: stop => stop_server
    procedure :: wait => wait_server
  end type server_t

  type :: reply_t
    integer :: status = 0
    type(pair_list_t) :: headers  !< nombres en minúsculas
    character(len=:), allocatable :: body
  end type reply_t

  interface
    integer(c_int) function e2e_spawn(path, env, output) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*), env(*)
      integer(c_int), intent(out) :: output
    end function e2e_spawn
    integer(c_int) function e2e_read(fd, buffer, capacity) bind(C)
      import :: c_char, c_int
      integer(c_int), value :: fd, capacity
      character(kind=c_char), intent(out) :: buffer(*)
    end function e2e_read
    integer(c_int) function e2e_try_wait(pid) bind(C)
      import :: c_int
      integer(c_int), value :: pid
    end function e2e_try_wait
    integer(c_int) function e2e_signal(pid, which) bind(C)
      import :: c_int
      integer(c_int), value :: pid, which
    end function e2e_signal
    subroutine e2e_close(fd) bind(C)
      import :: c_int
      integer(c_int), value :: fd
    end subroutine e2e_close
    integer(c_int) function e2e_free_port() bind(C)
      import :: c_int
    end function e2e_free_port
    integer(c_int) function e2e_connect(port) bind(C)
      import :: c_int
      integer(c_int), value :: port
    end function e2e_connect
    integer(c_int) function e2e_send(fd, data, length) bind(C)
      import :: c_char, c_int
      integer(c_int), value :: fd, length
      character(kind=c_char), intent(in) :: data(*)
    end function e2e_send
    integer(c_int) function e2e_recv(fd, buffer, capacity, timeout_ms) bind(C)
      import :: c_char, c_int
      integer(c_int), value :: fd, capacity, timeout_ms
      character(kind=c_char), intent(out) :: buffer(*)
    end function e2e_recv
    subroutine e2e_shutdown_write(fd) bind(C)
      import :: c_int
      integer(c_int), value :: fd
    end subroutine e2e_shutdown_write
    subroutine e2e_sleep_ms(milliseconds) bind(C)
      import :: c_int
      integer(c_int), value :: milliseconds
    end subroutine e2e_sleep_ms
    integer(c_long_long) function e2e_now_ms() bind(C)
      import :: c_long_long
    end function e2e_now_ms
  end interface

contains

  ! ---- Resultados ----

  subroutine check(name, condition, detail)
    character(len=*), intent(in) :: name
    logical, intent(in) :: condition
    character(len=*), intent(in), optional :: detail
    if (condition) then
      passed = passed + 1
      write (output_unit, '(a)') 'ok     '//name
    else
      failed = failed + 1
      if (present(detail)) then
        write (output_unit, '(a)') 'FALLA  '//name//'  '//detail(:min(len(detail), 2000))
      else
        write (output_unit, '(a)') 'FALLA  '//name
      end if
    end if
    flush (output_unit)
  end subroutine check

  subroutine finish()
    write (output_unit, '(/,i0,a)') failed, ' fallidas'
    if (failed > 0) stop 1, quiet=.true.
  end subroutine finish

  ! ---- Procesos ----

  !> Lanza el binario y espera hasta 5 s a que escuche. `env` va como "CLAVE=valor" por línea; "{port}"
  !> se reemplaza por el puerto elegido (PUBLIC_URL lo necesita antes de arrancar).
  function start_server(binary, env) result(server)
    character(len=*), intent(in) :: binary
    character(len=*), intent(in), optional :: env
    type(server_t) :: server
    if (present(env)) then
      server = launch_server(binary, env)
    else
      server = launch_server(binary)
    end if
    call wait_listening(server)
  end function start_server

  !> Lanza sin esperar: para arrancar varias réplicas a la vez.
  function launch_server(binary, env) result(server)
    character(len=*), intent(in) :: binary
    character(len=*), intent(in), optional :: env
    type(server_t) :: server
    character(len=:), allocatable :: environment

    server%port = int(e2e_free_port())
    environment = 'PORT='//to_text(server%port)//NL
    if (present(env)) environment = environment//replace_all(env, '{port}', to_text(server%port))
    call spawn(server, binary, environment)
  end function launch_server

  subroutine wait_listening(server)
    type(server_t), intent(inout) :: server
    integer :: attempt, fd

    do attempt = 1, 200
      fd = int(e2e_connect(int(server%port, c_int)))
      if (fd >= 0) then
        call e2e_close(int(fd, c_int))
        return
      end if
      call server%drain()
      if (e2e_try_wait(int(server%pid, c_int)) >= 0) exit
      call sleep_ms(50)
    end do
    call server%drain()
    write (output_unit, '(a)') 'el servidor no arrancó: '//server%output
    stop 2, quiet=.true.
  end subroutine wait_listening

  !> Lanza el binario y espera a que termine solo (para los errores de arranque).
  function run_once(binary, env) result(server)
    character(len=*), intent(in) :: binary
    character(len=*), intent(in), optional :: env
    type(server_t) :: server
    character(len=:), allocatable :: environment
    logical :: done

    server%port = int(e2e_free_port())
    environment = 'PORT='//to_text(server%port)//NL
    if (present(env)) environment = environment//env
    call spawn(server, binary, environment)
    done = server%wait(20000)
  end function run_once

  subroutine spawn(server, binary, environment)
    type(server_t), intent(inout) :: server
    character(len=*), intent(in) :: binary, environment
    integer(c_int) :: fd
    server%output = ''
    server%pid = int(e2e_spawn(binary//c_null_char, environment//c_null_char, fd))
    server%output_fd = int(fd)
    if (server%pid <= 0) error stop 'e2e: no se pudo lanzar el binario'
  end subroutine spawn

  !> Junta lo que el proceso haya escrito. Hay que llamarla a menudo: si el pipe se llena, el proceso se
  !> bloquea escribiendo sus logs.
  subroutine drain(self)
    class(server_t), intent(inout) :: self
    character(kind=c_char) :: buffer(CHUNK)
    integer :: count, i
    character(len=:), allocatable :: piece

    if (self%output_fd < 0) return
    do
      count = int(e2e_read(int(self%output_fd, c_int), buffer, int(CHUNK, c_int)))
      if (count <= 0) exit
      allocate (character(len=count) :: piece)
      do i = 1, count
        piece(i:i) = buffer(i)
      end do
      self%output = self%output//piece
      deallocate (piece)
    end do
  end subroutine drain

  !> Espera a que el proceso termine, hasta timeout_ms. Verdadero si terminó.
  logical function wait_server(self, timeout_ms) result(done)
    class(server_t), intent(inout) :: self
    integer, intent(in) :: timeout_ms
    integer(int64) :: deadline
    integer :: status

    deadline = now_ms() + timeout_ms
    done = self%exit_code >= 0
    do while (.not. done)
      call self%drain()
      status = int(e2e_try_wait(int(self%pid, c_int)))
      if (status >= 0) then
        self%exit_code = status
        done = .true.
      else if (now_ms() > deadline) then
        exit
      else
        call sleep_ms(10)
      end if
    end do
    call self%drain()
    if (done .and. self%output_fd >= 0) then
      call e2e_close(int(self%output_fd, c_int))
      self%output_fd = -1
    end if
  end function wait_server

  !> SIGTERM y espera. Devuelve el código de salida y, en elapsed_ms, cuánto tardó.
  subroutine stop_server(self, code, elapsed_ms)
    class(server_t), intent(inout) :: self
    integer, intent(out), optional :: code
    integer(int64), intent(out), optional :: elapsed_ms
    integer(int64) :: started
    logical :: done

    started = now_ms()
    call signal_process(self%pid, SIGNAL_TERM)
    done = self%wait(30000)
    if (.not. done) then
      call signal_process(self%pid, SIGNAL_KILL)
      done = self%wait(5000)
    end if
    if (present(code)) code = self%exit_code
    if (present(elapsed_ms)) elapsed_ms = now_ms() - started
  end subroutine stop_server

  subroutine signal_process(pid, which)
    integer, intent(in) :: pid, which
    integer(c_int) :: status
    status = e2e_signal(int(pid, c_int), int(which, c_int))
  end subroutine signal_process

  !> Pids de los hijos de un proceso, separados por espacios (" 12 13 "), leídos de /proc.
  function children_of(pid) result(pids)
    integer, intent(in) :: pid
    character(len=:), allocatable :: pids
    character(len=4096) :: line
    integer :: unit, status

    pids = ' '
    open (newunit=unit, file='/proc/'//to_text(pid)//'/task/'//to_text(pid)//'/children', action='read', &
          status='old', iostat=status)
    if (status /= 0) return
    line = ''
    read (unit, '(a)', iostat=status) line
    close (unit)
    pids = ' '//trim(line)//' '
  end function children_of

  logical function process_exists(pid)
    integer, intent(in) :: pid
    inquire (file='/proc/'//to_text(pid)//'/stat', exist=process_exists)
  end function process_exists

  ! ---- HTTP ----

  !> Una petición por conexión. `headers` va como "Nombre: valor" por línea.
  function request(port, method, path, body, headers, timeout_ms) result(reply)
    integer, intent(in) :: port
    character(len=*), intent(in) :: method, path
    character(len=*), intent(in), optional :: body, headers
    integer, intent(in), optional :: timeout_ms
    type(reply_t) :: reply
    character(len=:), allocatable :: message, payload, extra, raw
    integer :: fd, wait

    payload = ''
    if (present(body)) payload = body
    extra = ''
    if (present(headers)) extra = replace_all(headers, NL, CRLF)
    if (len(extra) > 0) extra = extra//CRLF
    wait = 5000
    if (present(timeout_ms)) wait = timeout_ms
    message = method//' '//path//' HTTP/1.1'//CRLF//'Host: 127.0.0.1:'//to_text(port)//CRLF// &
              'Connection: close'//CRLF//extra
    if (present(body) .or. method == 'POST' .or. method == 'PUT' .or. method == 'PATCH') then
      message = message//'Content-Length: '//to_text(len(payload))//CRLF
    end if
    message = message//CRLF//payload
    reply%body = ''
    fd = connect_raw(port)
    if (fd < 0) return
    call send_raw(fd, message)
    raw = read_all(fd, wait)
    call close_raw(fd)
    call parse_reply(raw, method == 'HEAD', reply)
  end function request

  subroutine parse_reply(raw, head_only, reply)
    character(len=*), intent(in) :: raw
    logical, intent(in) :: head_only
    type(reply_t), intent(inout) :: reply
    character(len=:), allocatable :: line
    integer :: header_end, position, finish_line, colon, status

    header_end = index(raw, CRLF//CRLF)
    if (header_end == 0 .or. index(raw, 'HTTP/1.') /= 1) return
    read (raw(10:12), *, iostat=status) reply%status
    if (status /= 0) reply%status = 0
    position = index(raw, CRLF) + 2
    do while (position < header_end + 2)
      finish_line = position + index(raw(position:), CRLF) - 2
      line = raw(position:finish_line)
      colon = index(line, ':')
      if (colon > 0) call reply%headers%add(to_lower(line(:colon - 1)), trim(adjustl(line(colon + 1:))))
      position = finish_line + 3
    end do
    if (.not. head_only) reply%body = raw(header_end + 4:)
  end subroutine parse_reply

  function header_of(reply, name) result(value)
    type(reply_t), intent(in) :: reply
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    value = reply%headers%get(to_lower(name))
  end function header_of

  ! ---- Sockets crudos ----

  integer function connect_raw(port)
    integer, intent(in) :: port
    connect_raw = int(e2e_connect(int(port, c_int)))
  end function connect_raw

  subroutine send_raw(fd, data)
    integer, intent(in) :: fd
    character(len=*), intent(in) :: data
    integer(c_int) :: sent
    if (len(data) == 0) return
    sent = e2e_send(int(fd, c_int), data, len(data, c_int))
  end subroutine send_raw

  !> Lee hasta que el otro lado cierre o no llegue nada en timeout_ms.
  function read_all(fd, timeout_ms) result(data)
    integer, intent(in) :: fd, timeout_ms
    character(len=:), allocatable :: data, piece
    character(kind=c_char) :: buffer(CHUNK)
    integer :: count, i

    data = ''
    do
      count = int(e2e_recv(int(fd, c_int), buffer, int(CHUNK, c_int), int(timeout_ms, c_int)))
      if (count <= 0) exit
      allocate (character(len=count) :: piece)
      do i = 1, count
        piece(i:i) = buffer(i)
      end do
      data = data//piece
      deallocate (piece)
    end do
  end function read_all

  subroutine shutdown_write(fd)
    integer, intent(in) :: fd
    call e2e_shutdown_write(int(fd, c_int))
  end subroutine shutdown_write

  subroutine close_raw(fd)
    integer, intent(in) :: fd
    if (fd >= 0) call e2e_close(int(fd, c_int))
  end subroutine close_raw

  ! ---- Utilidades ----

  integer(int64) function now_ms()
    now_ms = int(e2e_now_ms(), int64)
  end function now_ms

  subroutine sleep_ms(milliseconds)
    integer, intent(in) :: milliseconds
    call e2e_sleep_ms(int(milliseconds, c_int))
  end subroutine sleep_ms

  pure logical function contains_text(text, fragment)
    character(len=*), intent(in) :: text, fragment
    contains_text = index(text, fragment) > 0
  end function contains_text

  pure integer function count_text(text, fragment)
    character(len=*), intent(in) :: text, fragment
    integer :: start, found
    count_text = 0
    start = 1
    do
      found = index(text(start:), fragment)
      if (found == 0) exit
      count_text = count_text + 1
      start = start + found + len(fragment) - 1
      if (start > len(text)) exit
    end do
  end function count_text

  pure function replace_all(text, old, new) result(changed)
    character(len=*), intent(in) :: text, old, new
    character(len=:), allocatable :: changed
    integer :: start, found
    changed = ''
    start = 1
    do
      found = index(text(start:), old)
      if (found == 0) exit
      changed = changed//text(start:start + found - 2)//new
      start = start + found - 1 + len(old)
    end do
    changed = changed//text(start:)
  end function replace_all

end module e2e_harness
