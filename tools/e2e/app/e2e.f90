!> Pruebas de punta a punta contra el binario real.
!>
!>     e2e <binario de la app> <binario del proveedor OIDC falso>
!>
!> Necesita DATABASE_URL (un PostgreSQL desechable) para las pruebas de base, migraciones y sesiones.
program e2e
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
  use, intrinsic :: iso_fortran_env, only: int64
  use e2e_harness, only: check, children_of, close_raw, connect_raw, contains_text, count_text, CRLF, finish, &
                         header_of, launch_server, NL, process_exists, read_all, reply_t, request, run_once, send_raw, &
                         server_t, shutdown_write, signal_process, SIGNAL_CONT, SIGNAL_KILL, SIGNAL_STOP, SIGNAL_TERM, sleep_ms, &
                         start_server, now_ms, wait_listening
  use tendroforge_app, only: app_t
  use tendroforge_api_clients, only: assign_client_role, create_api_client
  use tendroforge_auth, only: assign_role, create_user, define_role, grant_permission
  use tendroforge_crypto, only: base64url_encode
  use tendroforge_protobuf, only: pb_reader_t, pb_writer_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_disconnect, db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_text, only: to_lower, to_text
  use tendroforge_url, only: percent_encode
  implicit none

  interface
    integer(c_int) function mkdir(path, mode) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: mode
    end function mkdir
  end interface

  character(len=*), parameter :: FORM = 'Content-Type: application/x-www-form-urlencoded'
  character(len=*), parameter :: JSON_TYPE = 'Content-Type: application/json'
  character(len=:), allocatable :: binary, fake_binary, database_url

  binary = argument(1)
  fake_binary = argument(2)
  database_url = environment('DATABASE_URL')

  call test_requests()
  call test_drain()
  call test_grace()
  call test_workers()
  call test_cors()
  call test_database()
  call test_jobs()
  call test_connect_wire()
  call test_migrations()
  call test_auth()
  call test_startup_errors()
  call finish()

contains

  ! ---- Utilidades ----

  function argument(position) result(text)
    integer, intent(in) :: position
    character(len=:), allocatable :: text
    integer :: length
    call get_command_argument(position, length=length)
    if (length == 0) error stop 'uso: e2e <binario> <proveedor-oidc-falso>'
    allocate (character(len=length) :: text)
    call get_command_argument(position, text)
  end function argument

  function environment(name) result(value)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    integer :: length
    call get_environment_variable(name, length=length)
    allocate (character(len=length) :: value)
    if (length > 0) call get_environment_variable(name, value)
  end function environment

  !> Texto en `pointer` de un cuerpo JSON, o '' si no es JSON o no está.
  function json_text(body, pointer) result(value)
    character(len=*), intent(in) :: body, pointer
    character(len=:), allocatable :: value
    type(json_t) :: document
    type(error_t), allocatable :: error
    value = ''
    call json_parse(body, document, error)
    if (.not. allocated(error)) call document%get_text(pointer, value, error)
    if (allocated(error)) value = ''
  end function json_text

  integer function json_int(body, pointer)
    character(len=*), intent(in) :: body, pointer
    type(json_t) :: document
    type(error_t), allocatable :: error
    json_int = -1
    call json_parse(body, document, error)
    if (.not. allocated(error)) call document%get_int(pointer, json_int, error)
    if (allocated(error)) json_int = -1
  end function json_int

  !> Todas las líneas no vacías son JSON y tienen `field`; devuelve cuántas son.
  integer function json_lines(output, field)
    character(len=*), intent(in) :: output, field
    type(json_t) :: document
    type(error_t), allocatable :: error
    integer :: start, finish_line
    json_lines = 0
    start = 1
    do while (start <= len(output))
      finish_line = index(output(start:), NL)
      if (finish_line == 0) then
        finish_line = len(output) + 1
      else
        finish_line = start + finish_line - 1
      end if
      if (finish_line > start) then
        call json_parse(output(start:finish_line - 1), document, error)
        if (allocated(error)) then
          json_lines = -1
          return
        end if
        if (.not. document%has('/'//field)) then
          json_lines = -1
          return
        end if
        json_lines = json_lines + 1
      end if
      start = finish_line + 1
    end do
  end function json_lines

  logical function answers(port, timeout_ms)
    integer, intent(in) :: port, timeout_ms
    type(reply_t) :: reply
    reply = request(port, 'GET', '/health/live', timeout_ms=timeout_ms)
    answers = reply%status == 200
  end function answers

  !> Cuántos pids hay en " 12 13 ".
  integer function word_count(text)
    character(len=*), intent(in) :: text
    integer :: i
    word_count = 0
    do i = 2, len(text)
      if (text(i:i) /= ' ' .and. text(i - 1:i - 1) == ' ') word_count = word_count + 1
    end do
  end function word_count

  !> El n-ésimo pid de " 12 13 ".
  integer function word_at(text, n)
    character(len=*), intent(in) :: text
    integer, intent(in) :: n
    integer :: i, seen, start, status
    word_at = -1
    seen = 0
    start = 0
    do i = 2, len(text)
      if (text(i:i) /= ' ' .and. text(i - 1:i - 1) == ' ') then
        seen = seen + 1
        if (seen == n) start = i
      end if
      if (start > 0 .and. text(i:i) == ' ') then
        read (text(start:i - 1), *, iostat=status) word_at
        return
      end if
    end do
  end function word_at

  logical function wait_children(pid, expected, timeout_ms)
    integer, intent(in) :: pid, expected, timeout_ms
    integer(int64) :: deadline
    deadline = now_ms() + timeout_ms
    do
      wait_children = word_count(children_of(pid)) == expected
      if (wait_children .or. now_ms() > deadline) return
      call sleep_ms(50)
    end do
  end function wait_children

  logical function none_alive(pids)
    character(len=*), intent(in) :: pids
    integer :: i
    none_alive = .true.
    do i = 1, word_count(pids)
      if (process_exists(word_at(pids, i))) none_alive = .false.
    end do
  end function none_alive

  !> URL de la base que trabaja en un esquema propio y recién creado.
  function isolated_database(schema) result(url)
    character(len=*), intent(in) :: schema
    character(len=:), allocatable :: url
    type(app_t) :: scratch
    type(config_t) :: config
    type(error_t), allocatable :: error

    call load_config(config, error)
    config%database_migrate = .false.
    call use_database(scratch, config, error)
    if (.not. allocated(error)) call db_execute('drop schema if exists '//schema//' cascade', error=error)
    if (.not. allocated(error)) call db_execute('create schema '//schema, error=error)
    if (allocated(error)) error stop 'e2e: no se pudo preparar el esquema '//schema
    call db_disconnect()
    if (index(database_url, '?') > 0) then
      url = database_url//'&options=-csearch_path%3D'//schema
    else
      url = database_url//'?options=-csearch_path%3D'//schema
    end if
  end function isolated_database

  !> Valor de la cookie de sesión en los Set-Cookie de una respuesta, o ''.
  function session_cookie(reply) result(cookie)
    type(reply_t), intent(in) :: reply
    character(len=:), allocatable :: cookie, value
    integer :: i
    cookie = ''
    do i = 1, reply%headers%count()
      if (reply%headers%name_at(i) /= 'set-cookie') cycle
      value = reply%headers%value_at(i)
      if (index(value, '__Host-tf_session=') == 1) cookie = value(:index(value, ';') - 1)
    end do
  end function session_cookie

  function set_cookie_header(reply) result(value)
    type(reply_t), intent(in) :: reply
    character(len=:), allocatable :: value
    integer :: i
    value = ''
    do i = 1, reply%headers%count()
      if (reply%headers%name_at(i) == 'set-cookie') value = reply%headers%value_at(i)
    end do
  end function set_cookie_header

  !> El token CSRF de un formulario HTML (name="_csrf" value="...").
  function csrf_in(html) result(token)
    character(len=*), intent(in) :: html
    character(len=:), allocatable :: token
    character(len=*), parameter :: MARK = 'name="_csrf" value="'
    integer :: at
    token = ''
    at = index(html, MARK)
    if (at > 0 .and. at + len(MARK) + 42 <= len(html)) token = html(at + len(MARK):at + len(MARK) + 42)
  end function csrf_in

  ! ---- Trabajos en segundo plano ----

  subroutine test_jobs()
    type(server_t) :: server, without
    character(len=:), allocatable :: url, children, pid
    type(reply_t) :: reply
    integer :: job_worker

    if (len(database_url) == 0) then
      call check('los trabajos necesitan DATABASE_URL', .false.)
      return
    end if
    url = isolated_database('tf_e2e_trabajos')
    server = start_server(binary, 'DATABASE_URL='//url//NL//'WORKERS=1'//NL//'JOB_POLL_MS=100'//NL//'JOB_BACKOFF_S=1')
    call check('con trabajos registrados hay un proceso de trabajos aparte', wait_children(server%pid, 2, 5000), &
               children_of(server%pid))
    call connect_to(url)

    call run_sql('INSERT INTO tf_jobs (kind, payload) VALUES (''greetings.record'', ''{"name": "Ana"}'')')
    call check('un trabajo encolado lo ejecuta el worker de trabajos', wait_job('greetings.record', 'done', 10000))
    call server%drain()
    call check('y su handler corrió', contains_text(server%output, 'greeting recorded: Hola, Ana'), server%output)

    call run_sql('INSERT INTO tf_jobs (kind, payload, max_attempts) VALUES (''greetings.record'', ''{"name": "  "}'', 2)')
    call check('un handler que falla agota sus intentos y queda dead', wait_job_with('greetings.record', '"  "', 'dead', 15000))
    call run_sql('INSERT INTO tf_jobs (kind, max_attempts) VALUES (''sin.handler'', 1)')
    call check('un tipo sin handler queda dead', wait_job('sin.handler', 'dead', 10000))
    call check('con el motivo', contains_text(job_error('sin.handler'), 'jobs.no_handler'), job_error('sin.handler'))

    reply = request(server%port, 'GET', '/api/hello/Ana')
    call check('mientras tanto, HTTP responde', reply%status == 200)

    ! Si el proceso de trabajos muere, el maestro lo reemplaza y la cola sigue.
    call server%drain()
    pid = pid_of_line(server%output, 'job worker started')
    job_worker = 0
    if (len(pid) > 0) read (pid, *) job_worker
    call check('se identifica al worker de trabajos', job_worker > 0, server%output)
    if (job_worker > 0) then
      call signal_process(job_worker, SIGNAL_KILL)
      call run_sql('INSERT INTO tf_jobs (kind, payload) VALUES (''greetings.record'', ''{"name": "Luz"}'')')
      call check('lo reemplaza y el trabajo se ejecuta', wait_job_with('greetings.record', 'Luz', 'done', 15000))
    end if
    call server%stop()
    call server%drain()
    call check('al terminar, el worker de trabajos cierra ordenadamente', contains_text(server%output, 'job worker stopped'), &
               server%output)
    call db_disconnect()

    ! Sin trabajos que ejecutar (JOB_WORKERS=0) no se lanza ninguno, aunque haya base de datos.
    without = start_server(binary, 'DATABASE_URL='//url//NL//'WORKERS=1'//NL//'JOB_WORKERS=0')
    call check('JOB_WORKERS=0 no lanza worker de trabajos', wait_children(without%pid, 1, 5000))
    call sleep_ms(800)
    children = children_of(without%pid)
    call check('y sigue siendo uno solo', word_count(children) == 1, children)
    call without%stop()
  end subroutine test_jobs

  subroutine run_sql(sql)
    character(len=*), intent(in) :: sql
    type(error_t), allocatable :: error

    call db_execute(sql, error=error)
    if (allocated(error)) error stop 'e2e: '//error%message
  end subroutine run_sql

  !> Conecta este proceso a la base aislada para encolar y mirar la cola.
  subroutine connect_to(url)
    character(len=*), intent(in) :: url
    type(app_t) :: scratch
    type(config_t) :: config
    type(error_t), allocatable :: error

    call load_config(config, error)
    config%database_url = url
    config%database_migrate = .false.
    call use_database(scratch, config, error)
    if (allocated(error)) error stop 'e2e: no se pudo conectar a '//url
  end subroutine connect_to

  logical function wait_job(kind, status, limit_ms)
    character(len=*), intent(in) :: kind, status
    integer, intent(in) :: limit_ms
    integer(int64) :: deadline

    deadline = now_ms() + limit_ms
    wait_job = .false.
    do
      if (job_state(kind) == status) then
        wait_job = .true.
        return
      end if
      if (now_ms() > deadline) return
      call sleep_ms(100)
    end do
  end function wait_job

  !> Como wait_job, pero para el trabajo cuyo payload menciona `needle`.
  logical function wait_job_with(kind, needle, status, limit_ms)
    character(len=*), intent(in) :: kind, needle, status
    integer, intent(in) :: limit_ms
    type(result_t) :: result
    type(error_t), allocatable :: error
    integer(int64) :: deadline

    deadline = now_ms() + limit_ms
    wait_job_with = .false.
    do
      call db_query('SELECT status FROM tf_jobs WHERE kind = '''//kind//''' AND payload::text LIKE ''%'//needle//'%''', &
                    result=result, error=error)
      if (.not. allocated(error)) then
        if (result%rows() > 0) then
          if (result%as_text(1, 'status') == status) then
            wait_job_with = .true.
            return
          end if
        end if
      end if
      if (now_ms() > deadline) return
      call sleep_ms(100)
    end do
  end function wait_job_with

  !> Estado del trabajo más antiguo de ese tipo, o ''.
  function job_state(kind) result(status)
    character(len=*), intent(in) :: kind
    character(len=:), allocatable :: status
    type(result_t) :: result
    type(error_t), allocatable :: error

    status = ''
    call db_query('SELECT status FROM tf_jobs WHERE kind = '''//kind//''' ORDER BY id LIMIT 1', result=result, error=error)
    if (allocated(error)) return
    if (result%rows() == 1) status = result%as_text(1, 'status')
  end function job_state

  function job_error(kind) result(text)
    character(len=*), intent(in) :: kind
    character(len=:), allocatable :: text
    type(result_t) :: result
    type(error_t), allocatable :: error

    text = ''
    call db_query('SELECT last_error FROM tf_jobs WHERE kind = '''//kind//''' ORDER BY id LIMIT 1', result=result, error=error)
    if (allocated(error)) return
    if (result%rows() == 1) text = result%as_text(1, 'last_error')
  end function job_error

  !> El `pid` de la línea de log (JSON) que dice `message`.
  function pid_of_line(output, message) result(pid)
    character(len=*), intent(in) :: output, message
    character(len=:), allocatable :: pid
    integer :: at, start, finish

    pid = ''
    at = index(output, '"message":"'//message//'"')
    if (at == 0) return
    start = index(output(:at), '"pid":', back=.true.)
    if (start == 0) return
    start = start + len('"pid":')
    finish = start + index(output(start:), ',') - 2
    pid = output(start:finish)
  end function pid_of_line

  ! ---- Connect por el cable ----

  !> Un cliente Connect contra el binario real: lo que el `app%handle` de las pruebas unitarias no cubre es el cuerpo binario
  !> (con bytes nulos y bytes de UTF-8) atravesando libmicrohttpd y la capa C, y las dos formas de autenticarse.
  subroutine test_connect_wire()
    character(len=*), parameter :: PASSWORD = 'una contraseña larga de verdad'
    character(len=*), parameter :: PATH = '/hola.v1.CategoriasService/'
    type(server_t) :: server
    type(reply_t) :: reply
    type(pb_writer_t) :: message
    type(error_t), allocatable :: error
    character(len=:), allocatable :: url, cookie, csrf, client_id, secret, token, session, bearer, first, standard, created_id
    integer(int64) :: user_id, client_record, key
    integer :: items, i

    if (len(database_url) == 0) then
      call check('Connect necesita DATABASE_URL', .false.)
      return
    end if
    url = isolated_database('tf_e2e_connect')
    server = start_server(binary, 'DATABASE_URL='//url//NL//'WORKERS=1'//NL//'JOB_WORKERS=0')
    call connect_to(url)
    call run_sql('CREATE TABLE categorias (id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY, nombre varchar(60) NOT NULL)')
    call run_sql('INSERT INTO categorias (nombre) VALUES (''Ñandú'' ), (''Bebidas''), (''Zapatos'')')
    call create_user('conectada@example.com', PASSWORD, user_id, error)
    call define_role('lector', error)
    call grant_permission('lector', 'catalogo.ver', error)
    call grant_permission('lector', 'catalogo.editar', error)
    call assign_role(user_id, 'lector', error)

    reply = request(server%port, 'POST', '/api/session', '{"email": "conectada@example.com", "password": "'//PASSWORD//'"}', &
                    JSON_TYPE)
    cookie = session_cookie(reply)
    reply = request(server%port, 'GET', '/api/me', headers='Cookie: '//cookie)
    csrf = json_text(reply%body, '/csrf')
    session = 'Cookie: '//cookie//NL//'X-CSRF-Token: '//csrf

    ! -- JSON, con sesión
    reply = request(server%port, 'POST', PATH//'List', '{"limit": 2}', JSON_TYPE//NL//session)
    call check('Connect JSON: List responde 200 | '//reply%body, reply%status == 200 .and. &
               header_of(reply, 'Content-Type') == 'application/json')
    call check('Connect JSON: dos filas y más páginas', json_int(reply%body, '/limit') == 2 .and. &
               contains_text(reply%body, '"has_more":true') .and. contains_text(reply%body, '"nombre":"Bebidas"'), reply%body)
    reply = request(server%port, 'POST', PATH//'List', '{}', JSON_TYPE)
    call check('Connect: sin sesión, 401', reply%status == 401)
    reply = request(server%port, 'POST', PATH//'List', '{}', JSON_TYPE//NL//'Cookie: '//cookie)
    call check('Connect: con cookie pero sin token CSRF, 403 (una sesión es de navegador)', reply%status == 403)

    ! -- Binario con un cero explícito (offset = 0 es el byte 00) y UTF-8 en la respuesta
    message = pb_writer_t()
    call message%int32(1, 5)
    call message%int32(2, 0)
    reply = request(server%port, 'POST', PATH//'List', message%contents(), 'Content-Type: application/proto'//NL//session)
    call check('Connect binario: List responde 200 en application/proto', reply%status == 200 .and. &
               header_of(reply, 'Content-Type') == 'application/proto')
    call read_list(reply%body, items, first, key)
    call check('Connect binario: tres filas, en orden, y el cuerpo con ceros llegó entero', items == 3 .and. &
               first == 'Bebidas', first)
    call check('Connect binario: una fila con la clave', key > 0)

    message = pb_writer_t()
    call message%int64(1, key)
    reply = request(server%port, 'POST', PATH//'Get', message%contents(), 'Content-Type: application/proto'//NL//session)
    call check('Connect binario: Get', reply%status == 200 .and. contains_text(reply%body, 'Bebidas'), reply%body)
    message = pb_writer_t()
    call message%string(3, 'Ñand')
    reply = request(server%port, 'POST', PATH//'List', message%contents(), 'Content-Type: application/proto'//NL//session)
    call read_list(reply%body, items, first, key)
    call check('Connect binario: q con UTF-8 en la petición, y UTF-8 en la respuesta', items == 1 .and. first == 'Ñandú', first)

    ! -- Un cliente de servicio: token Bearer, sin CSRF
    call create_api_client('conector', client_id, secret, client_record, error)
    call assign_client_role(client_record, 'lector', error)
    standard = base64url_encode(client_id//':'//secret)
    do i = 1, len(standard)
      if (standard(i:i) == '-') standard(i:i) = '+'
      if (standard(i:i) == '_') standard(i:i) = '/'
    end do
    standard = standard//repeat('=', mod(4 - mod(len(standard), 4), 4))
    reply = request(server%port, 'POST', '/oauth/token', 'grant_type=client_credentials', &
                    FORM//NL//'Authorization: Basic '//standard)
    token = json_text(reply%body, '/access_token')
    call check('el cliente de API obtiene un token', reply%status == 200 .and. len(token) > 20, reply%body)
    bearer = 'Authorization: Bearer '//token
    reply = request(server%port, 'POST', PATH//'List', '{"limit": 1}', JSON_TYPE//NL//bearer)
    call check('Connect con Bearer: 200 sin token CSRF', reply%status == 200 .and. contains_text(reply%body, '"items"'), reply%body)

    ! -- Escrituras por el cable: JSON y binario, con la clave de la fila creada
    reply = request(server%port, 'POST', PATH//'Create', '{"nombre": "Ñoño"}', JSON_TYPE//NL//bearer)
    call check('Connect Create JSON: 200 con la fila y su id como texto | '//reply%body, reply%status == 200 .and. &
               json_text(reply%body, '/nombre') == 'Ñoño' .and. len(json_text(reply%body, '/id')) > 0)
    created_id = json_text(reply%body, '/id')
    message = pb_writer_t()
    call message%string(2, 'Binaria ñ')
    reply = request(server%port, 'POST', PATH//'Create', message%contents(), 'Content-Type: application/proto'//NL//bearer)
    call check('Connect Create binario: 200 en application/proto', reply%status == 200 .and. &
               header_of(reply, 'Content-Type') == 'application/proto' .and. contains_text(reply%body, 'Binaria ñ'))
    reply = request(server%port, 'POST', PATH//'Create', '{"nombre": "'//repeat('x', 61)//'"}', JSON_TYPE//NL//bearer)
    call check('Connect Create: un nombre de más de 60 caracteres es 400 invalid_argument', reply%status == 400 .and. &
               json_text(reply%body, '/code') == 'invalid_argument')
    reply = request(server%port, 'POST', PATH//'Update', '{"id": "'//created_id//'", "nombre": "Cambiada"}', JSON_TYPE//NL//bearer)
    call check('Connect Update JSON | '//reply%body, reply%status == 200 .and. json_text(reply%body, '/nombre') == 'Cambiada')
    reply = request(server%port, 'POST', PATH//'Update', '{"id": "'//created_id//'", "nombre": null}', JSON_TYPE//NL//bearer)
    call check('Connect Update: null en un obligatorio es 400', reply%status == 400)
    reply = request(server%port, 'POST', PATH//'Create', '{"nombre": "Con cookie"}', JSON_TYPE//NL//session)
    call check('Connect Create con cookie y token CSRF: 200', reply%status == 200 .and. &
               json_text(reply%body, '/nombre') == 'Con cookie')
    reply = request(server%port, 'POST', PATH//'Create', '{"nombre": "Sin token"}', JSON_TYPE//NL//'Cookie: '//cookie)
    call check('Connect Create con cookie pero sin token CSRF: 403, nada se guardó', reply%status == 403)
    reply = request(server%port, 'POST', PATH//'Delete', '{"id": "'//created_id//'"}', JSON_TYPE//NL//bearer)
    call check('Connect Delete JSON: {}', reply%status == 200 .and. reply%body == '{}', reply%body)
    reply = request(server%port, 'POST', PATH//'Delete', '{"id": "'//created_id//'"}', JSON_TYPE//NL//bearer)
    call check('Connect Delete de nuevo: 404 not_found', reply%status == 404 .and. json_text(reply%body, '/code') == 'not_found')

    ! -- Errores por el cable
    reply = request(server%port, 'POST', PATH//'Get', '{"id": "9999999"}', JSON_TYPE//NL//bearer)
    call check('Connect: fila ausente, 404 not_found', reply%status == 404 .and. json_text(reply%body, '/code') == 'not_found', &
               reply%body)
    reply = request(server%port, 'POST', PATH//'List', char(8)//char(150), 'Content-Type: application/proto'//NL//bearer)
    call check('Connect: protobuf cortado, 400 invalid_argument', reply%status == 400 .and. &
               json_text(reply%body, '/code') == 'invalid_argument', reply%body)
    reply = request(server%port, 'POST', PATH//'List', '{}', 'Content-Type: text/plain'//NL//bearer)
    call check('Connect: tipo de contenido no admitido, 415', reply%status == 415 .and. &
               contains_text(header_of(reply, 'Accept-Post'), 'application/proto'))
    reply = request(server%port, 'GET', PATH//'List', headers=bearer)
    call check('Connect: un GET no es una llamada, 405', reply%status == 405)
    reply = request(server%port, 'POST', PATH//'Update', '{}', JSON_TYPE//NL//bearer)
    call check('Connect: lo que no se ofrece no existe', reply%status == 404 .or. reply%status == 405)
    call server%stop()
    call db_disconnect()
  end subroutine test_connect_wire

  !> Cuenta las filas de una `ListCategoriasResponse` y devuelve el nombre y la clave de la primera.
  subroutine read_list(bytes, items, first_name, first_key)
    character(len=*), intent(in) :: bytes
    integer, intent(out) :: items
    character(len=:), allocatable, intent(out) :: first_name
    integer(int64), intent(out) :: first_key
    type(pb_reader_t) :: reader, row
    character(len=:), allocatable :: item, text
    integer(int64) :: value
    integer :: number, wire, inner, inner_wire
    logical :: ok, ok_row

    items = 0
    first_name = ''
    first_key = 0
    call reader%init(bytes)
    do
      call reader%next(number, wire, ok)
      if (.not. ok) exit
      if (number /= 1) then
        call reader%skip(wire, ok)
        if (.not. ok) exit
        cycle
      end if
      call reader%read_bytes(item, ok)
      if (.not. ok) exit
      items = items + 1
      if (items > 1) cycle
      call row%init(item)
      do
        call row%next(inner, inner_wire, ok_row)
        if (.not. ok_row) exit
        if (inner == 1) then
          call row%read_varint(value, ok_row)
          first_key = value
        else if (inner == 2) then
          call row%read_bytes(text, ok_row)
          first_name = text
        else
          call row%skip(inner_wire, ok_row)
        end if
        if (.not. ok_row) exit
      end do
    end do
  end subroutine read_list

  ! ---- Peticiones ----

  subroutine test_requests()
    type(server_t) :: server
    type(reply_t) :: reply
    character(len=:), allocatable :: raw, statuses
    integer :: fd, code, i

    server = start_server(binary, 'MAX_BODY_BYTES=1000')
    reply = request(server%port, 'GET', '/api/hello/Jos%C3%A9')
    call check('JSON con UTF-8', reply%status == 200 .and. json_text(reply%body, '/message') == 'Hola, José', reply%body)
    call check('id generado', len(header_of(reply, 'X-Request-Id')) == 32)
    reply = request(server%port, 'GET', '/', headers='X-Request-Id: abc-1')
    call check('id propagado', header_of(reply, 'X-Request-Id') == 'abc-1')
    reply = request(server%port, 'GET', '/', headers='X-Request-Id: a"b c')
    call check('id sospechoso se reemplaza', len(header_of(reply, 'X-Request-Id')) == 32)
    reply = request(server%port, 'HEAD', '/')
    call check('HEAD sin cuerpo', reply%status == 200 .and. len(reply%body) == 0 .and. &
               len(header_of(reply, 'Content-Length')) > 0 .and. header_of(reply, 'Content-Length') /= '0')
    reply = request(server%port, 'GET', '/health/live')
    call check('/health/live', reply%status == 200)
    reply = request(server%port, 'GET', '/health/ready')
    call check('/health/ready', reply%status == 200)
    reply = request(server%port, 'GET', '/nada?token=secreto')
    call check('404 problem+json', reply%status == 404 .and. json_int(reply%body, '/status') == 404)
    reply = request(server%port, 'DELETE', '/')
    call check('405 con Allow', reply%status == 405 .and. header_of(reply, 'Allow') == 'GET, HEAD, POST, OPTIONS')
    reply = request(server%port, 'OPTIONS', '/api/hello/Ana')
    call check('OPTIONS 204 con Allow', reply%status == 204 .and. len(reply%body) == 0 .and. &
               header_of(reply, 'Allow') == 'GET, HEAD, OPTIONS')
    reply = request(server%port, 'GET', '/api/hello/%zz')
    call check('URL mal codificada', reply%status == 400)
    reply = request(server%port, 'GET', '/api/hello/a%00b')
    call check('byte nulo', reply%status == 400)
    reply = request(server%port, 'POST', '/', 'name=%3Cscript%3E', FORM)
    call check('formulario escapa HTML', reply%status == 200 .and. contains_text(reply%body, '&lt;script&gt;') .and. &
               .not. contains_text(reply%body, '<script>'), reply%body)
    reply = request(server%port, 'POST', '/', 'name=', FORM)
    call check('regla de dominio', reply%status == 422)
    reply = request(server%port, 'POST', '/', '{}', JSON_TYPE)
    call check('tipo de contenido', reply%status == 415)

    reply = request(server%port, 'POST', '/api/hello', '{"name": "José"}', JSON_TYPE)
    call check('POST JSON', reply%status == 200 .and. json_text(reply%body, '/message') == 'Hola, José', reply%body)
    reply = request(server%port, 'POST', '/api/hello', '{"name": "Ana"}')
    call check('JSON sin Content-Type', reply%status == 415)
    reply = request(server%port, 'POST', '/api/hello', '{"name": ', JSON_TYPE)
    call check('JSON malformado', reply%status == 400)
    reply = request(server%port, 'POST', '/api/hello', '{"name":"a","name":"b"}', JSON_TYPE)
    call check('JSON con clave duplicada', reply%status == 400)
    reply = request(server%port, 'POST', '/api/hello', '{"nombre": "Ana"}', JSON_TYPE)
    call check('JSON sin el campo', reply%status == 422)
    reply = request(server%port, 'POST', '/api/hello', '{"name": 5}', JSON_TYPE)
    call check('JSON con otro tipo', reply%status == 422)
    reply = request(server%port, 'POST', '/api/hello', '{"name": "  "}', JSON_TYPE)
    call check('JSON y regla de dominio', reply%status == 422)
    reply = request(server%port, 'POST', '/api/hello', repeat('[', 65)//repeat(']', 65), JSON_TYPE)
    call check('JSON demasiado profundo', reply%status == 400)

    reply = request(server%port, 'POST', '/', 'name='//repeat('a', 995), FORM)
    call check('cuerpo en el limite', reply%status == 422)
    reply = request(server%port, 'POST', '/', 'name='//repeat('a', 996), FORM)
    call check('413 por Content-Length', reply%status == 413)
    fd = connect_raw(server%port)
    call send_raw(fd, 'POST / HTTP/1.1'//CRLF//'Host: x'//CRLF//FORM//CRLF//'Transfer-Encoding: chunked'//CRLF// &
                  'Connection: close'//CRLF//CRLF//'258'//CRLF//repeat('a', 600)//CRLF//'258'//CRLF// &
                  repeat('a', 600)//CRLF//'0'//CRLF//CRLF)
    raw = read_all(fd, 3000)
    call close_raw(fd)
    call check('413 por chunked', index(raw, 'HTTP/1.1 413') == 1, raw(:min(len(raw), 80)))

    ! Tres peticiones por la misma conexión.
    statuses = ''
    fd = connect_raw(server%port)
    do i = 1, 3
      call send_raw(fd, 'GET / HTTP/1.1'//CRLF//'Host: x'//CRLF//CRLF)
      raw = read_all(fd, 300)
      if (len(raw) >= 12) then
        statuses = statuses//raw(10:12)//' '
      else
        statuses = statuses//'--- '
      end if
    end do
    call close_raw(fd)
    call check('keep-alive', statuses == '200 200 200 ', statuses)
    fd = connect_raw(server%port)
    call send_raw(fd, 'basura'//CRLF//CRLF)
    call shutdown_write(fd)
    raw = read_all(fd, 2000)
    call close_raw(fd)
    reply = request(server%port, 'GET', '/')
    call check('sobrevive a basura', reply%status == 200)

    reply = request(server%port, 'GET', '/_tf/assets/tf.css')
    call check('sirve el tema', reply%status == 200 .and. header_of(reply, 'Content-Type') == 'text/css; charset=utf-8' &
               .and. contains_text(reply%body, '@font-face'))
    reply = request(server%port, 'GET', '/_tf/assets/fraunces.woff2')
    call check('sirve las fuentes del binario', reply%status == 200 .and. header_of(reply, 'Content-Type') == &
               'font/woff2' .and. index(reply%body, 'wOF2') == 1)
    reply = request(server%port, 'GET', '/_tf/assets/..%2F..%2Ffpm.toml')
    call check('los assets no salen de su directorio', reply%status == 404)
    reply = request(server%port, 'GET', '/_tf/api')
    call check('la documentacion de la API exige permiso', reply%status == 401)
    reply = request(server%port, 'GET', '/entrar')
    call check('las paginas usan el tema propio, sin Google Fonts', contains_text(reply%body, '/_tf/assets/tf.css') &
               .and. .not. contains_text(reply%body, 'googleapis'))

    call server%stop(code)
    call check('SIGTERM termina con 0', code == 0, server%output)
    call check('todos los logs son JSON', json_lines(server%output, 'message') > 10)
    call check('los logs omiten la query', .not. contains_text(server%output, 'secreto'))
    call check('las sondas no ensucian los logs', .not. contains_text(server%output, '/health/'))
  end subroutine test_requests

  ! ---- Apagado ----

  subroutine test_drain()
    type(server_t) :: server
    character(len=:), allocatable :: answer
    integer :: idle, pending, probe
    integer(int64) :: started
    logical :: done

    server = start_server(binary)
    idle = connect_raw(server%port)
    pending = connect_raw(server%port)
    call send_raw(pending, 'POST / HTTP/1.1'//CRLF//'Host: x'//CRLF//FORM//CRLF//'Content-Length: 8'//CRLF//CRLF//'name')
    call sleep_ms(300)
    call signal_process(server%pid, SIGNAL_TERM)
    call sleep_ms(500)
    probe = connect_raw(server%port)
    call check('al apagar rechaza conexiones nuevas', probe < 0)
    call close_raw(probe)
    call send_raw(pending, '=Ana')
    answer = read_all(pending, 5000)
    call close_raw(pending)
    call check('al apagar termina lo que estaba en curso', contains_text(answer, 'Hola, Ana'), answer)
    call check('y pide cerrar la conexion', contains_text(to_lower(answer), 'connection: close'))
    started = now_ms()
    done = server%wait(10000)
    call check('sale sin esperar a conexiones ociosas', done .and. server%exit_code == 0 .and. &
               now_ms() - started < 3000)
    call close_raw(idle)
  end subroutine test_drain

  subroutine test_grace()
    type(server_t) :: server
    integer :: pending, code
    integer(int64) :: elapsed

    server = start_server(binary, 'SHUTDOWN_GRACE_S=1')
    pending = connect_raw(server%port)
    call send_raw(pending, 'POST / HTTP/1.1'//CRLF//'Host: x'//CRLF//'Content-Length: 8'//CRLF//CRLF//'name')
    call sleep_ms(300)
    call server%stop(code, elapsed)
    call check('respeta el plazo de gracia', code == 0 .and. elapsed > 800 .and. elapsed < 4000 .and. &
               contains_text(server%output, 'grace period expired'), server%output)
    call close_raw(pending)
  end subroutine test_grace

  ! ---- Prefork ----

  subroutine test_workers()
    type(server_t) :: single, server, orphaned
    character(len=:), allocatable :: first, current, children
    integer :: only, stopped, killed, i, code
    logical :: all_answered, replaced, done
    integer(int64) :: deadline

    ! Un worker detenido con SIGSTOP equivale a uno ocupado en un handler lento.
    single = start_server(binary, 'WORKERS=1'//NL//'JOB_WORKERS=0')
    if (wait_children(single%pid, 1, 5000)) then
      only = word_at(children_of(single%pid), 1)
      call signal_process(only, SIGNAL_STOP)
      call check('con un worker, uno bloqueado detiene el servicio', .not. answers(single%port, 1000))
      call signal_process(only, SIGNAL_CONT)
    else
      call check('con un worker, uno bloqueado detiene el servicio', .false., 'no aparecio el worker')
    end if
    call single%stop()

    server = start_server(binary, 'WORKERS=3'//NL//'JOB_WORKERS=0')
    call check('lanza los workers pedidos', wait_children(server%pid, 3, 5000), children_of(server%pid))
    first = children_of(server%pid)
    stopped = word_at(first, 1)
    killed = word_at(first, 2)
    call signal_process(stopped, SIGNAL_STOP)
    all_answered = .true.
    do i = 1, 20
      if (.not. answers(server%port, 2000)) all_answered = .false.
    end do
    call check('un worker bloqueado no detiene a los demás', all_answered)
    call signal_process(stopped, SIGNAL_CONT)

    call signal_process(killed, SIGNAL_KILL)
    deadline = now_ms() + 5000
    do
      current = children_of(server%pid)
      replaced = word_count(current) == 3 .and. index(current, ' '//to_text(killed)//' ') == 0
      if (replaced .or. now_ms() > deadline) exit
      call sleep_ms(50)
    end do
    call check('reemplaza al worker que muere', replaced, current)
    call check('y sigue atendiendo', answers(server%port, 2000))

    current = children_of(server%pid)
    call server%stop(code)
    call check('SIGTERM apaga al maestro y a los workers', code == 0 .and. none_alive(current), server%output)
    call check('los logs dicen qué proceso escribe', json_lines(server%output, 'pid') > 0)
    call check('informa la muerte del worker', contains_text(server%output, '"worker '//to_text(killed)//' exited'), &
               server%output)

    orphaned = start_server(binary, 'WORKERS=2'//NL//'JOB_WORKERS=0')
    done = wait_children(orphaned%pid, 2, 5000)
    children = children_of(orphaned%pid)
    call signal_process(orphaned%pid, SIGNAL_KILL)
    done = orphaned%wait(5000)
    deadline = now_ms() + 5000
    do while (.not. none_alive(children) .and. now_ms() < deadline)
      call sleep_ms(50)
    end do
    call check('si el maestro muere, los workers también', none_alive(children))
  end subroutine test_workers

  ! ---- CORS ----

  subroutine test_cors()
    character(len=*), parameter :: FRONT = 'http://localhost:5173'
    type(server_t) :: server, bad
    type(reply_t) :: reply

    server = start_server(binary, 'CORS_ORIGINS='//FRONT)
    reply = request(server%port, 'OPTIONS', '/api/hello/Ana', headers='Origin: '//FRONT//NL// &
                    'Access-Control-Request-Method: GET'//NL//'Access-Control-Request-Headers: content-type')
    call check('preflight CORS', reply%status == 204 .and. header_of(reply, 'Access-Control-Allow-Origin') == FRONT &
               .and. header_of(reply, 'Access-Control-Allow-Methods') == 'GET, HEAD, OPTIONS')
    reply = request(server%port, 'GET', '/api/hello/Ana', headers='Origin: '//FRONT)
    call check('GET con CORS', header_of(reply, 'Access-Control-Allow-Origin') == FRONT .and. &
               header_of(reply, 'Access-Control-Expose-Headers') == 'X-Request-Id')
    reply = request(server%port, 'GET', '/api/hello/Ana', headers='Origin: https://evil.example')
    call check('origen ajeno sin permiso', reply%status == 200 .and. &
               .not. reply%headers%has('access-control-allow-origin'))
    call server%stop()
    bad = run_once(binary, 'CORS_ORIGINS=*'//NL//'CORS_CREDENTIALS=true')
    call check('comodin con credenciales no arranca', bad%exit_code == 1 .and. contains_text(bad%output, 'CORS_ORIGINS'), &
               bad%output)
  end subroutine test_cors

  ! ---- Base de datos ----

  subroutine test_database()
    character(len=*), parameter :: DEAD = 'postgresql://nadie@127.0.0.1:1/nada'
    type(server_t) :: refused, down, up
    type(reply_t) :: reply
    integer(int64) :: started

    refused = run_once(binary, 'DATABASE_URL='//DEAD)
    call check('sin base no arranca: no puede aplicar las migraciones', refused%exit_code == 1 .and. &
               contains_text(refused%output, 'db.unavailable'), refused%output)
    down = start_server(binary, 'DATABASE_URL='//DEAD//NL//'DATABASE_MIGRATE=false')
    reply = request(down%port, 'GET', '/health/live')
    call check('sin base, live sigue en 200', reply%status == 200)
    started = now_ms()
    reply = request(down%port, 'GET', '/health/ready')
    call check('sin base, ready responde 503 a tiempo', reply%status == 503 .and. now_ms() - started < 3000, reply%body)
    call down%stop()
    call check('las pruebas necesitan DATABASE_URL', len(database_url) > 0)
    if (len(database_url) == 0) return
    up = start_server(binary)
    reply = request(up%port, 'GET', '/health/ready')
    call check('con base, ready responde 200', reply%status == 200)
    reply = request(up%port, 'POST', '/api/users', '{"email":"x@example.com","password":"una contraseña larga"}', &
                    JSON_TYPE)
    call check('sin ALLOW_SIGNUP no hay registro abierto', reply%status == 404)
    call up%stop()
  end subroutine test_database

  subroutine write_file(path, text)
    character(len=*), intent(in) :: path, text
    integer :: unit
    open (newunit=unit, file=path, access='stream', form='unformatted', status='replace')
    write (unit) text
    close (unit)
  end subroutine write_file

  subroutine test_migrations()
    type(server_t) :: first, second, bad, skipped
    type(reply_t) :: reply_a, reply_b
    character(len=:), allocatable :: url, directory, env
    integer :: status

    if (len(database_url) == 0) then
      call check('las migraciones necesitan DATABASE_URL', .false.)
      return
    end if
    url = isolated_database('tf_e2e_migraciones')
    directory = '/tmp/tf-e2e-migraciones-'//to_text(int(now_ms()))
    status = mkdir(directory//c_null_char, int(o'700', c_int))
    ! La pausa asegura que las dos réplicas migren a la vez: sin el lock, una chocaría.
    call write_file(directory//'/0001_saludos.sql', 'select pg_sleep(1);'//NL// &
                    'create table saludos (nombre text primary key, veces int not null default 0);'//NL)
    env = 'DATABASE_URL='//url//NL//'MIGRATIONS_DIR='//directory
    first = launch_server(binary, env)
    second = launch_server(binary, env)
    call wait_listening(first)
    call wait_listening(second)
    reply_a = request(first%port, 'GET', '/health/ready')
    reply_b = request(second%port, 'GET', '/health/ready')
    call check('dos replicas arrancan con las mismas migraciones', reply_a%status == 200 .and. reply_b%status == 200)
    call first%stop()
    call second%stop()
    call check('el advisory lock aplica la migracion una sola vez', &
               count_text(first%output//second%output, 'applied migration 0001_saludos.sql') == 1, &
               first%output//second%output)

    call write_file(directory//'/0002_rota.sql', 'create table a_medias (id int);'//NL//'esto no es sql;'//NL)
    bad = run_once(binary, env)
    call check('una migracion rota impide arrancar', bad%exit_code == 1 .and. &
               contains_text(bad%output, 'migrations.failed') .and. contains_text(bad%output, '0002_rota.sql'), bad%output)
    skipped = start_server(binary, env//NL//'DATABASE_MIGRATE=false')
    reply_a = request(skipped%port, 'GET', '/health/live')
    call check('DATABASE_MIGRATE=false no las aplica', reply_a%status == 200)
    call skipped%stop()
  end subroutine test_migrations

  ! ---- Cuentas, sesiones y OIDC ----

  subroutine test_auth()
    character(len=*), parameter :: ACCOUNT = '{"email": "ana@example.com", "password": "una contraseña larga de verdad"}'
    type(server_t) :: provider, server, proxied
    type(reply_t) :: reply
    character(len=:), allocatable :: issuer, cookie, csrf, location, callback, header
    integer :: ana, i

    if (len(database_url) == 0) then
      call check('las sesiones necesitan DATABASE_URL', .false.)
      return
    end if
    provider = start_server(fake_binary, 'WORKERS=1'//NL//'FAKE_CLIENT_ID=hola'//NL// &
                            'FAKE_CLIENT_SECRET=secreto-de-prueba')
    issuer = 'http://127.0.0.1:'//to_text(provider%port)
    server = start_server(binary, 'DATABASE_URL='//isolated_database('tf_e2e_auth')//NL//'OIDC_PROVIDERS=fake'//NL// &
                          'OIDC_FAKE_ISSUER='//issuer//NL//'OIDC_FAKE_CLIENT_ID=hola'//NL// &
                          'OIDC_FAKE_CLIENT_SECRET=secreto-de-prueba'//NL//'PUBLIC_URL=http://127.0.0.1:{port}'//NL// &
                          'ALLOW_SIGNUP=true')

    reply = request(server%port, 'POST', '/api/users', ACCOUNT, JSON_TYPE)
    call check('registro', reply%status == 201, reply%body)
    ana = json_int(reply%body, '/id')
    reply = request(server%port, 'POST', '/api/users', ACCOUNT, JSON_TYPE)
    call check('email repetido es 409', reply%status == 409)
    reply = request(server%port, 'POST', '/api/users', '{"email": "beto@example.com", "password": "corta"}', JSON_TYPE)
    call check('contrasena corta es 422', reply%status == 422)

    reply = request(server%port, 'POST', '/api/session', &
                    '{"email": "ana@example.com", "password": "otra contraseña cualquiera"}', JSON_TYPE)
    call check('login fallido es 401', reply%status == 401)
    reply = request(server%port, 'POST', '/api/session', ACCOUNT, JSON_TYPE)
    cookie = session_cookie(reply)
    call check('login con cookie de sesion', reply%status == 204 .and. len(cookie) > 0)
    header = set_cookie_header(reply)
    call check('cookie HttpOnly, Secure y SameSite=Lax', contains_text(header, 'HttpOnly') .and. &
               contains_text(header, 'Secure') .and. contains_text(header, 'SameSite=Lax'))
    reply = request(server%port, 'GET', '/api/me')
    call check('sin sesion /api/me es 401', reply%status == 401)
    reply = request(server%port, 'GET', '/api/me', headers='Cookie: '//cookie)
    csrf = json_text(reply%body, '/csrf')
    call check('con sesion /api/me responde', reply%status == 200 .and. json_int(reply%body, '/id') == ana .and. &
               len(csrf) == 43, reply%body)
    reply = request(server%port, 'DELETE', '/api/session', headers='Cookie: '//cookie)
    call check('logout sin token CSRF es 403', reply%status == 403)
    reply = request(server%port, 'DELETE', '/api/session', headers='Cookie: '//cookie//NL//'X-CSRF-Token: '//csrf// &
                    NL//'Origin: https://evil.example')
    call check('logout desde otro sitio es 403', reply%status == 403)
    reply = request(server%port, 'DELETE', '/api/session', headers='Cookie: '//cookie//NL//'X-CSRF-Token: '//csrf)
    call check('logout con token CSRF', reply%status == 204)
    reply = request(server%port, 'GET', '/api/me', headers='Cookie: '//cookie)
    call check('la sesion cerrada ya no vale', reply%status == 401)

    call oidc_login(server, provider, '/panel', '', location, callback)
    call check('OIDC redirige al proveedor con PKCE S256', index(location, issuer//'/authorize') == 1 .and. &
               contains_text(location, 'code_challenge_method=S256') .and. contains_text(location, '&state='), location)
    reply = request(server%port, 'GET', callback)
    cookie = session_cookie(reply)
    call check('el retorno abre la sesion y vuelve a return_to', reply%status == 303 .and. &
               header_of(reply, 'Location') == '/panel' .and. len(cookie) > 0, reply%body)
    reply = request(server%port, 'GET', '/api/me', headers='Cookie: '//cookie)
    call check('la identidad se vinculo a la cuenta por email verificado', reply%status == 200 .and. &
               json_int(reply%body, '/id') == ana, reply%body)
    reply = request(server%port, 'GET', callback)
    call check('repetir el retorno no vale (state de un solo uso)', reply%status == 400)
    reply = request(server%port, 'GET', replace_once(callback, 'state=', 'state=x'))
    call check('state falsificado', reply%status == 400)

    call oidc_login(server, provider, '/panel', '&test_nonce=otro-nonce', location, callback)
    reply = request(server%port, 'GET', callback)
    call check('nonce distinto se rechaza', reply%status == 401)
    call oidc_login(server, provider, 'https://evil.example/robar', '', location, callback)
    reply = request(server%port, 'GET', callback)
    call check('return_to a otro sitio vuelve al inicio', header_of(reply, 'Location') == '/')
    call oidc_login(server, provider, '/panel', '&test_email=nadie%40example.com', location, callback)
    reply = request(server%port, 'GET', callback)
    call check('sin cuenta y sin OIDC_SIGNUP es 403', reply%status == 403)
    reply = request(server%port, 'GET', '/auth/oidc/otro/login')
    call check('proveedor desconocido es 404', reply%status == 404)

    call test_login_pages(server, ana)
    reply = request(server%port, 'GET', '/admin')
    call check('con base de datos el panel existe y exige sesion', reply%status == 401)
    reply = request(server%port, 'POST', '/oauth/token', 'grant_type=client_credentials', &
                    FORM//NL//'Authorization: Basic dGZjX25hZGllOnNlY3JldG8=')
    call check('token de cliente inexistente: 401 invalid_client', reply%status == 401 .and. &
               json_text(reply%body, '/error') == 'invalid_client' .and. header_of(reply, 'Cache-Control') == 'no-store', &
               reply%body)
    reply = request(server%port, 'GET', '/api/me', headers='Authorization: Bearer inventado')
    call check('Bearer invalido: 401 con WWW-Authenticate', reply%status == 401 .and. &
               contains_text(header_of(reply, 'WWW-Authenticate'), 'invalid_token'))
    call server%stop()
    call provider%stop()

    proxied = start_server(binary, 'DATABASE_URL='//isolated_database('tf_e2e_proxy')//NL//'FORWARDED_IP_HEADER=X-Real-IP')
    do i = 1, 20
      reply = request(proxied%port, 'POST', '/api/session', '{"email": "intento'//to_text(i)// &
                      '@example.com", "password": "una contraseña larga de verdad"}', &
                      JSON_TYPE//NL//'X-Real-IP: 198.51.100.9')
    end do
    reply = request(proxied%port, 'POST', '/api/session', &
                    '{"email": "otro@example.com", "password": "una contraseña larga de verdad"}', &
                    JSON_TYPE//NL//'X-Real-IP: 198.51.100.9')
    call check('20 fallos desde una IP la bloquean (X-Real-IP)', reply%status == 429)
    reply = request(proxied%port, 'POST', '/api/session', &
                    '{"email": "otro@example.com", "password": "una contraseña larga de verdad"}', &
                    JSON_TYPE//NL//'X-Real-IP: 198.51.100.10')
    call check('otra IP sigue pudiendo intentar', reply%status == 401)
    call proxied%stop()
  end subroutine test_auth

  !> Inicia un login OIDC, simula que el usuario acepta en el proveedor y devuelve la ruta de retorno.
  subroutine oidc_login(server, provider, return_to, knobs, location, callback)
    type(server_t), intent(in) :: server, provider
    character(len=*), intent(in) :: return_to, knobs
    character(len=:), allocatable, intent(out) :: location, callback
    type(reply_t) :: reply
    character(len=:), allocatable :: query, consent, app_url

    reply = request(server%port, 'GET', '/auth/oidc/fake/login?return_to='//percent_encode(return_to))
    location = header_of(reply, 'Location')
    callback = ''
    if (index(location, '?') == 0) return
    query = location(index(location, '?'):)
    reply = request(provider%port, 'GET', '/authorize'//query//knobs)
    consent = json_text(reply%body, '/location')
    app_url = 'http://127.0.0.1:'//to_text(server%port)
    if (index(consent, app_url) == 1) callback = consent(len(app_url) + 1:)
  end subroutine oidc_login

  subroutine test_login_pages(server, ana)
    type(server_t), intent(in) :: server
    integer, intent(in) :: ana
    character(len=*), parameter :: PASSWORD = 'una contraseña larga de verdad', NEW = 'otra contraseña también larga'
    type(reply_t) :: reply
    character(len=:), allocatable :: cookie, renewed, csrf, change

    reply = request(server%port, 'GET', '/entrar')
    call check('pagina de login', reply%status == 200 .and. contains_text(reply%body, 'type="password"') .and. &
               contains_text(reply%body, '<form'))
    reply = request(server%port, 'GET', '/panel')
    call check('el panel sin sesion manda al login', reply%status == 303 .and. header_of(reply, 'Location') == '/entrar')
    reply = request(server%port, 'POST', '/entrar', 'email=ana%40example.com&password=equivocada+pero+larga', FORM)
    call check('login HTML fallido muestra el error', reply%status == 401 .and. contains_text(reply%body, 'role="alert"') &
               .and. contains_text(reply%body, 'value="ana@example.com"'), reply%body)
    reply = request(server%port, 'POST', '/entrar', 'email=%3Cscript%3E%40x.com&password=x', FORM)
    call check('el email devuelto va escapado', .not. contains_text(reply%body, '<script>') .and. &
               contains_text(reply%body, '&lt;script&gt;'))
    reply = request(server%port, 'POST', '/entrar', 'email=ana%40example.com&password='//percent_encode(PASSWORD), FORM)
    cookie = session_cookie(reply)
    call check('login HTML abre la sesion y va al panel', reply%status == 303 .and. &
               header_of(reply, 'Location') == '/panel' .and. len(cookie) > 0)
    reply = request(server%port, 'GET', '/panel', headers='Cookie: '//cookie)
    csrf = csrf_in(reply%body)
    call check('el panel muestra la cuenta y trae el token CSRF', reply%status == 200 .and. &
               contains_text(reply%body, 'ana@example.com') .and. len(csrf) == 43)
    call check('el panel no muestra el formulario de clave', .not. contains_text(reply%body, 'name="nueva"') .and. &
               contains_text(reply%body, 'href="/panel/clave"'))
    reply = request(server%port, 'GET', '/entrar', headers='Cookie: '//cookie)
    call check('con sesion, /entrar va al panel', reply%status == 303 .and. header_of(reply, 'Location') == '/panel')
    reply = request(server%port, 'GET', '/panel/clave', headers='Cookie: '//cookie)
    call check('el formulario de clave tiene su pagina', reply%status == 200 .and. &
               contains_text(reply%body, 'name="nueva"') .and. csrf_in(reply%body) == csrf)
    reply = request(server%port, 'GET', '/panel/clave')
    call check('y sin sesion pide entrar', reply%status == 303)

    change = 'actual='//percent_encode(PASSWORD)//'&nueva='//percent_encode(NEW)//'&repetida='
    reply = request(server%port, 'POST', '/panel/clave', change//percent_encode(NEW), FORM//NL//'Cookie: '//cookie)
    call check('cambiar la clave sin token CSRF es 403', reply%status == 403)
    reply = request(server%port, 'POST', '/panel/clave', change//'distinta+pero+larga&_csrf='//csrf, &
                    FORM//NL//'Cookie: '//cookie)
    call check('las nuevas deben coincidir', reply%status == 422)
    reply = request(server%port, 'POST', '/panel/clave', change//percent_encode(NEW)//'&_csrf='//csrf, &
                    FORM//NL//'Cookie: '//cookie)
    renewed = session_cookie(reply)
    call check('cambia la clave y renueva la sesion', reply%status == 303 .and. len(renewed) > 0 .and. &
               renewed /= cookie .and. header_of(reply, 'Location') == '/panel?clave=cambiada')
    reply = request(server%port, 'GET', '/panel?clave=cambiada', headers='Cookie: '//renewed)
    call check('el panel confirma el cambio', reply%status == 200 .and. contains_text(reply%body, 'Contraseña cambiada'))
    reply = request(server%port, 'GET', '/panel', headers='Cookie: '//cookie)
    call check('la sesion anterior quedo cerrada', reply%status == 303)
    reply = request(server%port, 'POST', '/entrar', 'email=ana%40example.com&password='//percent_encode(PASSWORD), FORM)
    call check('la clave vieja ya no entra', reply%status == 401)

    reply = request(server%port, 'GET', '/panel', headers='Cookie: '//renewed)
    csrf = csrf_in(reply%body)
    reply = request(server%port, 'POST', '/salir', '', FORM//NL//'Cookie: '//renewed)
    call check('salir sin token CSRF es 403', reply%status == 403)
    reply = request(server%port, 'POST', '/salir', '_csrf='//csrf, FORM//NL//'Cookie: '//renewed)
    call check('salir cierra la sesion y vuelve al login', reply%status == 303 .and. &
               header_of(reply, 'Location') == '/entrar')
    reply = request(server%port, 'GET', '/panel', headers='Cookie: '//renewed)
    call check('tras salir el panel pide entrar', reply%status == 303)
    if (ana < 0) call check('la cuenta existe', .false.)
  end subroutine test_login_pages

  ! ---- Arranque ----

  subroutine test_startup_errors()
    type(server_t) :: bad, server, busy

    bad = run_once(binary, 'PORT=abc')
    call check('config invalida no arranca', bad%exit_code == 1 .and. contains_text(bad%output, 'PORT'), bad%output)
    bad = run_once(binary, 'WORKERS=0')
    call check('sin workers no arranca', bad%exit_code == 1 .and. contains_text(bad%output, 'WORKERS'), bad%output)
    server = start_server(binary)
    busy = run_once(binary, 'PORT='//to_text(server%port))
    call check('puerto ocupado no arranca', busy%exit_code == 1 .and. contains_text(busy%output, 'server.start'), &
               busy%output)
    call server%stop()
  end subroutine test_startup_errors

  pure function replace_once(text, old, new) result(changed)
    character(len=*), intent(in) :: text, old, new
    character(len=:), allocatable :: changed
    integer :: at
    at = index(text, old)
    if (at == 0) then
      changed = text
    else
      changed = text(:at - 1)//new//text(at + len(old):)
    end if
  end function replace_once

end program e2e
