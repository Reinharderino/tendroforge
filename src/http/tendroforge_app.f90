!> Aplicación: rutas y middleware. No conoce sockets, así que se prueba sin red.
module tendroforge_app
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_error, only: error_t
  use tendroforge_http, only: request_t, response_t
  use tendroforge_json, only: json_parse, json_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: string_t
  use tendroforge_url, only: parse_form, percent_decode
  implicit none
  private
  public :: app_t, next_t, handler_i, middleware_i, route_info_t, AUTHENTICATED, job_t, job_handler_i, MAX_JOB_KIND

  !> Como `permission=`: basta con haber iniciado sesión.
  character(len=*), parameter :: AUTHENTICATED = '*'

  !> Respuesta a `OPTIONS *`: los métodos que el framework sabe enrutar.
  character(len=*), parameter :: ALL_METHODS = 'GET, HEAD, POST, PUT, PATCH, DELETE, OPTIONS'

  !> Lo que se sabe de una ruta para documentarla; ver routes_info.
  type :: route_info_t
    character(len=:), allocatable :: method, pattern
    character(len=:), allocatable :: permission  !< '' pública, AUTHENTICATED o el nombre de un permiso
    character(len=:), allocatable :: summary, request_example, response_example  !< '' si no se declararon
  end type route_info_t

  type :: route_t
    type(route_info_t) :: info
    type(string_t), allocatable :: segments(:)
    procedure(handler_i), pointer, nopass :: handler => null()
  end type route_t

  !> Un trabajo en segundo plano tal como lo recibe su handler.
  type :: job_t
    integer(int64) :: id = 0
    character(len=:), allocatable :: kind
    character(len=:), allocatable :: payload   !< JSON
    integer :: attempts = 0                    !< con este intento incluido
    integer :: max_attempts = 0
  end type job_t

  integer, parameter :: MAX_JOB_KIND = 100

  !> Largo fijo a propósito: un componente allocatable en un arreglo de tipos pierde memoria en gfortran 13 y 14.
  type :: job_entry_t
    character(len=MAX_JOB_KIND) :: kind = ''
    procedure(job_handler_i), pointer, nopass :: run => null()
  end type job_entry_t

  type :: schedule_entry_t
    character(len=MAX_JOB_KIND) :: kind = ''
    integer :: interval_s = 0
  end type schedule_entry_t

  type :: middleware_t
    procedure(middleware_i), pointer, nopass :: run => null()
  end type middleware_t

  type :: app_t
    private
    type(route_t), allocatable :: routes(:)
    type(middleware_t), allocatable :: middleware(:)
    type(job_entry_t), allocatable :: job_entries(:)
    type(schedule_entry_t), allocatable :: schedule_entries(:)
  contains
    procedure :: get => app_get
    procedure :: post => app_post
    procedure :: put => app_put
    procedure :: patch => app_patch
    procedure :: delete => app_delete
    procedure :: use => app_use
    procedure :: job => app_job
    procedure :: every => app_every
    procedure :: run_job
    procedure :: job_count
    procedure :: schedule_count
    procedure :: schedule_kind
    procedure :: schedule_interval
    procedure :: handle
    procedure :: declared_permissions
    procedure :: routes_info
    procedure, private :: add_route
    procedure, private :: dispatch
  end type app_t

  type :: next_t
    private
    class(app_t), pointer :: app => null()
    integer :: position = 0
  contains
    procedure :: run => run_next
  end type next_t

  abstract interface
    !> Lo que corre un worker de trabajos. Si `error` vuelve asignado el intento falla y se reintenta con espera.
    subroutine job_handler_i(job, error)
      import :: job_t, error_t
      type(job_t), intent(in) :: job
      type(error_t), allocatable, intent(out) :: error
    end subroutine job_handler_i

    subroutine handler_i(request, response)
      import :: request_t, response_t
      type(request_t), intent(in) :: request
      type(response_t), intent(inout) :: response
    end subroutine handler_i

    !> Llama a `next%run` para continuar, o responde y retorna para cortar la cadena.
    recursive subroutine middleware_i(request, response, next)
      import :: request_t, response_t, next_t
      type(request_t), intent(inout) :: request
      type(response_t), intent(inout) :: response
      class(next_t), intent(in) :: next
    end subroutine middleware_i
  end interface

contains

  subroutine app_get(self, pattern, handler, permission, summary, request_example, response_example)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: pattern
    procedure(handler_i) :: handler
    character(len=*), intent(in), optional :: permission, summary, request_example, response_example
    call self%add_route('GET', pattern, handler, permission, summary, request_example, response_example)
  end subroutine app_get

  subroutine app_post(self, pattern, handler, permission, summary, request_example, response_example)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: pattern
    procedure(handler_i) :: handler
    character(len=*), intent(in), optional :: permission, summary, request_example, response_example
    call self%add_route('POST', pattern, handler, permission, summary, request_example, response_example)
  end subroutine app_post

  subroutine app_put(self, pattern, handler, permission, summary, request_example, response_example)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: pattern
    procedure(handler_i) :: handler
    character(len=*), intent(in), optional :: permission, summary, request_example, response_example
    call self%add_route('PUT', pattern, handler, permission, summary, request_example, response_example)
  end subroutine app_put

  subroutine app_patch(self, pattern, handler, permission, summary, request_example, response_example)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: pattern
    procedure(handler_i) :: handler
    character(len=*), intent(in), optional :: permission, summary, request_example, response_example
    call self%add_route('PATCH', pattern, handler, permission, summary, request_example, response_example)
  end subroutine app_patch

  subroutine app_delete(self, pattern, handler, permission, summary, request_example, response_example)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: pattern
    procedure(handler_i) :: handler
    character(len=*), intent(in), optional :: permission, summary, request_example, response_example
    call self%add_route('DELETE', pattern, handler, permission, summary, request_example, response_example)
  end subroutine app_delete

  !> El primero registrado es el más externo.
  subroutine app_use(self, middleware)
    class(app_t), intent(inout) :: self
    procedure(middleware_i) :: middleware
    type(middleware_t) :: entry

    entry%run => middleware
    if (.not. allocated(self%middleware)) allocate (self%middleware(0))
    self%middleware = [self%middleware, entry]
  end subroutine app_use

  !> Registra quién ejecuta los trabajos de tipo `kind` (por ejemplo, 'correo.enviar'). Un tipo tiene un solo handler.
  !> Los registra `register_x(app)`, en el maestro, antes del fork: los workers de trabajos ya lo traen.
  subroutine app_job(self, kind, handler)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: kind
    procedure(job_handler_i) :: handler
    type(job_entry_t) :: entry
    integer :: i

    call check_job_kind(kind)
    if (.not. allocated(self%job_entries)) allocate (self%job_entries(0))
    do i = 1, size(self%job_entries)
      if (trim(self%job_entries(i)%kind) == kind) error stop 'tendroforge: dos handlers para el trabajo '//kind
    end do
    entry%kind = kind
    entry%run => handler
    self%job_entries = [self%job_entries, entry]
  end subroutine app_job

  !> Encola un trabajo de tipo `kind` cada `interval_s` segundos mientras haya un worker de trabajos. No encola si ya hay
  !> uno pendiente o en curso, ni si se creó otro del mismo tipo dentro del intervalo: varias réplicas no lo duplican.
  subroutine app_every(self, kind, interval_s)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: kind
    integer, intent(in) :: interval_s
    type(schedule_entry_t) :: entry

    call check_job_kind(kind)
    if (interval_s < 1) error stop 'tendroforge: el intervalo de '//kind//' debe ser de al menos un segundo'
    if (.not. allocated(self%schedule_entries)) allocate (self%schedule_entries(0))
    entry%kind = kind
    entry%interval_s = interval_s
    self%schedule_entries = [self%schedule_entries, entry]
  end subroutine app_every

  subroutine check_job_kind(kind)
    character(len=*), intent(in) :: kind
    if (len(kind) < 1 .or. len(kind) > MAX_JOB_KIND) error stop 'tendroforge: el tipo de un trabajo mide entre 1 y 100 caracteres'
  end subroutine check_job_kind

  !> Ejecuta el handler del tipo de `job`. `found` es falso si nadie lo registró (la app cambió, por ejemplo).
  subroutine run_job(self, job, error, found)
    class(app_t), intent(in) :: self
    type(job_t), intent(in) :: job
    type(error_t), allocatable, intent(out) :: error
    logical, intent(out) :: found
    integer :: i

    found = .false.
    if (.not. allocated(self%job_entries)) return
    do i = 1, size(self%job_entries)
      if (trim(self%job_entries(i)%kind) /= job%kind) cycle
      found = .true.
      call self%job_entries(i)%run(job, error)
      return
    end do
  end subroutine run_job

  pure integer function job_count(self)
    class(app_t), intent(in) :: self
    job_count = 0
    if (allocated(self%job_entries)) job_count = size(self%job_entries)
  end function job_count

  pure integer function schedule_count(self)
    class(app_t), intent(in) :: self
    schedule_count = 0
    if (allocated(self%schedule_entries)) schedule_count = size(self%schedule_entries)
  end function schedule_count

  function schedule_kind(self, i) result(kind)
    class(app_t), intent(in) :: self
    integer, intent(in) :: i
    character(len=:), allocatable :: kind
    kind = trim(self%schedule_entries(i)%kind)
  end function schedule_kind

  integer function schedule_interval(self, i)
    class(app_t), intent(in) :: self
    integer, intent(in) :: i
    schedule_interval = self%schedule_entries(i)%interval_s
  end function schedule_interval

  !> summary y los ejemplos solo alimentan la documentación (/_tf/api). Un ejemplo es JSON y se valida aquí.
  subroutine add_route(self, method, pattern, handler, permission, summary, request_example, response_example)
    class(app_t), intent(inout) :: self
    character(len=*), intent(in) :: method, pattern
    procedure(handler_i) :: handler
    character(len=*), intent(in), optional :: permission, summary, request_example, response_example
    type(route_t), allocatable :: grown(:)
    type(route_t) :: route
    integer :: i

    ! Errores de programación: se detienen al arrancar, no en la primera petición.
    if (index(pattern, '/') /= 1) error stop 'tendroforge: la ruta debe empezar con "/"'
    route%info%method = method
    route%info%pattern = pattern
    route%segments = split_path(pattern)
    route%handler => handler
    route%info%permission = ''
    if (present(permission)) then
      if (len(permission) == 0 .or. index(permission, ' ') > 0) error stop 'tendroforge: permiso de ruta inválido'
      route%info%permission = permission
    end if
    route%info%summary = optional_text(summary)
    route%info%request_example = json_example(request_example)
    route%info%response_example = json_example(response_example)

    if (.not. allocated(self%routes)) allocate (self%routes(0))
    do i = 1, size(self%routes)
      if (self%routes(i)%info%method == method .and. same_shape(self%routes(i)%segments, route%segments)) then
        error stop 'tendroforge: dos rutas atienden el mismo metodo y camino'
      end if
    end do
    allocate (grown(size(self%routes) + 1))
    do i = 1, size(self%routes)
      grown(i) = self%routes(i)
    end do
    grown(size(grown)) = route
    call move_alloc(grown, self%routes)
  end subroutine add_route

  !> Permisos que declaran las rutas, sin repetir, separados por espacios (sin AUTHENTICATED).
  function declared_permissions(self) result(names)
    class(app_t), intent(in) :: self
    character(len=:), allocatable :: names
    integer :: i

    names = ' '
    if (.not. allocated(self%routes)) return
    do i = 1, size(self%routes)
      associate (permission => self%routes(i)%info%permission)
        if (len(permission) == 0 .or. permission == AUTHENTICATED) cycle
        if (index(names, ' '//permission//' ') == 0) names = names//permission//' '
      end associate
    end do
  end function declared_permissions

  !> Las rutas en orden de registro, para documentarlas.
  function routes_info(self) result(routes)
    class(app_t), intent(in) :: self
    type(route_info_t), allocatable :: routes(:)
    integer :: i

    allocate (routes(0))
    if (.not. allocated(self%routes)) return
    deallocate (routes)
    allocate (routes(size(self%routes)))
    do i = 1, size(self%routes)
      routes(i) = self%routes(i)%info
    end do
  end function routes_info

  pure function optional_text(text) result(value)
    character(len=*), intent(in), optional :: text
    character(len=:), allocatable :: value
    value = ''
    if (present(text)) value = text
  end function optional_text

  !> Un ejemplo que no es JSON es un error de programación: mejor detenerse que documentar algo falso.
  function json_example(text) result(value)
    character(len=*), intent(in), optional :: text
    character(len=:), allocatable :: value
    type(json_t) :: doc
    type(error_t), allocatable :: error

    value = optional_text(text)
    if (len(value) == 0) return
    call json_parse(value, doc, error)
    if (allocated(error)) error stop 'tendroforge: el ejemplo de la ruta no es JSON válido'
  end function json_example

  !> Atiende una petición completa. Siempre deja una respuesta válida.
  subroutine handle(self, request, response)
    class(app_t), target, intent(in) :: self
    type(request_t), intent(inout) :: request
    type(response_t), intent(out) :: response
    type(next_t) :: chain
    logical :: ok

    response%content_type = ''
    response%body = ''
    ! `OPTIONS *` pregunta por el servidor entero (RFC 9110, sección 9.3.7).
    ok = index(request%path, '/') == 1 .or. is_server_options(request)
    if (ok) call parse_form(request%target(len(request%path) + 2:), request%query, ok)
    if (ok) then
      chain%app => self
      call chain%run(request, response)
    else
      call response%problem(400, 'La URL no es válida')
    end if

    call response%add_header('X-Content-Type-Options', 'nosniff')
    if (len(request%id) > 0) call response%add_header('X-Request-Id', request%id)
  end subroutine handle

  recursive subroutine run_next(self, request, response)
    class(next_t), intent(in) :: self
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    type(next_t) :: following
    integer :: total

    total = 0
    if (allocated(self%app%middleware)) total = size(self%app%middleware)
    if (self%position >= total) then
      call self%app%dispatch(request, response)
      return
    end if
    following%app => self%app
    following%position = self%position + 1
    call self%app%middleware(following%position)%run(request, response, following)
  end subroutine run_next

  subroutine dispatch(self, request, response)
    class(app_t), intent(in) :: self
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    type(string_t), allocatable :: raw(:), segments(:)
    character(len=:), allocatable :: method, allowed
    integer :: i, best
    logical :: ok

    if (is_server_options(request)) then
      call reply_options(response, ALL_METHODS)
      return
    end if

    ! Se separa antes de decodificar: un %2F es parte del valor, no un separador.
    raw = split_path(request%path)
    allocate (segments(size(raw)))
    do i = 1, size(raw)
      call percent_decode(raw(i)%text, segments(i)%text, ok)
      if (.not. ok) then
        call response%problem(400, 'La URL no es válida')
        return
      end if
    end do

    method = request%method
    if (method == 'HEAD') method = 'GET'  ! el servidor omite el cuerpo
    best = 0
    allowed = ''
    if (allocated(self%routes)) then
      do i = 1, size(self%routes)
        if (.not. matches(self%routes(i)%segments, segments)) cycle
        if (index(allowed, self%routes(i)%info%method) == 0) then
          if (len(allowed) > 0) allowed = allowed//', '
          allowed = allowed//self%routes(i)%info%method
          if (self%routes(i)%info%method == 'GET') allowed = allowed//', HEAD'
        end if
        if (self%routes(i)%info%method /= method) cycle
        if (best > 0) then
          if (.not. is_more_specific(self%routes(i)%segments, self%routes(best)%segments)) cycle
        end if
        best = i
      end do
    end if

    if (len(allowed) > 0) allowed = allowed//', OPTIONS'

    if (best > 0) then
      request%params = bind_params(self%routes(best)%segments, segments)
      if (.not. is_allowed(self%routes(best)%info%permission, request, response)) return
      call self%routes(best)%handler(request, response)
    else if (len(allowed) > 0 .and. method == 'OPTIONS') then
      call reply_options(response, allowed)
    else if (len(allowed) > 0) then
      call response%add_header('Allow', allowed)
      call response%problem(405, 'Método no permitido para este recurso')
    else
      call response%problem(404, 'El recurso no existe')
    end if
  end subroutine dispatch

  pure logical function is_server_options(request)
    type(request_t), intent(in) :: request
    ! Se compara también el largo: Fortran ignora los espacios finales.
    is_server_options = request%method == 'OPTIONS' .and. len(request%target) == 1
    if (is_server_options) is_server_options = request%target == '*'
  end function is_server_options

  !> Respuesta automática a OPTIONS. Llega después del middleware, que puede añadir cabeceras (CORS).
  subroutine reply_options(response, allowed)
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: allowed
    response%status = 204
    call response%add_header('Allow', allowed)
  end subroutine reply_options

  !> "/a/b" -> [a, b]; "/" -> []; "/a/" -> [a, ''].
  function split_path(path) result(segments)
    character(len=*), intent(in) :: path
    type(string_t), allocatable :: segments(:)
    integer :: i, total, start

    if (len(path) <= 1) then
      allocate (segments(0))
      return
    end if
    total = 0
    do i = 1, len(path)
      if (path(i:i) == '/') total = total + 1
    end do
    allocate (segments(total))
    total = 0
    start = 2
    do i = 2, len(path) + 1
      if (i <= len(path)) then
        if (path(i:i) /= '/') cycle
      end if
      total = total + 1
      segments(total)%text = path(start:i - 1)
      start = i + 1
    end do
  end function split_path

  !> 401 sin sesión, 403 sin el permiso. Sin use_sessions nadie tiene sesión: falla cerrado.
  logical function is_allowed(permission, request, response)
    character(len=*), intent(in) :: permission
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response

    is_allowed = len(permission) == 0
    if (is_allowed) return
    if (request%user_id <= 0 .and. request%client_id <= 0) then
      call response%problem(401, 'Hace falta iniciar sesión')
      return
    end if
    is_allowed = permission == AUTHENTICATED
    if (.not. is_allowed .and. allocated(request%permissions)) then
      is_allowed = index(request%permissions, ' '//permission//' ') > 0
    end if
    if (.not. is_allowed) call response%problem(403, 'No tienes permiso para esto')
  end function is_allowed

  pure logical function is_param(segment)
    type(string_t), intent(in) :: segment
    integer :: length
    length = len(segment%text)
    is_param = .false.
    if (length > 2) is_param = segment%text(1:1) == '{' .and. segment%text(length:length) == '}'
  end function is_param

  pure logical function equal_text(a, b)
    type(string_t), intent(in) :: a, b
    equal_text = len(a%text) == len(b%text)
    if (equal_text) equal_text = a%text == b%text
  end function equal_text

  !> Un parámetro nunca acepta un segmento vacío.
  pure logical function matches(pattern, segments)
    type(string_t), intent(in) :: pattern(:), segments(:)
    integer :: i

    matches = size(pattern) == size(segments)
    if (.not. matches) return
    do i = 1, size(pattern)
      if (is_param(pattern(i))) then
        matches = len(segments(i)%text) > 0
      else
        matches = equal_text(pattern(i), segments(i))
      end if
      if (.not. matches) return
    end do
  end function matches

  !> Entre rutas que coinciden gana la que tiene texto fijo más a la izquierda.
  pure logical function is_more_specific(candidate, current)
    type(string_t), intent(in) :: candidate(:), current(:)
    integer :: i

    is_more_specific = .false.
    do i = 1, size(candidate)
      if (is_param(candidate(i)) .eqv. is_param(current(i))) cycle
      is_more_specific = is_param(current(i))
      return
    end do
  end function is_more_specific

  pure logical function same_shape(a, b)
    type(string_t), intent(in) :: a(:), b(:)
    integer :: i

    same_shape = size(a) == size(b)
    if (.not. same_shape) return
    do i = 1, size(a)
      if (is_param(a(i)) .and. is_param(b(i))) cycle
      same_shape = equal_text(a(i), b(i))
      if (.not. same_shape) return
    end do
  end function same_shape

  function bind_params(pattern, segments) result(params)
    type(string_t), intent(in) :: pattern(:), segments(:)
    type(pair_list_t) :: params
    integer :: i

    do i = 1, size(pattern)
      if (.not. is_param(pattern(i))) cycle
      call params%add(pattern(i)%text(2:len(pattern(i)%text) - 1), segments(i)%text)
    end do
  end function bind_params

end module tendroforge_app
