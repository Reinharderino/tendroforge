!> Petición y respuesta HTTP, independientes del servidor que las transporta.
module tendroforge_http
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_error, only: error_t, fail
  use tendroforge_json, only: json_object_t, json_parse, json_t, to_json
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: json_string, to_lower, to_text
  use tendroforge_url, only: parse_form
  implicit none
  private
  public :: request_t, response_t, new_request, reason_phrase

  character(len=*), parameter :: FORM_TYPE = 'application/x-www-form-urlencoded'
  character(len=*), parameter :: JSON_TYPE = 'application/json'

  type :: request_t
    character(len=:), allocatable :: method
    character(len=:), allocatable :: target  !< tal como llegó: ruta + query, sin decodificar
    character(len=:), allocatable :: path    !< ruta sin query, sin decodificar
    character(len=:), allocatable :: body
    character(len=:), allocatable :: id      !< correlaciona respuesta y logs
    character(len=:), allocatable :: client_ip    !< del socket, o del proxy de confianza (FORWARDED_IP_HEADER)
    ! Identidad: la fija el middleware de sesiones (use_sessions). Un handler no debe escribirla.
    integer(int64) :: user_id = 0                 !< 0: anónimo
    integer(int64) :: client_id = 0               !< cliente de API autenticado con un token Bearer; 0: ninguno
    character(len=:), allocatable :: csrf_token   !< de la sesión; vacío si no hay
    character(len=:), allocatable :: permissions  !< " a b c ": separados y rodeados por espacios
    type(pair_list_t) :: query
    type(pair_list_t) :: params              !< valores de los `{segmentos}` de la ruta
    type(pair_list_t), private :: headers    !< nombres en minúsculas
  contains
    procedure :: add_header => request_add_header
    procedure :: header => request_header
    procedure :: param => request_param
    procedure :: cookie => request_cookie
    procedure :: read_form
    !> A un `type, json`, o a un json_t para leer campos sueltos.
    generic :: read_json => read_json_tree, read_json_object
    procedure, private :: read_json_tree
    procedure, private :: read_json_object
    procedure, private :: media_type
  end type request_t

  type :: response_t
    integer :: status = 200
    character(len=:), allocatable :: content_type
    character(len=:), allocatable :: body
    type(pair_list_t) :: headers
  contains
    procedure :: text
    procedure :: html
    !> Un `type, json`, una lista de ellos, o un texto que ya sea JSON.
    generic :: json => json_text, json_object, json_list
    procedure, private :: json_text
    procedure, private :: json_object
    procedure, private :: json_list
    procedure :: bytes
    procedure :: problem
    procedure :: add_header => response_add_header
    procedure :: set_cookie
    procedure :: clear_cookie
    procedure :: redirect
    procedure, private :: write_body
  end type response_t

contains

  function new_request(method, target, body) result(request)
    character(len=*), intent(in) :: method, target
    character(len=*), intent(in), optional :: body
    type(request_t) :: request
    integer :: mark

    request%method = method
    request%target = target
    mark = index(target, '?')
    if (mark > 0) then
      request%path = target(:mark - 1)
    else
      request%path = target
    end if
    request%body = ''
    if (present(body)) request%body = body
    request%id = ''
    request%client_ip = ''
    request%csrf_token = ''
    request%permissions = ' '
  end function new_request

  subroutine request_add_header(self, name, value)
    class(request_t), intent(inout) :: self
    character(len=*), intent(in) :: name, value
    call self%headers%add(to_lower(name), value)
  end subroutine request_add_header

  function request_header(self, name) result(value)
    class(request_t), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    value = self%headers%get(to_lower(name))
  end function request_header

  function request_param(self, name) result(value)
    class(request_t), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    value = self%params%get(name)
  end function request_param

  !> Valor de la cookie `name`, o '' si no viene.
  function request_cookie(self, name) result(value)
    class(request_t), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value, header, pair
    integer :: start, finish, equals

    value = ''
    header = self%header('cookie')
    start = 1
    do while (start <= len(header))
      finish = index(header(start:), ';')
      if (finish == 0) then
        finish = len(header) + 1
      else
        finish = start + finish - 1
      end if
      pair = trim(adjustl(header(start:finish - 1)))
      start = finish + 1
      equals = index(pair, '=')
      if (equals /= len(name) + 1) cycle
      if (pair(:equals - 1) == name) then
        value = pair(equals + 1:)
        return
      end if
    end do
  end function request_cookie

  !> Lee un formulario HTML. `ok` es falso si el tipo de contenido o la codificación no valen.
  subroutine read_form(self, form, ok)
    class(request_t), intent(in) :: self
    type(pair_list_t), intent(out) :: form
    logical, intent(out) :: ok
    character(len=:), allocatable :: content_type

    content_type = self%media_type()
    ok = content_type == FORM_TYPE .and. len(content_type) == len(FORM_TYPE)
    if (ok) call parse_form(self%body, form, ok)
  end subroutine read_form

  !> Lee un cuerpo JSON. `error` vuelve con `json.content_type` (responde 415) o con `json.invalid` o
  !> `json.too_deep` (responde 400).
  subroutine read_json_tree(self, doc, error)
    class(request_t), intent(in) :: self
    type(json_t), intent(out) :: doc
    type(error_t), allocatable, intent(out) :: error
    call check_json_type(self, error)
    if (.not. allocated(error)) call json_parse(self%body, doc, error)
  end subroutine read_json_tree

  subroutine read_json_object(self, object, error)
    class(request_t), intent(in) :: self
    class(json_object_t), intent(inout) :: object
    type(error_t), allocatable, intent(out) :: error
    call check_json_type(self, error)
    if (.not. allocated(error)) call json_parse(self%body, object, error)
  end subroutine read_json_object

  subroutine check_json_type(request, error)
    class(request_t), intent(in) :: request
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: content_type

    content_type = request%media_type()
    if (content_type == JSON_TYPE .and. len(content_type) == len(JSON_TYPE)) return
    call fail(error, 'json.content_type', 'Se esperaba Content-Type: application/json')
  end subroutine check_json_type

  !> Tipo de contenido sin parámetros (`; charset=...`), en minúsculas.
  function media_type(self) result(content_type)
    class(request_t), intent(in) :: self
    character(len=:), allocatable :: content_type
    integer :: separator

    content_type = to_lower(self%header('content-type'))
    separator = index(content_type, ';')
    if (separator > 0) content_type = content_type(:separator - 1)
    content_type = trim(adjustl(content_type))
  end function media_type

  subroutine write_body(self, content_type, body, status)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: content_type, body
    integer, intent(in), optional :: status

    self%content_type = content_type
    self%body = body
    self%status = 200
    if (present(status)) self%status = status
  end subroutine write_body

  subroutine text(self, body, status)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: body
    integer, intent(in), optional :: status
    call self%write_body('text/plain; charset=utf-8', body, status)
  end subroutine text

  subroutine html(self, body, status)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: body
    integer, intent(in), optional :: status
    call self%write_body('text/html; charset=utf-8', body, status)
  end subroutine html

  !> `body` ya debe ser JSON; usa `json_string` para los textos.
  subroutine json_text(self, body, status)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: body
    integer, intent(in), optional :: status
    call self%write_body('application/json', body, status)
  end subroutine json_text

  subroutine json_object(self, object, status)
    class(response_t), intent(inout) :: self
    class(json_object_t), intent(in) :: object
    integer, intent(in), optional :: status
    call self%write_body('application/json', to_json(object), status)
  end subroutine json_object

  subroutine json_list(self, objects, status)
    class(response_t), intent(inout) :: self
    class(json_object_t), intent(in) :: objects(:)
    integer, intent(in), optional :: status
    call self%write_body('application/json', to_json(objects), status)
  end subroutine json_list

  !> Cualquier contenido con su tipo, también binario (una fuente, una imagen).
  subroutine bytes(self, content_type, body, status)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: content_type, body
    integer, intent(in), optional :: status
    call self%write_body(content_type, body, status)
  end subroutine bytes

  !> Error en formato estándar application/problem+json (RFC 9457).
  subroutine problem(self, status, detail)
    class(response_t), intent(inout) :: self
    integer, intent(in) :: status
    character(len=*), intent(in) :: detail

    call self%write_body('application/problem+json', &
      '{"type":"about:blank","title":'//json_string(reason_phrase(status))// &
      ',"status":'//to_text(status)//',"detail":'//json_string(detail)//'}', status)
  end subroutine problem

  !> Cookie solo para el servidor: invisible para JavaScript (HttpOnly), solo por HTTPS (Secure; los
  !> navegadores aceptan http://localhost) y no enviada desde otros sitios salvo navegación (SameSite=Lax).
  subroutine set_cookie(self, name, value, max_age_s)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: name, value
    integer, intent(in) :: max_age_s
    call self%add_header('Set-Cookie', name//'='//value//'; Path=/; Max-Age='//to_text(max_age_s)// &
                         '; Secure; HttpOnly; SameSite=Lax')
  end subroutine set_cookie

  !> 303 See Other: el navegador sigue con un GET a `location`.
  subroutine redirect(self, location)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: location
    self%status = 303
    self%content_type = ''
    self%body = ''
    call self%add_header('Location', location)
  end subroutine redirect

  subroutine clear_cookie(self, name)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: name
    call self%set_cookie(name, '', 0)
  end subroutine clear_cookie

  subroutine response_add_header(self, name, value)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: name, value
    call self%headers%add(name, value)
  end subroutine response_add_header

  pure function reason_phrase(status) result(phrase)
    integer, intent(in) :: status
    character(len=:), allocatable :: phrase

    select case (status)
    case (400); phrase = 'Bad Request'
    case (401); phrase = 'Unauthorized'
    case (403); phrase = 'Forbidden'
    case (404); phrase = 'Not Found'
    case (405); phrase = 'Method Not Allowed'
    case (409); phrase = 'Conflict'
    case (413); phrase = 'Content Too Large'
    case (415); phrase = 'Unsupported Media Type'
    case (422); phrase = 'Unprocessable Content'
    case (500); phrase = 'Internal Server Error'
    case (503); phrase = 'Service Unavailable'
    case default; phrase = 'Error'
    end select
  end function reason_phrase

end module tendroforge_http
