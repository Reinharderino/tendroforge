!> Lo que acorta un handler:
!>
!>     handler crear
!>       type(pedido_t) :: pedido
!>       pedido = request%json()
!>       try call guardar(pedido)
!>       call response%json(pedido, 201)
!>     end handler crear
!>
!> También `request%form()`, `request%int('id')` y las consultas de `db%` (forge_db).
!>
!> `try` y `request%json()` hacen lo que una excepción en otros lenguajes: si algo falla, el handler
!> responde el error y termina. En un procedimiento con un argumento `error`, lo devuelven a quien llamó.
module forge_flow
  use forge_text, only: DESIGNATOR_CHARACTERS, NL, balanced, emit, is_identifier, next_part, next_word, skip_spaces, to_lower
  implicit none
  private
  public :: context_t, FLOW_WORDS, is_handler, open_handler, close_handler, is_try, translate_try, is_request_read, &
            translate_request_read, track_context, guard_block, ERROR_NAME

  !> Las palabras de esta parte del lenguaje. docs/GLOSARIO.md debe documentarlas todas: lo exige
  !> test_glossary.
  character(len=*), parameter :: FLOW_WORDS = 'handler try form int real logical text'
  character(len=*), parameter :: REQUEST_READS = ' json form int real logical text '

  !> En el cuerpo que recibe guard_block, el lugar donde va el nombre de la variable de error.
  character(len=*), parameter :: ERROR_NAME = '@error'

  !> Qué sabe hacer con un error el procedimiento en que estamos.
  type :: context_t
    character(len=:), allocatable :: handler   !< nombre del `handler` abierto; vacío si no hay
    character(len=:), allocatable :: request, response, error
    integer :: handler_line = 0
    logical :: request_used = .false.
    character(len=:), allocatable :: scalars  !< " nombre " de las variables type(...) que no son listas
  contains
    procedure :: reset
    procedure :: is_scalar
  end type context_t

contains

  subroutine reset(self)
    class(context_t), intent(inout) :: self
    self%handler = ''
    self%request = ''
    self%response = ''
    self%error = ''
    self%request_used = .false.
    self%scalars = ' '
  end subroutine reset

  logical function is_scalar(self, name)
    class(context_t), intent(in) :: self
    character(len=*), intent(in) :: name
    is_scalar = index(self%scalars, ' '//to_lower(name)//' ') > 0
  end function is_scalar

  !> Aprende las variables `type(x_t) :: a` que no son listas, para avisar a tiempo si se usan como una.
  subroutine track_scalars(line, context)
    character(len=*), intent(in) :: line
    type(context_t), intent(inout) :: context
    character(len=:), allocatable :: names, item
    integer :: position, colons

    colons = index(line, '::')
    if (index(line, 'type(') /= 1 .or. colons == 0) return
    if (index(line(:colons), 'dimension') > 0) return
    names = line(colons + 2:)
    position = 1
    do while (position <= len(names))
      item = trim(adjustl(next_part(names, position)))
      if (index(item, '(') == 0) context%scalars = context%scalars//first_name(item)//' '
    end do
  end subroutine track_scalars

  !> Aprende los nombres de los argumentos en los procedimientos escritos a mano.
  subroutine track_context(code, context)
    character(len=*), intent(in) :: code
    type(context_t), intent(inout) :: context
    character(len=:), allocatable :: line
    integer :: position

    line = to_lower(trim(adjustl(code)))
    call track_scalars(line, context)
    if (len(context%handler) > 0) then
      if (mentions(line, 'request')) context%request_used = .true.
      return
    end if
    if (starts_procedure(line)) then
      call context%reset()
      return
    end if
    position = index(line, '::')
    if (position == 0) return
    if (index(line, 'type(request_t)') == 1) context%request = first_name(line(position + 2:))
    if (index(line, 'type(response_t)') == 1) context%response = first_name(line(position + 2:))
    if (index(line, 'type(error_t)') == 1 .and. index(line, 'intent(') > 0) context%error = first_name(line(position + 2:))
  end subroutine track_context

  !> `subroutine`, `function` y sus finales: el contexto anterior ya no vale.
  logical function starts_procedure(line)
    character(len=*), intent(in) :: line
    starts_procedure = mentions(line, 'subroutine') .or. mentions(line, 'function')
    if (starts_procedure) starts_procedure = scan(line, '''"') == 0 .or. index(line, 'bind(') > 0
  end function starts_procedure

  !> ¿Aparece `word` como palabra entera?
  logical function mentions(line, word)
    character(len=*), intent(in) :: line, word
    integer :: position
    mentions = .false.
    position = 1
    do while (position <= len(line))
      if (next_word(line, position) == word) then
        mentions = .true.
        return
      end if
      if (position <= len(line)) then
        if (verify(line(position:position), DESIGNATOR_CHARACTERS) > 0 .or. line(position:position) == '%') position = position + 1
      end if
    end do
  end function mentions

  function first_name(text) result(name)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: name
    integer :: position
    position = 1
    name = next_word(text, position)
  end function first_name

  ! ---- handler ----

  logical function is_handler(code)
    character(len=*), intent(in) :: code
    integer :: position
    character(len=:), allocatable :: name
    is_handler = .false.
    position = 1
    if (next_word(code, position) /= 'handler' .or. position > len(code)) return
    if (code(position:position) /= ' ') return
    name = next_word(code, position)
    is_handler = is_identifier(name)
  end function is_handler

  subroutine open_handler(code, indent, line, context, generated, message)
    character(len=*), intent(in) :: code, indent
    integer, intent(in) :: line
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    integer :: position
    character(len=:), allocatable :: name, word

    generated = ''
    message = ''
    if (len(context%handler) > 0) then
      message = 'falta end handler '//context%handler
      return
    end if
    position = 1
    word = next_word(code, position)
    name = next_word(code, position)
    call skip_spaces(code, position)
    if (position <= len_trim(code)) then
      message = word//' '//name//' va sin argumentos: siempre recibe request y response'
      return
    end if
    call context%reset()
    context%handler = name
    context%handler_line = line
    context%request = 'request'
    context%response = 'response'
    generated = emit(indent, 'subroutine '//name//'(request, response)')// &
                emit(indent//'  ', 'use tendroforge, only: request_t, response_t')// &
                emit(indent//'  ', 'type(request_t), intent(in) :: request')// &
                emit(indent//'  ', 'type(response_t), intent(inout) :: response')
  end subroutine open_handler

  !> Verdadero si `code` es `end handler`; cierra el que esté abierto.
  logical function close_handler(code, indent, context, generated, message)
    character(len=*), intent(in) :: code, indent
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    integer :: position
    character(len=:), allocatable :: name

    generated = ''
    message = ''
    position = 1
    close_handler = next_word(code, position) == 'end'
    if (close_handler) close_handler = next_word(code, position) == 'handler'
    if (.not. close_handler) return
    name = next_word(code, position)
    if (len(context%handler) == 0) then
      message = 'end handler sin un handler abierto'
    else if (len(name) > 0 .and. name /= context%handler) then
      message = 'end handler cierra "'//name//'", pero el abierto es "'//context%handler//'"'
    else
      ! Un argumento sin usar es una advertencia del compilador, y aquí no se puede quitar.
      if (.not. context%request_used) generated = emit(indent//'  ', 'if (len(request%path) < 0) return')
      generated = generated//emit(indent, 'end subroutine '//context%handler)
      call context%reset()
    end if
  end function close_handler

  ! ---- try ----

  !> `try ...`, también mal puesto detrás de un `if (...)`: allí no se puede traducir a una sentencia.
  logical function is_try(code)
    character(len=*), intent(in) :: code
    character(len=:), allocatable :: condition, message, word
    integer :: position

    position = 1
    word = next_word(code, position)
    if (word == 'if') then
      call skip_spaces(code, position)
      call balanced(code, position, condition, message)
      is_try = .false.
      if (len(message) > 0) return
      word = next_word(code, position)
    end if
    is_try = word == 'try' .and. position <= len(code)
    if (is_try) is_try = code(position:position) == ' '
    if (.not. is_try) return
    call skip_spaces(code, position)
    if (position > len(code)) then
      is_try = .false.
    else
      is_try = index('=%(', code(position:position)) == 0
    end if
  end function is_try

  subroutine translate_try(code, indent, context, generated, message)
    character(len=*), intent(in) :: code, indent
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: word, target, inner, lower
    integer :: position, last_open

    generated = ''
    message = ''
    position = 1
    word = next_word(code, position)
    if (word == 'if') then
      message = 'try no puede ir tras un if en la misma línea: usa if (...) then'
      return
    end if
    if (next_word(code, position) /= 'call') then
      message = 'try va seguido de call, como try call guardar(pedido)'
      return
    end if
    target = trim(adjustl(code(position:)))
    ! El último paréntesis de primer nivel son los argumentos: a(i)%b(x) -> x.
    last_open = 0
    inner = ''
    position = 1
    do while (position <= len(target))
      if (target(position:position) == '(') then
        last_open = position
        call balanced(target, position, inner, message)
        if (len(message) > 0) return
      else if (index(DESIGNATOR_CHARACTERS//' ', target(position:position)) > 0) then
        if (target(position:position) /= ' ') last_open = 0
        position = position + 1
      else
        message = 'no se entiende la llamada "'//target//'"'
        return
      end if
    end do
    if (len(target) == 0) then
      message = 'falta el procedimiento después de call'
      return
    end if
    lower = to_lower(inner)
    if (has_error_argument(lower)) then
      message = 'try ya agrega error=...: quítalo de los argumentos'
      return
    end if
    if (last_open > 0) target = trim(target(:last_open - 1))
    if (len_trim(inner) > 0) inner = trim(inner)//', '
    call guard(target//'('//inner//'error=', indent, context, 'try', generated, message)
  end subroutine translate_try

  logical function has_error_argument(arguments)
    character(len=*), intent(in) :: arguments
    integer :: i
    character(len=:), allocatable :: compact
    compact = ''
    do i = 1, len(arguments)
      if (arguments(i:i) /= ' ') compact = compact//arguments(i:i)
    end do
    has_error_argument = index(','//compact, ',error=') > 0
  end function has_error_argument

  !> `call_start` termina en "error=": falta el nombre y cerrar el paréntesis.
  subroutine guard(call_start, indent, context, what, generated, message, after)
    character(len=*), intent(in) :: call_start, indent, what
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=*), intent(in), optional :: after  !< argumentos que siguen a error=
    character(len=:), allocatable :: rest

    generated = ''
    message = ''
    rest = ')'
    if (present(after)) rest = after//')'
    if (len(context%error) > 0) then
      generated = emit(indent, 'call '//call_start//context%error//rest)// &
                  emit(indent, 'if (allocated('//context%error//')) return')
    else if (len(context%request) > 0 .and. len(context%response) > 0) then
      context%request_used = .true.
      generated = emit(indent, 'block')// &
        emit(indent//'  ', 'use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error')// &
        emit(indent//'  ', 'type(tf_error_t), allocatable :: tf_error')// &
        emit(indent//'  ', 'call '//call_start//'tf_error'//rest)// &
        emit(indent//'  ', 'if (allocated(tf_error)) then')// &
        emit(indent//'    ', 'call tf_respond_error('//context%request//', '//context%response//', tf_error)')// &
        emit(indent//'    ', 'return')// &
        emit(indent//'  ', 'end if')// &
        emit(indent, 'end block')
    else
      message = what//' necesita estar en un handler, o en un procedimiento con un argumento '// &
                'type(error_t), allocatable, intent(out)'
    end if
  end subroutine guard

  !> Un cuerpo de varias sentencias, en un bloque con sus propios nombres: `uses` son los que importa de
  !> tendroforge y `declarations`, sus variables, ya con sangría de dos espacios. Al final, si hubo error,
  !> responde o lo propaga.
  subroutine guard_block(uses, declarations, body, indent, context, what, generated, message)
    character(len=*), intent(in) :: uses, declarations, body, indent, what
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: error, finish, imports, variables

    generated = ''
    message = ''
    imports = uses
    variables = declarations
    if (len(context%error) > 0) then
      error = context%error
      finish = '  if (allocated('//error//')) return'//NL
    else if (len(context%request) > 0 .and. len(context%response) > 0) then
      context%request_used = .true.
      error = 'tf_error'
      imports = 'tf_error_t => error_t, tf_respond_error => respond_error, '//uses
      variables = '  type(tf_error_t), allocatable :: tf_error'//NL//declarations
      finish = '  if (allocated(tf_error)) then'//NL// &
               '    call tf_respond_error('//context%request//', '//context%response//', tf_error)'//NL// &
               '    return'//NL//'  end if'//NL
    else
      message = what//' necesita estar en un handler, o en un procedimiento con un argumento '// &
                'type(error_t), allocatable, intent(out)'
      return
    end if
    generated = indented('block'//NL//'  use tendroforge, only: '//imports//NL//variables// &
                         with_error(body, error)//finish//'end block'//NL, indent)
  end subroutine guard_block

  function with_error(body, name) result(text)
    character(len=*), intent(in) :: body, name
    character(len=:), allocatable :: text
    integer :: start, found
    text = ''
    start = 1
    do
      found = index(body(start:), ERROR_NAME)
      if (found == 0) exit
      text = text//body(start:start + found - 2)//name
      start = start + found - 1 + len(ERROR_NAME)
    end do
    text = text//body(start:)
  end function with_error

  !> Pasa cada línea por emit, que corta las largas.
  function indented(lines, indent) result(text)
    character(len=*), intent(in) :: lines, indent
    character(len=:), allocatable :: text
    integer :: start, finish, margin
    text = ''
    start = 1
    do while (start <= len(lines))
      finish = start + index(lines(start:), NL) - 1
      margin = max(verify(lines(start:finish - 1), ' '), 1) - 1
      text = text//emit(indent//repeat(' ', margin), lines(start + margin:finish - 1))
      start = finish + 1
    end do
  end function indented

  ! ---- request%json(), request%form(), request%int('id')... ----

  !> `destino = request%metodo(...)`, con el nombre que tenga la petición en este procedimiento.
  logical function is_request_read(code, context)
    character(len=*), intent(in) :: code
    type(context_t), intent(in) :: context
    character(len=:), allocatable :: target, method, arguments, message
    is_request_read = .false.
    if (len(context%request) == 0) return
    if (.not. splits(code, context%request, target, method, arguments, message)) return
    is_request_read = index(REQUEST_READS, ' '//method//' ') > 0
  end function is_request_read

  !> Separa `target = object%method(arguments)`.
  logical function splits(code, object, target, method, arguments, message)
    character(len=*), intent(in) :: code, object
    character(len=:), allocatable, intent(out) :: target, method, arguments, message
    character(len=:), allocatable :: right
    integer :: equals, position

    splits = .false.
    message = ''
    arguments = ''
    method = ''
    equals = index(code, '=')
    target = ''
    if (equals < 2) return
    target = trim(adjustl(code(:equals - 1)))
    if (verify(target, DESIGNATOR_CHARACTERS//'()') /= 0) return
    right = trim(adjustl(code(equals + 1:)))
    if (index(to_lower(right), object//'%') /= 1) return
    position = len(object) + 2
    method = next_word(right, position)
    call skip_spaces(right, position)
    if (position > len(right)) return
    if (right(position:position) /= '(') return
    call balanced(right, position, arguments, message)
    splits = .true.
    if (len(message) == 0 .and. position <= len(right)) then
      message = object//'%'//method//'(...) va solo a la derecha del =; lo que sigue, "'// &
                trim(adjustl(right(position:)))//'", va en otra sentencia'
    end if
  end function splits

  subroutine translate_request_read(code, indent, context, generated, message)
    character(len=*), intent(in) :: code, indent
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: target, method, arguments, name, default, request, what
    integer :: position

    generated = ''
    request = context%request
    if (.not. splits(code, request, target, method, arguments, message)) return
    if (len(message) > 0) return
    what = request//'%'//method//'()'
    if (method == 'json' .or. method == 'form') then
      if (len_trim(arguments) > 0) then
        message = what//' va sin argumentos, como datos = '//what
        return
      end if
      call guard(request//'%read_'//method//'('//target//', error=', indent, context, what, generated, message)
      return
    end if

    if (len_trim(arguments) == 0) then
      message = what//' necesita el nombre del parámetro, como '//request//'%'//method//"('id')"
      return
    end if
    position = 1
    name = trim(adjustl(next_part(arguments, position)))
    default = ''
    if (position <= len(arguments)) then
      default = trim(adjustl(next_part(arguments, position)))
      if (position <= len(arguments)) then
        message = what//' recibe el nombre y, si se quiere, un valor por defecto: sobran argumentos'
        return
      end if
      ! El literal toma el tipo del destino: 1 sirve también para un integer(int64).
      if (method == 'int') default = 'int('//default//', kind('//target//'))'
      if (method == 'real') default = 'real('//default//', kind('//target//'))'
      default = ', default='//default
    end if
    call guard(request//'%read_'//method//'('//name//', '//target//', error=', indent, context, what, generated, message, &
               after=default)
  end subroutine translate_request_read

end module forge_flow
