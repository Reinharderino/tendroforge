!> Lo que acorta un handler:
!>
!>     handler crear
!>       type(pedido_t) :: pedido
!>       pedido = request%json()
!>       try call guardar(pedido)
!>       call response%json(pedido, 201)
!>     end handler crear
!>
!> `try` y `request%json()` hacen lo que una excepción en otros lenguajes: si algo falla, el handler
!> responde el error y termina. En un procedimiento con un argumento `error`, lo devuelven a quien llamó.
module forge_flow
  use forge_text, only: DESIGNATOR_CHARACTERS, balanced, emit, is_identifier, next_word, skip_spaces, to_lower
  implicit none
  private
  public :: context_t, FLOW_WORDS, is_handler, open_handler, close_handler, is_try, translate_try, is_json_read, &
            translate_json_read, track_context

  !> Las palabras de esta parte del lenguaje. docs/GLOSARIO.md debe documentarlas todas: lo exige
  !> test_glossary.
  character(len=*), parameter :: FLOW_WORDS = 'handler try'

  !> Qué sabe hacer con un error el procedimiento en que estamos.
  type :: context_t
    character(len=:), allocatable :: handler   !< nombre del `handler` abierto; vacío si no hay
    character(len=:), allocatable :: request, response, error
    integer :: handler_line = 0
    logical :: request_used = .false.
  contains
    procedure :: reset
  end type context_t

contains

  subroutine reset(self)
    class(context_t), intent(inout) :: self
    self%handler = ''
    self%request = ''
    self%response = ''
    self%error = ''
    self%request_used = .false.
  end subroutine reset

  !> Aprende los nombres de los argumentos en los procedimientos escritos a mano.
  subroutine track_context(code, context)
    character(len=*), intent(in) :: code
    type(context_t), intent(inout) :: context
    character(len=:), allocatable :: line
    integer :: position

    line = to_lower(trim(adjustl(code)))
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
  subroutine guard(call_start, indent, context, what, generated, message)
    character(len=*), intent(in) :: call_start, indent, what
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message

    generated = ''
    message = ''
    if (len(context%error) > 0) then
      generated = emit(indent, 'call '//call_start//context%error//')')// &
                  emit(indent, 'if (allocated('//context%error//')) return')
    else if (len(context%request) > 0 .and. len(context%response) > 0) then
      context%request_used = .true.
      generated = emit(indent, 'block')// &
        emit(indent//'  ', 'use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error')// &
        emit(indent//'  ', 'type(tf_error_t), allocatable :: tf_error')// &
        emit(indent//'  ', 'call '//call_start//'tf_error)')// &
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

  ! ---- request%json() ----

  !> `destino = request%json(...)`, con el nombre que tenga la petición en este procedimiento.
  logical function is_json_read(code, context)
    character(len=*), intent(in) :: code
    type(context_t), intent(in) :: context
    character(len=:), allocatable :: right
    integer :: equals, start

    is_json_read = .false.
    if (len(context%request) == 0) return
    equals = index(code, '=')
    if (equals < 2) return
    if (verify(trim(adjustl(code(:equals - 1))), DESIGNATOR_CHARACTERS//'()') /= 0) return
    right = to_lower(adjustl(code(equals + 1:)))
    start = len(context%request) + len('%json') + 1
    if (index(right, context%request//'%json') /= 1 .or. start > len(right)) return
    is_json_read = adjustl(right(start:)) /= '' .and. index(adjustl(right(start:)), '(') == 1
  end function is_json_read

  subroutine translate_json_read(code, indent, context, generated, message)
    character(len=*), intent(in) :: code, indent
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: right, inner
    integer :: equals, position

    generated = ''
    equals = index(code, '=')
    right = code(equals + 1:)
    position = index(right, '(')
    call balanced(right, position, inner, message)
    if (len(message) > 0) return
    call skip_spaces(right, position)
    if (len_trim(inner) > 0 .or. position <= len_trim(right)) then
      message = context%request//'%json() va solo y sin argumentos, como pedido = '//context%request//'%json()'
      return
    end if
    call guard(context%request//'%read_json('//trim(adjustl(code(:equals - 1)))//', error=', indent, context, &
               context%request//'%json()', generated, message)
  end subroutine translate_json_read

end module forge_flow
