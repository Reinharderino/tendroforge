!> Traduce un archivo .f90f a Fortran. Todo pasa intacto salvo las sentencias de consulta:
!>
!>     q = from(tabla) %where(p => p%col > x) %order_by(p => p%col, descending)
!>                     %select(p => [p%a, p%b]) %take(n) %skip(m)
!>
!> que se convierten en llamadas al query builder de TendroForge (`call q%from(tabla)`...). Dentro de
!> una lambda, `p%columna` pasa a ser `tabla%columna`; el parámetro no sirve para otra cosa. Los
!> valores (`x`, `n`, `m`) son variables Fortran corrientes: el compilador las comprueba y el builder
!> las envía como parámetros SQL.
!>
!> En un .f90f, `from` está reservado: `a = from(b)` siempre es una consulta.
module forge_transpile
  implicit none
  private
  public :: transpile_text

  character(len=*), parameter :: NL = achar(10)
  character(len=*), parameter :: LETTERS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'
  character(len=*), parameter :: IDENTIFIER_CHARACTERS = LETTERS//'0123456789_'
  character(len=*), parameter :: DESIGNATOR_CHARACTERS = IDENTIFIER_CHARACTERS//'%'
  !> Por debajo del límite de 132 columnas de Fortran libre, con margen para la sangría.
  integer, parameter :: WRAP_AT = 100

contains

  !> `error` vuelve vacío si todo fue bien, o con "archivo:línea: mensaje". `header_name` es el nombre
  !> que va en la cabecera del archivo generado (por defecto, `name`); conviene que no dependa del
  !> directorio desde el que se invoca, para que `forge transpile --check` sea estable.
  subroutine transpile_text(name, input, output, error, header_name)
    character(len=*), intent(in) :: name, input
    character(len=:), allocatable, intent(out) :: output, error
    character(len=*), intent(in), optional :: header_name
    character(len=:), allocatable :: line, code, raw, joined, indent, lhs, rest, generated, message
    integer :: position, line_number, first_line
    logical :: first, continues

    if (present(header_name)) then
      output = '! GENERADO por forge transpile desde '//header_name//'. No editar: cambia el .f90f.'//NL
    else
      output = '! GENERADO por forge transpile desde '//name//'. No editar: cambia el .f90f.'//NL
    end if
    error = ''
    position = 1
    line_number = 0
    do while (position <= len(input))
      raw = ''
      joined = ''
      indent = ''
      first = .true.
      first_line = line_number + 1
      do
        call next_line(input, position, line)
        line_number = line_number + 1
        raw = raw//line//NL
        code = without_comment(line)
        if (first) then
          indent = line(:max(verify(line, ' '), 1) - 1)  ! adjustl no sirve: conserva el largo
        else
          code = adjustl(code)
          if (len(code) > 0) then
            if (code(1:1) == '&') code = code(2:)
          end if
        end if
        continues = len_trim(code) > 0
        if (continues) continues = code(len_trim(code):len_trim(code)) == '&'
        if (continues) code = code(:len_trim(code) - 1)
        joined = joined//code
        first = .false.
        if (.not. continues .or. position > len(input)) exit
      end do

      if (is_query(joined, lhs, rest)) then
        call translate(rest, lhs, indent, generated, message)
        if (len(message) > 0) then
          error = name//':'//number_text(first_line)//': '//message
          return
        end if
        output = output//generated
      else
        output = output//raw
      end if
    end do
  end subroutine transpile_text

  subroutine next_line(text, position, line)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    character(len=:), allocatable, intent(out) :: line
    integer :: finish

    finish = index(text(position:), NL)
    if (finish == 0) then
      line = text(position:)
      position = len(text) + 1
    else
      line = text(position:position + finish - 2)
      position = position + finish
    end if
    if (len(line) > 0) then
      if (line(len(line):len(line)) == achar(13)) line = line(:len(line) - 1)
    end if
  end subroutine next_line

  !> Quita un comentario `! ...` que no esté dentro de un texto.
  function without_comment(line) result(code)
    character(len=*), intent(in) :: line
    character(len=:), allocatable :: code
    character(len=1) :: quote
    integer :: i

    quote = ' '
    do i = 1, len(line)
      if (quote /= ' ') then
        if (line(i:i) == quote) quote = ' '
      else if (line(i:i) == '"' .or. line(i:i) == "'") then
        quote = line(i:i)
      else if (line(i:i) == '!') then
        code = line(:i - 1)
        return
      end if
    end do
    code = line
  end function without_comment

  !> `destino = from(...)...`, con `destino` un nombre simple o con componentes (`a%q`).
  logical function is_query(statement, lhs, rest)
    character(len=*), intent(in) :: statement
    character(len=:), allocatable, intent(out) :: lhs, rest
    character(len=:), allocatable :: after
    integer :: equals

    is_query = .false.
    lhs = ''
    rest = ''
    equals = assignment_position(statement)
    if (equals == 0) return
    lhs = trim(adjustl(statement(:equals - 1)))
    rest = trim(adjustl(statement(equals + 1:)))
    if (len(lhs) == 0 .or. verify(lhs, DESIGNATOR_CHARACTERS) /= 0) return
    if (len(rest) < 5) return
    if (to_lower(rest(1:4)) /= 'from') return
    after = adjustl(rest(5:))
    is_query = after(1:1) == '('
  end function is_query

  !> Primer `=` de asignación fuera de textos y paréntesis (no `==`, `/=`, `<=`, `>=` ni `=>`).
  integer function assignment_position(statement)
    character(len=*), intent(in) :: statement
    character(len=1) :: quote, before, after
    integer :: i, depth

    assignment_position = 0
    quote = ' '
    depth = 0
    do i = 1, len(statement)
      if (quote /= ' ') then
        if (statement(i:i) == quote) quote = ' '
        cycle
      end if
      select case (statement(i:i))
      case ('"', "'"); quote = statement(i:i)
      case ('(', '['); depth = depth + 1
      case (')', ']'); depth = depth - 1
      case ('=')
        if (depth /= 0) cycle
        before = ' '
        after = ' '
        if (i > 1) before = statement(i - 1:i - 1)
        if (i < len(statement)) after = statement(i + 1:i + 1)
        if (index('=/<>', before) > 0 .or. index('=>', after) > 0) cycle
        assignment_position = i
        return
      end select
    end do
  end function assignment_position

  subroutine translate(rest, lhs, indent, generated, message)
    character(len=*), intent(in) :: rest, lhs, indent
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: table, arguments, method, param, body, expression, part, direction, columns
    integer :: position, start, part_position

    generated = ''
    message = ''
    position = 5
    call skip_spaces(rest, position)
    call balanced(rest, position, table, message)
    if (len(message) > 0) return
    table = trim(adjustl(table))
    if (len(table) == 0 .or. verify(table, DESIGNATOR_CHARACTERS) /= 0) then
      message = 'from() espera una tabla, como from(productos); se recibió "'//table//'"'
      return
    end if
    generated = emit(indent, 'call '//lhs//'%reset()')//emit(indent, 'call '//lhs//'%from('//table//')')

    do
      call skip_spaces(rest, position)
      if (position > len_trim(rest)) exit
      if (rest(position:position) /= '%') then
        message = 'se esperaba %metodo(...) después de from(...), en "'//trim(rest(position:))//'"'
        return
      end if
      position = position + 1
      start = position
      do while (position <= len(rest))
        if (index(IDENTIFIER_CHARACTERS, rest(position:position)) == 0) exit
        position = position + 1
      end do
      method = to_lower(rest(start:position - 1))
      call skip_spaces(rest, position)
      call balanced(rest, position, arguments, message)
      if (len(message) > 0) return

      select case (method)
      case ('where')
        call split_lambda(arguments, param, body, message)
        if (len(message) > 0) return
        expression = substitute(body, param, table, message)
        if (len(message) > 0) return
        generated = generated//emit(indent, 'call '//lhs//'%where('//trim(adjustl(expression))//')')

      case ('order_by')
        call split_lambda(arguments, param, body, message)
        if (len(message) > 0) return
        part_position = 1
        part = next_part(body, part_position)
        expression = substitute(part, param, table, message)
        if (len(message) > 0) return
        expression = trim(adjustl(expression))
        if (part_position <= len(body)) then
          direction = to_lower(trim(adjustl(next_part(body, part_position))))
          if (part_position <= len(body) .or. (direction /= 'descending' .and. direction /= 'ascending')) then
            message = 'order_by acepta "descending" o "ascending" tras la columna; se recibió "'//direction//'"'
            return
          end if
          if (direction == 'descending') expression = expression//', descending=.true.'
        end if
        generated = generated//emit(indent, 'call '//lhs//'%order_by('//expression//')')

      case ('select')
        call split_lambda(arguments, param, body, message)
        if (len(message) > 0) return
        body = trim(adjustl(body))
        if (len(body) < 2) body = '  '
        if (body(1:1) /= '[' .or. body(len(body):len(body)) /= ']') then
          message = 'select espera una lista de columnas: p => [p%a, p%b]'
          return
        end if
        body = body(2:len(body) - 1)
        columns = ''
        part_position = 1
        do while (part_position <= len(body))
          part = next_part(body, part_position)
          expression = substitute(part, param, table, message)
          if (len(message) > 0) return
          if (len(columns) > 0) columns = columns//', '
          columns = columns//trim(adjustl(expression))
        end do
        generated = generated//emit(indent, 'call '//lhs//'%select('//columns//')')

      case ('take')
        generated = generated//emit(indent, 'call '//lhs//'%limit('//trim(adjustl(arguments))//')')

      case ('skip')
        generated = generated//emit(indent, 'call '//lhs//'%offset('//trim(adjustl(arguments))//')')

      case default
        message = 'método desconocido %'//method//'; se admiten where, order_by, select, take y skip'
        return
      end select
    end do
  end subroutine translate

  subroutine skip_spaces(text, position)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    do while (position <= len(text))
      if (text(position:position) /= ' ') exit
      position = position + 1
    end do
  end subroutine skip_spaces

  !> Lee `( ... )` desde `position`, respetando anidamiento y textos. Deja `position` tras el cierre.
  subroutine balanced(text, position, inner, message)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    character(len=:), allocatable, intent(out) :: inner, message
    character(len=1) :: quote
    integer :: i, depth

    inner = ''
    message = ''
    if (position > len(text)) then
      message = 'se esperaba "(" al final de la sentencia'
      return
    end if
    if (text(position:position) /= '(') then
      message = 'se esperaba "(" en "'//trim(text(position:))//'"'
      return
    end if
    quote = ' '
    depth = 0
    do i = position, len(text)
      if (quote /= ' ') then
        if (text(i:i) == quote) quote = ' '
        cycle
      end if
      select case (text(i:i))
      case ('"', "'"); quote = text(i:i)
      case ('(', '['); depth = depth + 1
      case (')', ']')
        depth = depth - 1
        if (depth == 0) then
          inner = text(position + 1:i - 1)
          position = i + 1
          return
        end if
      end select
    end do
    message = 'falta cerrar un paréntesis'
  end subroutine balanced

  !> `p => cuerpo`: separa el parámetro de la lambda de su cuerpo.
  subroutine split_lambda(text, param, body, message)
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: param, body, message
    character(len=1) :: quote
    integer :: i, depth

    param = ''
    body = ''
    message = ''
    quote = ' '
    depth = 0
    do i = 1, len(text) - 1
      if (quote /= ' ') then
        if (text(i:i) == quote) quote = ' '
        cycle
      end if
      select case (text(i:i))
      case ('"', "'"); quote = text(i:i)
      case ('(', '['); depth = depth + 1
      case (')', ']'); depth = depth - 1
      case ('=')
        if (depth == 0 .and. text(i + 1:i + 1) == '>') then
          param = trim(adjustl(text(:i - 1)))
          body = text(i + 2:)
          if (len(param) == 0 .or. verify(param, IDENTIFIER_CHARACTERS) /= 0 .or. &
              index(LETTERS, param(1:1)) == 0) then
            message = 'el parámetro de la lambda debe ser un nombre, como p => ...; se recibió "'//param//'"'
          end if
          return
        end if
      end select
    end do
    message = 'falta => en la lambda: se esperaba p => p%columna ...'
  end subroutine split_lambda

  !> Cambia `param%` por `table%` fuera de textos. El parámetro solo puede nombrar columnas.
  function substitute(body, param, table, message) result(text)
    character(len=*), intent(in) :: body, param, table
    character(len=:), allocatable, intent(inout) :: message
    character(len=:), allocatable :: text
    character(len=1) :: quote
    integer :: i, finish

    text = ''
    quote = ' '
    i = 1
    do while (i <= len(body))
      if (quote /= ' ') then
        if (body(i:i) == quote) quote = ' '
        text = text//body(i:i)
        i = i + 1
      else if (body(i:i) == '"' .or. body(i:i) == "'") then
        quote = body(i:i)
        text = text//body(i:i)
        i = i + 1
      else if (index(LETTERS, body(i:i)) > 0 .and. starts_word(body, i)) then
        finish = i
        do while (finish < len(body))
          if (index(IDENTIFIER_CHARACTERS, body(finish + 1:finish + 1)) == 0) exit
          finish = finish + 1
        end do
        if (to_lower(body(i:finish)) == to_lower(param)) then
          if (finish == len(body)) then
            message = 'usa '//param//'%columna: el parámetro de la lambda solo sirve para nombrar columnas'
            return
          end if
          if (body(finish + 1:finish + 1) /= '%') then
            message = 'usa '//param//'%columna: el parámetro de la lambda solo sirve para nombrar columnas'
            return
          end if
          text = text//table
        else
          text = text//body(i:finish)
        end if
        i = finish + 1
      else
        text = text//body(i:i)
        i = i + 1
      end if
    end do
  end function substitute

  !> Un nombre empieza aquí si no sigue a otro carácter de nombre ni a `%` (sería un componente).
  logical function starts_word(text, position)
    character(len=*), intent(in) :: text
    integer, intent(in) :: position
    starts_word = position == 1
    if (.not. starts_word) starts_word = index(IDENTIFIER_CHARACTERS//'%', text(position - 1:position - 1)) == 0
  end function starts_word

  !> Siguiente elemento de una lista separada por comas, sin cortar dentro de paréntesis o textos.
  function next_part(text, position) result(part)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    character(len=:), allocatable :: part
    character(len=1) :: quote
    integer :: i, depth

    quote = ' '
    depth = 0
    do i = position, len(text)
      if (quote /= ' ') then
        if (text(i:i) == quote) quote = ' '
        cycle
      end if
      select case (text(i:i))
      case ('"', "'"); quote = text(i:i)
      case ('(', '['); depth = depth + 1
      case (')', ']'); depth = depth - 1
      case (',')
        if (depth /= 0) cycle
        part = text(position:i - 1)
        position = i + 1
        return
      end select
    end do
    part = text(position:)
    position = len(text) + 1
  end function next_part

  !> Una línea de código; si es larga, se corta en espacios fuera de textos y sigue con `&`.
  function emit(indent, text) result(lines)
    character(len=*), intent(in) :: indent, text
    character(len=:), allocatable :: lines, current
    character(len=1) :: quote
    integer :: i, cut

    lines = ''
    current = indent//text
    do while (len(current) > WRAP_AT)
      cut = 0
      quote = ' '
      do i = 1, len(current)
        if (quote /= ' ') then
          if (current(i:i) == quote) quote = ' '
        else if (current(i:i) == '"' .or. current(i:i) == "'") then
          quote = current(i:i)
        else if (current(i:i) == ' ' .and. i > len(indent) + 8) then
          if (i <= WRAP_AT .or. cut == 0) cut = i
          if (i > WRAP_AT) exit
        end if
      end do
      if (cut == 0) exit
      lines = lines//current(:cut - 1)//' &'//NL
      current = indent//'    '//adjustl(current(cut + 1:))
    end do
    lines = lines//current//NL
  end function emit

  pure function to_lower(text) result(lower)
    character(len=*), intent(in) :: text
    character(len=len(text)) :: lower
    integer :: i, code
    do i = 1, len(text)
      code = iachar(text(i:i))
      if (code >= iachar('A') .and. code <= iachar('Z')) code = code + 32
      lower(i:i) = achar(code)
    end do
  end function to_lower

  pure function number_text(number) result(text)
    integer, intent(in) :: number
    character(len=:), allocatable :: text
    character(len=12) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function number_text

end module forge_transpile
