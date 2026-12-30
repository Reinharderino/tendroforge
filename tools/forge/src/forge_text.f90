!> Lectura y escritura de texto Fortran que comparten las piezas de forge: sentencias con `&`,
!> comentarios, listas con paréntesis anidados y corte de líneas largas.
module forge_text
  implicit none
  private
  public :: NL, LETTERS, IDENTIFIER_CHARACTERS, DESIGNATOR_CHARACTERS
  public :: next_statement, next_line, skip_spaces, balanced, next_part, next_word, is_identifier, emit, to_lower, &
            number_text, count_lines

  character(len=*), parameter :: NL = achar(10)
  character(len=*), parameter :: LETTERS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'
  character(len=*), parameter :: IDENTIFIER_CHARACTERS = LETTERS//'0123456789_'
  character(len=*), parameter :: DESIGNATOR_CHARACTERS = IDENTIFIER_CHARACTERS//'%'
  !> Por debajo del límite de 132 columnas de Fortran libre, con margen para la sangría.
  integer, parameter :: WRAP_AT = 100

contains

  !> Lee una sentencia completa desde `position`. `raw` es el texto original con sus saltos de línea;
  !> `code`, la sentencia en una sola línea, sin comentarios ni `&`; `indent`, su sangría.
  subroutine next_statement(text, position, line_number, raw, code, indent)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position, line_number
    character(len=:), allocatable, intent(out) :: raw, code, indent
    character(len=:), allocatable :: line, piece
    logical :: first, continues

    raw = ''
    code = ''
    indent = ''
    first = .true.
    do
      call next_line(text, position, line)
      line_number = line_number + 1
      raw = raw//line//NL
      piece = without_comment(line)
      if (first) then
        indent = line(:max(verify(line, ' '), 1) - 1)  ! adjustl no sirve: conserva el largo
      else
        piece = adjustl(piece)
        if (len(piece) > 0) then
          if (piece(1:1) == '&') piece = piece(2:)
        end if
      end if
      continues = len_trim(piece) > 0
      if (continues) continues = piece(len_trim(piece):len_trim(piece)) == '&'
      if (continues) piece = piece(:len_trim(piece) - 1)
      code = code//piece
      first = .false.
      if (.not. continues .or. position > len(text)) return
    end do
  end subroutine next_statement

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

  !> Lee un nombre desde `position` (tras espacios), en minúsculas. Vacío si no hay ninguno.
  function next_word(text, position) result(word)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: position
    character(len=:), allocatable :: word
    integer :: start

    call skip_spaces(text, position)
    start = position
    do while (position <= len(text))
      if (index(IDENTIFIER_CHARACTERS, text(position:position)) == 0) exit
      position = position + 1
    end do
    word = to_lower(text(start:position - 1))
  end function next_word

  pure logical function is_identifier(text)
    character(len=*), intent(in) :: text
    is_identifier = len(text) > 0
    if (is_identifier) is_identifier = index(LETTERS, text(1:1)) > 0 .and. verify(text, IDENTIFIER_CHARACTERS) == 0
  end function is_identifier

  pure integer function count_lines(text)
    character(len=*), intent(in) :: text
    integer :: i
    count_lines = 0
    do i = 1, len(text)
      if (text(i:i) == NL) count_lines = count_lines + 1
    end do
  end function count_lines

end module forge_text
