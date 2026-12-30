!> `json(id=1, nombre=n)`: un objeto JSON sin declarar un tipo, en cualquier expresión.
!>
!>     call response%json(id=user%id, estado='creado', 201)
!>     texto = to_json(json(cliente=json(nombre=n), items=items))
!>
!> Cada campo pasa a ser una llamada a json_member, que decide cómo escribirlo según su tipo.
module forge_json_value
  use forge_text, only: IDENTIFIER_CHARACTERS, balanced, is_identifier, next_part, next_statement, to_lower
  implicit none
  private
  public :: rewrite_json_values, has_json_value

contains

  !> Reescribe todos los json(campo=...) de una sentencia. `changed` es falso si no hay ninguno.
  recursive subroutine rewrite_json_values(code, rewritten, changed, message)
    character(len=*), intent(in) :: code
    character(len=:), allocatable, intent(out) :: rewritten, message
    logical, intent(out) :: changed
    character(len=:), allocatable :: arguments, members, status
    character(len=1) :: quote
    integer :: position, open_at, after
    logical :: of_object, inner_changed

    rewritten = ''
    message = ''
    changed = .false.
    quote = ' '
    position = 1
    do while (position <= len(code))
      if (quote /= ' ') then
        if (code(position:position) == quote) quote = ' '
      else if (code(position:position) == '"' .or. code(position:position) == "'") then
        quote = code(position:position)
      else if (starts_json(code, position, open_at)) then
        after = open_at
        call balanced(code, after, arguments, message)
        if (len(message) > 0) return
        of_object = .false.
        if (position > 1) of_object = code(position - 1:position - 1) == '%'
        if (names_fields(arguments) .or. (len_trim(arguments) == 0 .and. .not. of_object)) then
          call translate_fields(arguments, of_object, members, status, message)
          if (len(message) > 0) return
          if (len(members) == 0) members = "''"
          members = 'json_new('//members//')'
          if (of_object) members = code(position:open_at)//members//status//')'
          rewritten = rewritten//members
          changed = .true.
        else
          ! Es otra llamada (un objeto con su tipo, una función propia): solo se mira por dentro.
          call rewrite_json_values(arguments, members, inner_changed, message)
          if (len(message) > 0) return
          rewritten = rewritten//code(position:open_at)//members//')'
          changed = changed .or. inner_changed
        end if
        position = after
        cycle
      end if
      rewritten = rewritten//code(position:position)
      position = position + 1
    end do
  end subroutine rewrite_json_values

  !> ¿Empieza aquí la palabra `json` seguida de un paréntesis?
  logical function starts_json(code, position, open_at)
    character(len=*), intent(in) :: code
    integer, intent(in) :: position
    integer, intent(out) :: open_at

    starts_json = .false.
    open_at = position + 4
    if (position + 4 > len(code)) return
    if (to_lower(code(position:position + 3)) /= 'json') return
    if (position > 1) then
      if (index(IDENTIFIER_CHARACTERS, code(position - 1:position - 1)) > 0) return
    end if
    do while (open_at < len(code) .and. code(open_at:open_at) == ' ')
      open_at = open_at + 1
    end do
    starts_json = code(open_at:open_at) == '('
  end function starts_json

  !> El primer argumento tiene la forma nombre=valor.
  logical function names_fields(arguments)
    character(len=*), intent(in) :: arguments
    character(len=:), allocatable :: name, value
    integer :: position
    names_fields = .false.
    if (len_trim(arguments) == 0) return
    position = 1
    names_fields = is_field(next_part(arguments, position), name, value)
  end function names_fields

  !> Separa `nombre=valor` o `'clave'=valor`. Una comparación (==, <=, >=, /=) no es un campo.
  logical function is_field(argument, name, value)
    character(len=*), intent(in) :: argument
    character(len=:), allocatable, intent(out) :: name, value
    character(len=:), allocatable :: text
    integer :: equals, closing

    is_field = .false.
    name = ''
    value = ''
    text = trim(adjustl(argument))
    if (len(text) == 0) return
    if (text(1:1) == "'" .or. text(1:1) == '"') then
      closing = index(text(2:), text(1:1)) + 1
      if (closing < 3) return
      name = text(2:closing - 1)
      if (scan(name, '''"') > 0) return
      text = adjustl(text(closing + 1:))
      equals = index(text, '=')
      if (equals /= 1) return
    else
      equals = index(text, '=')
      if (equals < 2) return
      name = trim(text(:equals - 1))
      if (.not. is_identifier(name)) return
    end if
    if (equals < len(text)) then
      if (index('=>', text(equals + 1:equals + 1)) > 0) return
    end if
    value = trim(adjustl(text(equals + 1:)))
    is_field = .true.
  end function is_field

  !> `status` queda vacío, o con ", 201" si el último argumento de un response%json no lleva nombre.
  recursive subroutine translate_fields(arguments, may_have_status, members, status, message)
    character(len=*), intent(in) :: arguments
    logical, intent(in) :: may_have_status
    character(len=:), allocatable, intent(out) :: members, status, message
    character(len=:), allocatable :: argument, name, value, rewritten, seen
    integer :: position
    logical :: changed

    members = ''
    status = ''
    message = ''
    seen = achar(10)
    if (len_trim(arguments) == 0) return
    position = 1
    do while (position <= len(arguments))
      argument = next_part(arguments, position)
      if (.not. is_field(argument, name, value)) then
        if (may_have_status .and. position > len(arguments) .and. len_trim(argument) > 0) then
          status = ', '//trim(adjustl(argument))
          return
        end if
        message = 'falta el nombre del campo en "'//trim(adjustl(argument))//'": se escribe json(nombre=valor, ...)'
        return
      end if
      if (len(value) == 0) then
        message = 'el campo "'//name//'" no tiene valor'
        return
      end if
      if (index(seen, achar(10)//name//achar(10)) > 0) then
        message = 'el campo "'//name//'" está repetido'
        return
      end if
      seen = seen//name//achar(10)
      call rewrite_json_values(value, rewritten, changed, message)
      if (len(message) > 0) return
      if (len(members) > 0) members = members//'//'
      members = members//"json_member('"//name//"', "//rewritten//')'
    end do
  end subroutine translate_fields

  logical function has_json_value(input)
    character(len=*), intent(in) :: input
    character(len=:), allocatable :: raw, code, indent, rewritten, message
    integer :: position, line_number
    has_json_value = .false.
    position = 1
    line_number = 0
    do while (position <= len(input) .and. .not. has_json_value)
      call next_statement(input, position, line_number, raw, code, indent)
      if (index(to_lower(code), 'json') > 0) call rewrite_json_values(code, rewritten, has_json_value, message)
      if (allocated(message)) has_json_value = has_json_value .or. len(message) > 0
    end do
  end function has_json_value

end module forge_json_value
