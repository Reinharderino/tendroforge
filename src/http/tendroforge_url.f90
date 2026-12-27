!> Decodificación de URLs y formularios. Todo lo que entra aquí viene de fuera: se valida.
module tendroforge_url
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: is_valid_utf8
  implicit none
  private
  public :: percent_decode, parse_form, percent_encode

contains

  !> `ok` es falso si hay un `%` mal formado, un byte nulo o el resultado no es UTF-8.
  pure subroutine percent_decode(text, decoded, ok, plus_as_space)
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: decoded
    logical, intent(out) :: ok
    logical, intent(in), optional :: plus_as_space
    character(len=len(text)) :: buffer
    integer :: i, used, high, low
    logical :: plus

    plus = .false.
    if (present(plus_as_space)) plus = plus_as_space
    decoded = ''
    ok = .false.
    used = 0
    i = 1
    do while (i <= len(text))
      used = used + 1
      if (text(i:i) == '%') then
        if (i + 2 > len(text)) return
        high = hex_value(text(i + 1:i + 1))
        low = hex_value(text(i + 2:i + 2))
        if (high < 0 .or. low < 0 .or. high + low == 0) return
        buffer(used:used) = char(16*high + low)
        i = i + 3
      else
        buffer(used:used) = text(i:i)
        if (plus .and. text(i:i) == '+') buffer(used:used) = ' '
        i = i + 1
      end if
    end do
    if (.not. is_valid_utf8(buffer(:used))) return
    decoded = buffer(:used)
    ok = .true.
  end subroutine percent_decode

  !> Lee `a=1&b=2` (query string o cuerpo x-www-form-urlencoded).
  pure subroutine parse_form(text, pairs, ok)
    character(len=*), intent(in) :: text
    type(pair_list_t), intent(out) :: pairs
    logical, intent(out) :: ok
    character(len=:), allocatable :: name, value
    integer :: start, finish, equals

    ok = .true.
    start = 1
    do while (start <= len(text))
      finish = index(text(start:), '&')
      if (finish == 0) then
        finish = len(text)
      else
        finish = start + finish - 2
      end if
      if (finish >= start) then
        equals = index(text(start:finish), '=')
        if (equals == 0) equals = finish - start + 2
        call percent_decode(text(start:start + equals - 2), name, ok, plus_as_space=.true.)
        if (.not. ok) return
        call percent_decode(text(start + equals:finish), value, ok, plus_as_space=.true.)
        if (.not. ok) return
        call pairs%add(name, value)
      end if
      start = finish + 2
    end do
  end subroutine parse_form

  !> Deja intactos los caracteres no reservados (RFC 3986) y codifica el resto como %XX.
  pure function percent_encode(text) result(encoded)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: encoded
    character(len=*), parameter :: UNRESERVED = &
      'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~'
    character(len=*), parameter :: HEX = '0123456789ABCDEF'
    character(len=3*len(text)) :: buffer
    integer :: i, used, code

    used = 0
    do i = 1, len(text)
      if (index(UNRESERVED, text(i:i)) > 0) then
        buffer(used + 1:used + 1) = text(i:i)
        used = used + 1
      else
        code = ichar(text(i:i))
        buffer(used + 1:used + 3) = '%'//HEX(code/16 + 1:code/16 + 1)//HEX(mod(code, 16) + 1:mod(code, 16) + 1)
        used = used + 3
      end if
    end do
    encoded = buffer(:used)
  end function percent_encode

  pure integer function hex_value(digit)
    character(len=1), intent(in) :: digit
    select case (digit)
    case ('0':'9'); hex_value = iachar(digit) - iachar('0')
    case ('a':'f'); hex_value = iachar(digit) - iachar('a') + 10
    case ('A':'F'); hex_value = iachar(digit) - iachar('A') + 10
    case default; hex_value = -1
    end select
  end function hex_value

end module tendroforge_url
