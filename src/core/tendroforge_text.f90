!> Texto: conversiones, validación UTF-8 y escapes para JSON y HTML.
module tendroforge_text
  use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_f_pointer, c_ptr, c_size_t
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  private
  public :: string_t, to_text, real_text, to_lower, json_string, html_escape, is_valid_utf8, from_c_string, from_c_buffer

  character(len=*), parameter :: HEX = '0123456789ABCDEF'
  character(len=*), parameter :: JSON_REPLACEMENT = '\uFFFD'
  integer, parameter :: MAX_JSON_EXPANSION = 6  !< \uXXXX por cada byte de entrada
  integer, parameter :: MAX_HTML_EXPANSION = 6  !< &quot; por cada byte de entrada

  type :: string_t
    character(len=:), allocatable :: text
  end type string_t

  interface
    integer(c_size_t) function strlen(text) bind(C)
      import :: c_ptr, c_size_t
      type(c_ptr), value :: text
    end function strlen
  end interface

contains

  pure function to_text(number) result(text)
    integer, intent(in) :: number
    character(len=:), allocatable :: text
    character(len=12) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function to_text

  !> La forma decimal más corta que se lee como el mismo número: 0.1 y no 0.10000000000000001.
  !> Vacío si no es finito.
  function real_text(value) result(text)
    real(real64), intent(in) :: value
    character(len=:), allocatable :: text
    character(len=40) :: buffer, layout_text
    real(real64) :: again
    integer :: digits, exponent_at, power, status

    text = ''
    if (.not. ieee_is_finite(value)) return
    do digits = 0, 16
      write (layout_text, '(a,i0,a)') '(es40.', digits, 'e3)'
      write (buffer, layout_text) value
      read (buffer, *, iostat=status) again
      if (status == 0 .and. .not. (again < value .or. again > value)) exit
    end do
    text = trim(adjustl(buffer))
    ! es: "1.5E+000". Con exponentes chicos, mejor en notación corriente.
    exponent_at = index(text, 'E')
    read (text(exponent_at + 1:), *, iostat=status) power
    if (status /= 0 .or. power < -5 .or. power > 15) return
    write (layout_text, '(a,i0,a)') '(f40.', max(min(digits, 16) - power, 0), ')'
    write (buffer, layout_text) value
    text = trim(adjustl(buffer))
    if (text(len(text):) == '.') text = text(:len(text) - 1)
    if (text(1:1) == '.') text = '0'//text
    if (index(text, '-.') == 1) text = '-0'//text(2:)
  end function real_text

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

  !> Literal JSON con comillas. Los bytes que no forman UTF-8 se sustituyen por U+FFFD.
  pure function json_string(text) result(literal)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: literal
    character(len=:), allocatable :: buffer
    integer :: i, code, used
    logical :: valid

    allocate (character(len=MAX_JSON_EXPANSION*len(text) + 2) :: buffer)
    valid = is_valid_utf8(text)
    used = 0
    call append(buffer, used, '"')
    do i = 1, len(text)
      code = ichar(text(i:i))
      if (text(i:i) == '"' .or. text(i:i) == '\') then
        call append(buffer, used, '\'//text(i:i))
      else if (code < 32 .or. code == 127) then
        call append(buffer, used, '\u00'//HEX(code/16 + 1:code/16 + 1)//HEX(mod(code, 16) + 1:mod(code, 16) + 1))
      else if (code > 127 .and. .not. valid) then
        call append(buffer, used, JSON_REPLACEMENT)
      else
        call append(buffer, used, text(i:i))
      end if
    end do
    call append(buffer, used, '"')
    literal = buffer(:used)
  end function json_string

  !> Obligatorio para todo texto ajeno que se inserte en HTML: evita XSS.
  pure function html_escape(text) result(escaped)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: escaped
    character(len=:), allocatable :: buffer
    integer :: i, used

    allocate (character(len=MAX_HTML_EXPANSION*len(text)) :: buffer)
    used = 0
    do i = 1, len(text)
      select case (text(i:i))
      case ('&'); call append(buffer, used, '&amp;')
      case ('<'); call append(buffer, used, '&lt;')
      case ('>'); call append(buffer, used, '&gt;')
      case ('"'); call append(buffer, used, '&quot;')
      case (''''); call append(buffer, used, '&#39;')
      case default; call append(buffer, used, text(i:i))
      end select
    end do
    escaped = buffer(:used)
  end function html_escape

  pure subroutine append(buffer, used, piece)
    character(len=*), intent(inout) :: buffer
    integer, intent(inout) :: used
    character(len=*), intent(in) :: piece
    buffer(used + 1:used + len(piece)) = piece
    used = used + len(piece)
  end subroutine append

  !> Valida según RFC 3629: sin secuencias cortadas, sobrelargas, sustitutos ni valores > U+10FFFF.
  pure logical function is_valid_utf8(text)
    character(len=*), intent(in) :: text
    integer :: i, k, lead, extra, low, high, code

    is_valid_utf8 = .false.
    i = 1
    do while (i <= len(text))
      lead = ichar(text(i:i))
      low = 128   ! rango permitido del segundo byte
      high = 191
      select case (lead)
      case (0:127); extra = 0
      case (194:223); extra = 1
      case (224); extra = 2; low = 160
      case (237); extra = 2; high = 159
      case (225:236, 238:239); extra = 2
      case (240); extra = 3; low = 144
      case (241:243); extra = 3
      case (244); extra = 3; high = 143
      case default; return
      end select
      if (i + extra > len(text)) return
      do k = 1, extra
        code = ichar(text(i + k:i + k))
        if (code < low .or. code > high) return
        low = 128
        high = 191
      end do
      i = i + extra + 1
    end do
    is_valid_utf8 = .true.
  end function is_valid_utf8

  !> Copia una cadena de C terminada en nulo.
  function from_c_string(text) result(copy)
    type(c_ptr), intent(in) :: text
    character(len=:), allocatable :: copy
    if (.not. c_associated(text)) then
      copy = ''
      return
    end if
    copy = from_c_buffer(text, int(strlen(text)))
  end function from_c_string

  !> Copia `length` bytes de memoria de C, que pueden incluir nulos.
  function from_c_buffer(data, length) result(copy)
    type(c_ptr), intent(in) :: data
    integer, intent(in) :: length
    character(len=:), allocatable :: copy
    character(kind=c_char), pointer :: characters(:)
    integer :: i

    allocate (character(len=length) :: copy)
    if (length == 0 .or. .not. c_associated(data)) return
    call c_f_pointer(data, characters, [length])
    do i = 1, length
      copy(i:i) = characters(i)
    end do
  end function from_c_buffer

end module tendroforge_text
