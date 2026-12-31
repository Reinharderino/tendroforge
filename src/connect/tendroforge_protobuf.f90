!> El formato binario de protobuf, lo justo para las entidades: varints, enteros de 32 y 64 bits, booleanos, `double`, textos,
!> mensajes anidados y `google.protobuf.Timestamp`. Sin `protoc` ni dependencias: es un formato corto.
!>
!> Un mensaje es una secuencia de campos `(número << 3 | tipo de cable)` y su valor. El lector recorre los campos y entrega los
!> que conoce; los que no, se saltan, como pide la compatibilidad hacia adelante de protobuf.
module tendroforge_protobuf
  use, intrinsic :: iso_fortran_env, only: int64, real64
  implicit none
  private
  public :: pb_writer_t, pb_reader_t, WIRE_VARINT, WIRE_FIXED64, WIRE_LENGTH, WIRE_FIXED32
  public :: parse_iso_timestamp, format_iso_timestamp, read_timestamp

  integer, parameter :: WIRE_VARINT = 0, WIRE_FIXED64 = 1, WIRE_LENGTH = 2, WIRE_FIXED32 = 5
  integer, parameter :: MAX_VARINT_BYTES = 10

  !> Escribe un mensaje. Un campo ausente simplemente no se llama: así se codifica un `optional` sin valor.
  type :: pb_writer_t
    private
    character(len=:), allocatable :: buffer
  contains
    procedure :: int64 => write_int64
    procedure :: int32 => write_int32
    procedure :: bool => write_bool
    procedure :: double => write_double
    procedure :: string => write_string
    procedure :: message => write_message
    procedure :: timestamp => write_timestamp
    procedure :: contents
    procedure, private :: varint
    procedure, private :: tag
  end type pb_writer_t

  !> Lee un mensaje campo a campo: `next` avanza, y según `wire` se llama a `read_varint`, `read_double` o `read_bytes`
  !> (si el campo no interesa, `skip`).
  type :: pb_reader_t
    private
    character(len=:), allocatable :: data
    integer :: position = 1
  contains
    procedure :: init => reader_init
    procedure :: next
    procedure :: read_varint
    procedure :: read_double
    procedure :: read_bytes
    procedure :: skip
    procedure :: at_end
  end type pb_reader_t

contains

  ! ---- escritura ----

  function contents(self) result(bytes)
    class(pb_writer_t), intent(in) :: self
    character(len=:), allocatable :: bytes
    bytes = ''
    if (allocated(self%buffer)) bytes = self%buffer
  end function contents

  !> 7 bits por byte, el menos significativo primero; el bit alto indica que sigue otro. Un negativo ocupa 10 bytes.
  subroutine varint(self, value)
    class(pb_writer_t), intent(inout) :: self
    integer(int64), intent(in) :: value
    integer(int64) :: rest
    character(len=MAX_VARINT_BYTES) :: bytes
    integer :: used

    if (.not. allocated(self%buffer)) self%buffer = ''
    rest = value
    used = 0
    do
      used = used + 1
      if (ishft(rest, -7) == 0) then          ! desplazamiento lógico: un negativo sigue hasta el bit 63
        bytes(used:used) = char(int(iand(rest, 127_int64)))
        exit
      end if
      bytes(used:used) = char(int(ior(iand(rest, 127_int64), 128_int64)))
      rest = ishft(rest, -7)
    end do
    self%buffer = self%buffer//bytes(:used)
  end subroutine varint

  subroutine tag(self, number, wire)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number, wire
    call self%varint(ior(ishft(int(number, int64), 3), int(wire, int64)))
  end subroutine tag

  subroutine write_int64(self, number, value)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number
    integer(int64), intent(in) :: value
    call self%tag(number, WIRE_VARINT)
    call self%varint(value)
  end subroutine write_int64

  !> Un `int32` negativo se extiende a 64 bits, como lo hace protobuf.
  subroutine write_int32(self, number, value)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number, value
    call self%int64(number, int(value, int64))
  end subroutine write_int32

  subroutine write_bool(self, number, value)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number
    logical, intent(in) :: value
    call self%int64(number, merge(1_int64, 0_int64, value))
  end subroutine write_bool

  !> IEEE 754 de 64 bits, el byte menos significativo primero.
  subroutine write_double(self, number, value)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number
    real(real64), intent(in) :: value
    integer(int64) :: bits
    character(len=8) :: bytes
    integer :: i

    bits = transfer(value, bits)
    do i = 1, 8
      bytes(i:i) = char(int(iand(ishft(bits, -8*(i - 1)), 255_int64)))
    end do
    call self%tag(number, WIRE_FIXED64)
    if (.not. allocated(self%buffer)) self%buffer = ''
    self%buffer = self%buffer//bytes
  end subroutine write_double

  subroutine write_string(self, number, text)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number
    character(len=*), intent(in) :: text
    call self%tag(number, WIRE_LENGTH)
    call self%varint(int(len(text), int64))
    if (.not. allocated(self%buffer)) self%buffer = ''
    self%buffer = self%buffer//text
  end subroutine write_string

  !> Un mensaje anidado es un campo de texto cuyo contenido es otro mensaje ya codificado.
  subroutine write_message(self, number, encoded)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number
    character(len=*), intent(in) :: encoded
    call self%string(number, encoded)
  end subroutine write_message

  !> `google.protobuf.Timestamp`: `seconds` (campo 1, int64) y `nanos` (2, int32) desde 1970 UTC. Recibe
  !> "AAAA-MM-DDTHH:MM:SS[.ffffff]Z". Un texto que no se entiende no escribe nada.
  subroutine write_timestamp(self, number, iso)
    class(pb_writer_t), intent(inout) :: self
    integer, intent(in) :: number
    character(len=*), intent(in) :: iso
    type(pb_writer_t) :: inner
    integer(int64) :: seconds
    integer :: nanos
    logical :: ok

    call parse_iso_timestamp(iso, seconds, nanos, ok)
    if (.not. ok) return
    if (seconds /= 0) call inner%int64(1, seconds)
    if (nanos /= 0) call inner%int32(2, nanos)
    call self%message(number, inner%contents())
  end subroutine write_timestamp

  !> "2026-12-31T19:57:47.123456Z" (o con +00 / +00:00 en lugar de la Z) a segundos y nanosegundos desde 1970.
  pure subroutine parse_iso_timestamp(iso, seconds, nanos, ok)
    character(len=*), intent(in) :: iso
    integer(int64), intent(out) :: seconds
    integer, intent(out) :: nanos
    logical, intent(out) :: ok
    integer :: year, month, day, hour, minute, second, status, cursor, digits
    integer(int64) :: days

    seconds = 0
    nanos = 0
    ok = .false.
    if (len(iso) < 19) return
    if (iso(5:5) /= '-' .or. iso(8:8) /= '-' .or. iso(14:14) /= ':' .or. iso(17:17) /= ':') return
    if (iso(11:11) /= 'T' .and. iso(11:11) /= ' ') return
    read (iso(1:4), '(i4)', iostat=status) year
    if (status /= 0) return
    read (iso(6:7), '(i2)', iostat=status) month
    if (status /= 0) return
    read (iso(9:10), '(i2)', iostat=status) day
    if (status /= 0) return
    read (iso(12:13), '(i2)', iostat=status) hour
    if (status /= 0) return
    read (iso(15:16), '(i2)', iostat=status) minute
    if (status /= 0) return
    read (iso(18:19), '(i2)', iostat=status) second
    if (status /= 0) return
    if (month < 1 .or. month > 12 .or. day < 1 .or. day > 31 .or. hour > 23 .or. minute > 59 .or. second > 60) return

    cursor = 20
    if (cursor <= len(iso)) then
      if (iso(cursor:cursor) == '.') then
        cursor = cursor + 1
        digits = 0
        do while (cursor <= len(iso) .and. digits < 9)
          if (iso(cursor:cursor) < '0' .or. iso(cursor:cursor) > '9') exit
          nanos = nanos*10 + (iachar(iso(cursor:cursor)) - iachar('0'))
          digits = digits + 1
          cursor = cursor + 1
        end do
        do while (digits < 9)
          nanos = nanos*10
          digits = digits + 1
        end do
      end if
    end if
    days = days_from_civil(year, month, day)
    seconds = days*86400_int64 + int(hour, int64)*3600_int64 + int(minute, int64)*60_int64 + int(second, int64)
    ok = .true.
  end subroutine parse_iso_timestamp

  !> Lo inverso de `parse_iso_timestamp`: "AAAA-MM-DDTHH:MM:SS[.ffffff]Z" desde segundos y nanosegundos desde 1970 UTC. Los
  !> nanosegundos se redondean hacia abajo a microsegundos, que es lo que guarda PostgreSQL. `ok` es falso fuera de los años
  !> 1 a 9999 o con nanosegundos fuera de [0, 999999999].
  pure subroutine format_iso_timestamp(seconds, nanos, iso, ok)
    integer(int64), intent(in) :: seconds
    integer, intent(in) :: nanos
    character(len=:), allocatable, intent(out) :: iso
    logical, intent(out) :: ok
    integer(int64) :: days, rest, z, era, doe, yoe, doy, mp
    integer :: year, month, day, hour, minute, second, micros
    character(len=32) :: buffer

    iso = ''
    ok = nanos >= 0 .and. nanos <= 999999999
    if (.not. ok) return
    days = seconds/86400_int64
    rest = seconds - days*86400_int64
    if (rest < 0) then
      rest = rest + 86400_int64
      days = days - 1
    end if
    ! civil_from_days (Howard Hinnant)
    z = days + 719468_int64
    era = merge(z, z - 146096_int64, z >= 0)/146097_int64
    doe = z - era*146097_int64
    yoe = (doe - doe/1460_int64 + doe/36524_int64 - doe/146096_int64)/365_int64
    doy = doe - (365_int64*yoe + yoe/4_int64 - yoe/100_int64)
    mp = (5_int64*doy + 2_int64)/153_int64
    day = int(doy - (153_int64*mp + 2_int64)/5_int64 + 1_int64)
    month = int(merge(mp + 3_int64, mp - 9_int64, mp < 10_int64))
    year = int(yoe + era*400_int64) + merge(1, 0, month <= 2)
    ok = year >= 1 .and. year <= 9999
    if (.not. ok) return
    hour = int(rest/3600_int64)
    minute = int(mod(rest, 3600_int64)/60_int64)
    second = int(mod(rest, 60_int64))
    micros = nanos/1000
    if (micros == 0) then
      write (buffer, '(i4.4,a,i2.2,a,i2.2,a,i2.2,a,i2.2,a,i2.2,a)') year, '-', month, '-', day, 'T', hour, ':', minute, ':', &
        second, 'Z'
    else
      write (buffer, '(i4.4,a,i2.2,a,i2.2,a,i2.2,a,i2.2,a,i2.2,a,i6.6,a)') year, '-', month, '-', day, 'T', hour, ':', &
        minute, ':', &
        second, '.', micros, 'Z'
    end if
    iso = trim(buffer)
  end subroutine format_iso_timestamp

  !> Un `google.protobuf.Timestamp` ya extraído de un campo anidado: `seconds` (1) y `nanos` (2). Cualquier otro campo se ignora.
  subroutine read_timestamp(encoded, seconds, nanos, ok)
    character(len=*), intent(in) :: encoded
    integer(int64), intent(out) :: seconds
    integer, intent(out) :: nanos
    logical, intent(out) :: ok
    type(pb_reader_t) :: reader
    integer(int64) :: value
    integer :: number, wire
    logical :: more

    seconds = 0
    nanos = 0
    ok = .true.
    call reader%init(encoded)
    do
      call reader%next(number, wire, more)
      if (.not. more) then
        ok = reader%at_end()
        return
      end if
      if (number == 1 .and. wire == WIRE_VARINT) then
        call reader%read_varint(seconds, ok)
      else if (number == 2 .and. wire == WIRE_VARINT) then
        call reader%read_varint(value, ok)
        if (ok) ok = value >= 0 .and. value <= 999999999_int64
        nanos = int(value)
      else
        call reader%skip(wire, ok)
      end if
      if (.not. ok) return
    end do
  end subroutine read_timestamp

  !> Días desde 1970-01-01 de una fecha del calendario gregoriano (el algoritmo de Howard Hinnant).
  pure function days_from_civil(year, month, day) result(days)
    integer, intent(in) :: year, month, day
    integer(int64) :: days
    integer(int64) :: y, era, year_of_era, day_of_year, day_of_era

    y = year
    if (month <= 2) y = y - 1
    era = merge(y, y - 399, y >= 0)/400
    year_of_era = y - era*400
    day_of_year = (153*(month + merge(-3, 9, month > 2)) + 2)/5 + day - 1
    day_of_era = year_of_era*365 + year_of_era/4 - year_of_era/100 + day_of_year
    days = era*146097 + day_of_era - 719468
  end function days_from_civil

  ! ---- lectura ----

  subroutine reader_init(self, data)
    class(pb_reader_t), intent(inout) :: self
    character(len=*), intent(in) :: data
    self%data = data
    self%position = 1
  end subroutine reader_init

  !> El siguiente campo. `ok` es falso al terminar el mensaje, o si lo que sigue no es un campo válido.
  subroutine next(self, number, wire, ok)
    class(pb_reader_t), intent(inout) :: self
    integer, intent(out) :: number, wire
    logical, intent(out) :: ok
    integer(int64) :: key

    number = 0
    wire = 0
    ok = .false.
    if (self%position > len(self%data)) return
    call self%read_varint(key, ok)
    if (.not. ok) return
    number = int(ishft(key, -3))
    wire = int(iand(key, 7_int64))
    ok = number >= 1 .and. (wire == WIRE_VARINT .or. wire == WIRE_FIXED64 .or. wire == WIRE_LENGTH .or. wire == WIRE_FIXED32)
  end subroutine next

  !> Un varint de hasta 10 bytes. Más largo, o cortado por el final del mensaje, es un error.
  subroutine read_varint(self, value, ok)
    class(pb_reader_t), intent(inout) :: self
    integer(int64), intent(out) :: value
    logical, intent(out) :: ok
    integer :: shift, code

    value = 0
    ok = .false.
    do shift = 0, 63, 7
      if (self%position > len(self%data)) return
      code = iachar(self%data(self%position:self%position))
      self%position = self%position + 1
      value = ior(value, ishft(int(iand(code, 127), int64), shift))
      if (code < 128) then
        ok = .true.
        return
      end if
    end do
  end subroutine read_varint

  subroutine read_double(self, value, ok)
    class(pb_reader_t), intent(inout) :: self
    real(real64), intent(out) :: value
    logical, intent(out) :: ok
    integer(int64) :: bits
    integer :: i

    value = 0
    ok = self%position + 7 <= len(self%data)
    if (.not. ok) return
    bits = 0
    do i = 1, 8
      bits = ior(bits, ishft(int(iachar(self%data(self%position + i - 1:self%position + i - 1)), int64), 8*(i - 1)))
    end do
    self%position = self%position + 8
    value = transfer(bits, value)
  end subroutine read_double

  !> El contenido de un campo de longitud variable (un texto o un mensaje anidado).
  subroutine read_bytes(self, bytes, ok)
    class(pb_reader_t), intent(inout) :: self
    character(len=:), allocatable, intent(out) :: bytes
    logical, intent(out) :: ok
    integer(int64) :: length

    bytes = ''
    call self%read_varint(length, ok)
    if (.not. ok) return
    ok = length >= 0 .and. length <= len(self%data) - self%position + 1
    if (.not. ok) return
    bytes = self%data(self%position:self%position + int(length) - 1)
    self%position = self%position + int(length)
  end subroutine read_bytes

  logical function at_end(self)
    class(pb_reader_t), intent(in) :: self
    at_end = self%position > len(self%data)
  end function at_end

  !> Salta el valor de un campo que no interesa.
  subroutine skip(self, wire, ok)
    class(pb_reader_t), intent(inout) :: self
    integer, intent(in) :: wire
    logical, intent(out) :: ok
    integer(int64) :: ignored
    character(len=:), allocatable :: ignored_bytes

    select case (wire)
    case (WIRE_VARINT)
      call self%read_varint(ignored, ok)
    case (WIRE_FIXED64)
      ok = self%position + 7 <= len(self%data)
      if (ok) self%position = self%position + 8
    case (WIRE_FIXED32)
      ok = self%position + 3 <= len(self%data)
      if (ok) self%position = self%position + 4
    case (WIRE_LENGTH)
      call self%read_bytes(ignored_bytes, ok)
    case default
      ok = .false.
    end select
  end subroutine skip

end module tendroforge_protobuf
