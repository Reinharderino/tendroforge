!> El códec protobuf contra los ejemplos de la documentación oficial (protobuf.dev, "Encoding") y contra fechas calculadas con
!> date(1): comparar con mi propio codificador sería circular.
program test_protobuf
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use checks, only: check, check_text, finish
  use tendroforge_protobuf, only: pb_reader_t, pb_writer_t, parse_iso_timestamp, WIRE_FIXED64, WIRE_LENGTH, WIRE_VARINT
  implicit none

  call test_writing()
  call test_reading()
  call test_timestamps()
  call finish()

contains

  !> "08 96 01" a sus bytes.
  function hex(text) result(bytes)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: bytes
    integer :: i, value

    bytes = ''
    i = 1
    do while (i + 1 <= len(text))
      if (text(i:i) == ' ') then
        i = i + 1
        cycle
      end if
      read (text(i:i + 1), '(z2)') value
      bytes = bytes//char(value)
      i = i + 2
    end do
  end function hex

  subroutine test_writing()
    type(pb_writer_t) :: w, inner, outer

    call w%int32(1, 150)
    call check_text('Test1 { a = 150 } -> 08 96 01', w%contents(), hex('08 96 01'))

    w = pb_writer_t()
    call w%int64(1, 1_int64)
    call check_text('varint 1', w%contents(), hex('08 01'))
    w = pb_writer_t()
    call w%int64(1, 300_int64)
    call check_text('varint 300 -> AC 02', w%contents(), hex('08 ac 02'))

    w = pb_writer_t()
    call w%string(2, 'testing')
    call check_text('Test2 { b = "testing" }', w%contents(), hex('12 07 74 65 73 74 69 6e 67'))

    call inner%int32(1, 150)
    call outer%message(3, inner%contents())
    call check_text('Test3 { c = Test1 { a = 150 } } -> 1a 03 08 96 01', outer%contents(), hex('1a 03 08 96 01'))

    w = pb_writer_t()
    call w%int64(1, -1_int64)
    call check_text('un negativo ocupa 10 bytes', w%contents(), hex('08 ff ff ff ff ff ff ff ff ff 01'))
    w = pb_writer_t()
    call w%int32(1, -1)
    call check_text('un int32 negativo se extiende a 64 bits', w%contents(), hex('08 ff ff ff ff ff ff ff ff ff 01'))
    w = pb_writer_t()
    call w%int64(1, huge(1_int64))
    call check_text('el mayor int64', w%contents(), hex('08 ff ff ff ff ff ff ff ff 7f'))

    w = pb_writer_t()
    call w%bool(1, .true.)
    call check_text('bool verdadero', w%contents(), hex('08 01'))
    w = pb_writer_t()
    call w%bool(1, .false.)
    call check_text('bool falso, escrito aunque sea el valor por defecto', w%contents(), hex('08 00'))

    w = pb_writer_t()
    call w%double(1, 1.0_real64)
    call check_text('double 1.0 (fixed64, little endian)', w%contents(), hex('09 00 00 00 00 00 00 f0 3f'))
    w = pb_writer_t()
    call w%double(2, -2.5_real64)
    call check_text('double -2.5', w%contents(), hex('11 00 00 00 00 00 00 04 c0'))

    w = pb_writer_t()
    call w%string(1, '')
    call check_text('un texto vacío lleva su largo 0', w%contents(), hex('0a 00'))
    w = pb_writer_t()
    call w%int64(16, 1_int64)
    call check_text('un número de campo mayor a 15 usa dos bytes de etiqueta', w%contents(), hex('80 01 01'))
    w = pb_writer_t()
    call check_text('un mensaje vacío', w%contents(), '')
  end subroutine test_writing

  subroutine test_reading()
    type(pb_reader_t) :: r
    integer :: number, wire
    logical :: ok
    integer(int64) :: value
    character(len=:), allocatable :: text
    real(real64) :: real_value

    call r%init(hex('08 96 01 12 07 74 65 73 74 69 6e 67'))
    call r%next(number, wire, ok)
    call check('primer campo: número 1, varint', ok .and. number == 1 .and. wire == WIRE_VARINT)
    call r%read_varint(value, ok)
    call check('vale 150', ok .and. value == 150)
    call r%next(number, wire, ok)
    call check('segundo campo: número 2, longitud', ok .and. number == 2 .and. wire == WIRE_LENGTH)
    call r%read_bytes(text, ok)
    call check_text('vale "testing"', text, 'testing')
    call r%next(number, wire, ok)
    call check('al final del mensaje no hay más campos', .not. ok)

    call r%init(hex('08 ff ff ff ff ff ff ff ff ff 01'))
    call r%next(number, wire, ok)
    call r%read_varint(value, ok)
    call check('lee un negativo de 10 bytes', ok .and. value == -1_int64)
    call r%init(hex('08 ff ff ff ff ff ff ff ff 7f'))
    call r%next(number, wire, ok)
    call r%read_varint(value, ok)
    call check('lee el mayor int64', ok .and. value == huge(1_int64))

    call r%init(hex('09 00 00 00 00 00 00 f0 3f'))
    call r%next(number, wire, ok)
    call check('campo fixed64', ok .and. wire == WIRE_FIXED64)
    call r%read_double(real_value, ok)
    call check('lee 1.0', ok .and. abs(real_value - 1.0_real64) < 1.0e-12_real64)

    ! Un campo desconocido se salta y el siguiente se lee: compatibilidad hacia adelante.
    call r%init(hex('10 05 1a 03 61 62 63 21 00 00 00 00 00 00 00 00 08 07'))
    call r%next(number, wire, ok)
    call r%skip(wire, ok)
    call check('salta un varint', ok .and. number == 2)
    call r%next(number, wire, ok)
    call r%skip(wire, ok)
    call check('salta un texto', ok .and. number == 3)
    call r%next(number, wire, ok)
    call r%skip(wire, ok)
    call check('salta un fixed64', ok .and. number == 4)
    call r%next(number, wire, ok)
    call r%read_varint(value, ok)
    call check('y llega al campo conocido', ok .and. number == 1 .and. value == 7)

    ! Entradas rotas: nunca leen fuera del mensaje.
    call r%init(hex('12 07 74 65 73'))
    call r%next(number, wire, ok)
    call r%read_bytes(text, ok)
    call check('un texto cortado se rechaza', .not. ok)
    call r%init(hex('12 ff ff ff ff ff ff ff ff 7f 00'))
    call r%next(number, wire, ok)
    call r%read_bytes(text, ok)
    call check('un largo enorme se rechaza', .not. ok)
    call r%init(hex('08 96'))
    call r%next(number, wire, ok)
    call r%read_varint(value, ok)
    call check('un varint cortado se rechaza', .not. ok)
    call r%init(hex('08 80 80 80 80 80 80 80 80 80 80 80 01'))
    call r%next(number, wire, ok)
    call r%read_varint(value, ok)
    call check('un varint de más de 10 bytes se rechaza', .not. ok)
    call r%init(hex('0b 00'))
    call r%next(number, wire, ok)
    call check('un tipo de cable que no existe (3) se rechaza', .not. ok)
    call r%init(hex('00 01'))
    call r%next(number, wire, ok)
    call check('el campo 0 no existe', .not. ok)
    call r%init(hex('09 00 00'))
    call r%next(number, wire, ok)
    call r%read_double(real_value, ok)
    call check('un double cortado se rechaza', .not. ok)
  end subroutine test_reading

  subroutine test_timestamps()
    call expect('2026-12-31T19:57:47Z', 1798747067_int64, 0)
    call expect('2000-02-29T12:00:00Z', 951825600_int64, 0)
    call expect('1969-12-31T23:59:59Z', -1_int64, 0)
    call expect('2038-01-19T03:14:08Z', 2147483648_int64, 0)
    call expect('9999-12-31T23:59:59Z', 253402300799_int64, 0)
    call expect('1900-03-01T00:00:00Z', -2203891200_int64, 0)
    call expect('2024-02-29T00:00:00Z', 1709164800_int64, 0)
    call expect('1970-01-01T00:00:00Z', 0_int64, 0)
    call expect('2026-12-31T19:57:47.123456Z', 1798747067_int64, 123456000)
    call expect('2026-12-31T19:57:47.5Z', 1798747067_int64, 500000000)
    call expect('2026-12-31 19:57:47.000001+00', 1798747067_int64, 1000)
    call expect('2026-12-31T19:57:47.123456789012Z', 1798747067_int64, 123456789)

    call reject('')
    call reject('mañana')
    call reject('2026-13-01T00:00:00Z')
    call reject('2026-12-32T00:00:00Z')
    call reject('2026-12-31T25:00:00Z')
    call reject('2026/12/31 19:57:47')
    call reject('2026-12-31')
  end subroutine test_timestamps

  subroutine expect(iso, seconds, nanos)
    character(len=*), intent(in) :: iso
    integer(int64), intent(in) :: seconds
    integer, intent(in) :: nanos
    integer(int64) :: got
    integer :: got_nanos
    logical :: ok

    call parse_iso_timestamp(iso, got, got_nanos, ok)
    call check(iso//' -> '//itoa(seconds), ok .and. got == seconds .and. got_nanos == nanos)
  end subroutine expect

  subroutine reject(iso)
    character(len=*), intent(in) :: iso
    integer(int64) :: got
    integer :: got_nanos
    logical :: ok

    call parse_iso_timestamp(iso, got, got_nanos, ok)
    call check('se rechaza "'//iso//'"', .not. ok)
  end subroutine reject

  function itoa(number) result(text)
    integer(int64), intent(in) :: number
    character(len=:), allocatable :: text
    character(len=24) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function itoa

end program test_protobuf
