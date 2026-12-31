!> Los números de campo del snapshot y el .proto que sale de ellos.
program test_proto
  use forge_proto, only: render_proto
  use forge_schema, only: number_snapshot, parse_schema, schema_t
  use forge_text, only: NL
  implicit none

  integer :: passed = 0, failed = 0

  call numbers()
  call rendering()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine numbers()
    character(len=*), parameter :: HEAD = '# GENERADO'//NL//'version 1'//NL//NL
    character(len=:), allocatable :: first, again, grown, shrunk, back, old_style, error
    character(len=*), parameter :: V1 = HEAD//'table notas'//NL//'  column id bigint not_null generated primary_key'//NL// &
      '  column titulo varchar(40) not_null'//NL//'  column texto text'//NL
    type(schema_t) :: schema

    first = number_snapshot(V1, '')
    call record('sin snapshot previo: 1, 2, 3', index(first, 'primary_key field 1') > 0 .and. &
                index(first, 'not_null field 2') > 0 .and. index(first, 'column texto text field 3') > 0, first)
    again = number_snapshot(V1, first)
    call record('es idempotente', again == first, again)

    grown = number_snapshot(HEAD//'table notas'//NL//'  column id bigint not_null generated primary_key'//NL// &
                            '  column creada timestamptz not_null'//NL//'  column titulo varchar(40) not_null'//NL// &
                            '  column texto text'//NL, first)
    call record('una columna nueva toma el siguiente número', &
                index(grown, 'column creada timestamptz not_null field 4') > 0, grown)
    call record('las que ya existían conservan el suyo', index(grown, 'column titulo varchar(40) not_null field 2') > 0 .and. &
                index(grown, 'column texto text field 3') > 0, grown)

    shrunk = number_snapshot(HEAD//'table notas'//NL//'  column id bigint not_null generated primary_key'//NL// &
                             '  column texto text'//NL, grown)
    call record('una columna borrada queda reservada', index(shrunk, 'reserved 2 titulo') > 0 .and. &
                index(shrunk, 'reserved 4 creada') > 0, shrunk)
    call record('las demás siguen con su número', index(shrunk, 'column texto text field 3') > 0, shrunk)
    back = number_snapshot(HEAD//'table notas'//NL//'  column id bigint not_null generated primary_key'//NL// &
                           '  column texto text'//NL//'  column titulo varchar(40) not_null'//NL, shrunk)
    call record('una columna que vuelve no reutiliza el número viejo', &
                index(back, 'column titulo varchar(40) not_null field 5') > 0, back)
    call record('lo reservado se conserva', index(back, 'reserved 2 titulo') > 0 .and. index(back, 'reserved 4 creada') > 0, back)
    call record('aplicarla de nuevo da lo mismo', number_snapshot(HEAD//'table notas'//NL// &
                '  column id bigint not_null generated primary_key'//NL//'  column texto text'//NL// &
                '  column titulo varchar(40) not_null'//NL, back) == back, '')

    old_style = HEAD//'table notas'//NL//'  column id bigint'//NL//'  column titulo text'//NL
    call record('un snapshot sin números cuenta por posición', index(number_snapshot(HEAD//'table notas'//NL// &
                '  column id bigint'//NL//'  column titulo text'//NL//'  column extra text'//NL, old_style), &
                'column extra text field 3') > 0, '')

    call parse_schema(back, schema, error)
    call record('el snapshot numerado se lee', len(error) == 0, error)
    if (len(error) == 0) then
      call record('field llega a la columna', schema%tables(1)%columns(3)%field == 5, '')
      call record('reserved llega a la tabla', index(schema%tables(1)%reserved, '2 titulo') > 0, schema%tables(1)%reserved)
    end if
    call parse_schema(HEAD//'table t'//NL//'  column a bigint field 0'//NL, schema, error)
    call record('field 0 es un error', index(error, 'field') > 0, error)
  end subroutine numbers

  subroutine rendering()
    character(len=*), parameter :: SNAPSHOT = 'version 1'//NL//NL//'table tipos_de_pago'//NL// &
      '  column id bigint not_null generated primary_key field 1'//NL//'  column nombre varchar(40) not_null field 2'//NL// &
      '  column monto numeric(12,2) field 3'//NL//'  column creado timestamptz not_null default field 4'//NL// &
      '  column interno text field 5'//NL//'  column cuando date not_null field 6'//NL// &
      '  column activo boolean not_null field 7'//NL//'  column cuota integer field 8'//NL// &
      '  column peso real not_null field 9'//NL//'  column raro bytea field 10'//NL// &
      '  reserved 11 viejo'//NL//'  reserved 12 otro'//NL
    type(schema_t) :: schema
    character(len=:), allocatable :: error, text, message
    logical :: hidden(10)

    call parse_schema(SNAPSHOT, schema, error)
    call record('snapshot de prueba', len(error) == 0, error)
    if (len(error) > 0) return
    hidden = .false.
    hidden(5) = .true.
    call render_proto('tienda', 'pagos.f90f', schema%tables(1), hidden, text, message)
    call record('se genera', len(message) == 0, message)
    call record('encabezado y paquete', index(text, 'syntax = "proto3";') > 0 .and. index(text, 'package tienda.v1;') > 0 .and. &
                index(text, 'desde pagos.f90f') > 0, text)
    call record('mensaje en PascalCase', index(text, 'message TiposDePagoRow {') > 0, text)
    call record('lo que admite nulo es optional', index(text, 'optional string monto = 3;') > 0, text)
    call record('lo obligatorio no lo es', index(text, '         string nombre = 2;') > 0 .or. &
                index(text, '  string nombre = 2;') > 0, text)
    call record('bigint es int64', index(text, 'int64 id = 1;') > 0, text)
    call record('timestamptz usa Timestamp y su import', index(text, 'google.protobuf.Timestamp creado = 4;') > 0 .and. &
                index(text, 'import "google/protobuf/timestamp.proto";') > 0, text)
    call record('una columna hidden no sale', index(text, 'interno') == 0, text)
    call record('date, boolean, integer, real', index(text, 'string cuando = 6;') > 0 .and. &
                index(text, 'bool activo = 7;') > 0 .and. index(text, 'optional int32 cuota = 8;') > 0 .and. &
                index(text, 'double peso = 9;') > 0, text)
    call record('un tipo sin equivalente se avisa y se omite', index(text, 'raro: bytea no tiene equivalente') > 0 .and. &
                index(text, ' raro = 10;') == 0, text)
    call record('los números borrados quedan reservados', index(text, 'reserved 11, 12;') > 0, text)

    call parse_schema('version 1'//NL//'table t'//NL//'  column a bigint'//NL, schema, error)
    call render_proto('x', 'y.f90f', schema%tables(1), [.false.], text, message)
    call record('sin números de campo, avisa cómo arreglarlo', index(message, 'forge schema') > 0, message)

    call parse_schema('version 1'//NL//'table t'//NL//'  column a text field 1'//NL, schema, error)
    call render_proto('x', 'y.f90f', schema%tables(1), [.false.], text, message)
    call record('sin timestamp no hay import', index(text, 'import') == 0, text)
  end subroutine rendering

  subroutine record(name, ok, detail)
    character(len=*), intent(in) :: name, detail
    logical, intent(in) :: ok
    if (ok) then
      passed = passed + 1
    else
      failed = failed + 1
      write (*, '(a)') 'FALLA  '//name//' | '//detail
    end if
  end subroutine record

end program test_proto
