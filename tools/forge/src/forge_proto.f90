!> El `.proto` de una entidad: la fila (`<Tabla>Row`) y, si la entidad lista o muestra, el servicio Connect que las sirve
!> (`<Tabla>Service`, con `List` y `Get`) y sus mensajes. Es solo texto: no hace falta `protoc` para escribirlo, y un cliente
!> genera su código desde él con sus propias herramientas.
!>
!> Los números de campo de la fila salen de schema.snapshot (`field N`), no de la posición de la columna: una columna nueva toma
!> el siguiente número, y una borrada queda como `reserved`, así que cambiar la tabla no rompe a los clientes ya compilados.
!> Las columnas `hidden` no aparecen, como en la API JSON. Los filtros de `List` se numeran desde `3 + número de campo`, para
!> que tampoco cambien cuando se agrega otro filtro.
module forge_proto
  use forge_entity_model, only: entity_t, OP_CREATE, OP_DELETE, OP_LIST, OP_SHOW, OP_UPDATE
    use forge_text, only: NL, number_text
  implicit none
  private
  public :: render_proto, proto_kind, request_kind, pascal, service_name, is_writable, FILTER_BASE, CLEAR_FIELDS_NUMBER

  !> El primer número de campo de un filtro de `List` es FILTER_BASE + el número de campo de su columna.
  integer, parameter :: FILTER_BASE = 3

  !> El campo `clear_fields` de un `Update`: los campos que se dejan en NULL. Alto a propósito, para no chocar con las columnas.
  integer, parameter :: CLEAR_FIELDS_NUMBER = 1000

contains

  !> ¿Puede el cliente escribir la columna `i`? No la clave, ni lo que genera la base, ni lo oculto, ni lo de solo lectura. Es el
  !> mismo criterio del REST: el alta y el cambio de Connect aceptan exactamente los mismos campos.
  pure logical function is_writable(entity, i)
    type(entity_t), intent(in) :: entity
    integer, intent(in) :: i
    associate (column => entity%table%columns(i))
      is_writable = column%kind /= '' .and. i /= entity%key .and. .not. column%generated .and. .not. entity%hidden(i) .and. &
                    .not. entity%read_only(i)
    end associate
  end function is_writable

  !> El tipo protobuf de una columna: `string`, `int32`, `int64`, `bool`, `double` o `timestamp`; vacío si no tiene equivalente.
  pure function proto_kind(column_kind) result(kind)
    character(len=*), intent(in) :: column_kind
    character(len=:), allocatable :: kind
    select case (column_kind)
    case ('text', 'uuid', 'date', 'decimal'); kind = 'string'
    case ('int'); kind = 'int32'
    case ('int64'); kind = 'int64'
    case ('real'); kind = 'double'
    case ('logical'); kind = 'bool'
    case ('timestamp'); kind = 'timestamp'
    case default; kind = ''
    end select
  end function proto_kind

  !> Como `proto_kind`, para un campo de una petición: un timestamp se filtra como texto ISO 8601.
  pure function request_kind(column_kind) result(kind)
    character(len=*), intent(in) :: column_kind
    character(len=:), allocatable :: kind
    kind = proto_kind(column_kind)
    if (kind == 'timestamp') kind = 'string'
  end function request_kind

  !> `productos` -> `ProductosService`.
  function service_name(table) result(name)
    character(len=*), intent(in) :: table
    character(len=:), allocatable :: name
    name = pascal(table)//'Service'
  end function service_name

  !> `package` es el paquete proto sin versión (`tienda` da `tienda.v1`); `source` es el .f90f, solo para el encabezado.
  subroutine render_proto(package, source, entity, text, message)
    character(len=*), intent(in) :: package, source
    type(entity_t), intent(in) :: entity
    character(len=:), allocatable, intent(out) :: text, message
    character(len=:), allocatable :: fields, reserved, kind, note, kept, rest, row, services
    integer :: i, at, status, number
    logical :: timestamps

    message = ''
    text = ''
    fields = ''
    timestamps = .false.
    row = pascal(entity%table%name)//'Row'
    do i = 1, size(entity%table%columns)
      if (entity%hidden(i)) cycle
      associate (column => entity%table%columns(i))
        if (column%field < 1) then
          message = 'schema.snapshot no trae números de campo ("'//column%name//'"): corre forge schema'
          return
        end if
        note = ''
        kind = proto_kind(column%kind)
        select case (column%kind)
        case ('uuid'); note = '  // uuid'
        case ('date'); note = '  // fecha ISO 8601'
        case ('decimal'); note = '  // '//column%sql_type//', como texto: proto3 no tiene decimal'
        case ('timestamp'); timestamps = .true.; kind = 'google.protobuf.Timestamp'
        end select
        if (len(proto_kind(column%kind)) == 0) then
          fields = fields//'  // '//column%name//': '//column%sql_type//' no tiene equivalente en proto3; se omite'//NL
          cycle
        end if
        fields = fields//'  '//merge('         ', 'optional ', column%not_null)//kind//' '//column%name//' = '// &
                 number_text(column%field)//';'//note//NL
      end associate
    end do

    reserved = ''
    kept = entity%table%reserved
    at = 1
    do while (at <= len(kept))
      rest = kept(at:at + index(kept(at:), NL) - 2)
      read (rest, *, iostat=status) number
      if (status == 0) then
        if (len(reserved) > 0) reserved = reserved//', '
        reserved = reserved//number_text(number)
      end if
      at = at + len(rest) + 1
    end do

    call render_service(entity, services, message)
    if (len(message) > 0) return

    text = '// GENERADO por forge build desde '//source//' y schema.snapshot. No editar: cambia el .f90f o agrega una'//NL// &
           '// migración y corre forge schema. Los números de campo no se reutilizan.'//NL// &
           'syntax = "proto3";'//NL//NL// &
           'package '//package//'.v1;'//NL//NL
    if (timestamps) text = text//'import "google/protobuf/timestamp.proto";'//NL//NL
    text = text//'// Una fila de '//entity%table%name//'.'//NL//'message '//row//' {'//NL//fields
    if (len(reserved) > 0) text = text//'  reserved '//reserved//';'//NL
    text = text//'}'//NL//services
  end subroutine render_proto

  !> Los mensajes de petición y respuesta y el servicio, según las operaciones que la entidad declara. Vacío si no lista ni muestra.
  subroutine render_service(entity, text, message)
    type(entity_t), intent(in) :: entity
    character(len=:), allocatable, intent(out) :: text, message
    character(len=:), allocatable :: table, row, key_kind, filters, rpcs
    integer :: i

    text = ''
    message = ''
    table = pascal(entity%table%name)
    row = table//'Row'
    rpcs = ''

    if (entity%operations(OP_SHOW)%declared) then
      key_kind = request_kind(entity%table%columns(entity%key)%kind)
      text = text//NL//'// Pide una fila por su clave.'//NL//'message Get'//table//'Request {'//NL//'  '//key_kind//' '// &
             entity%table%columns(entity%key)%name//' = 1;'//NL//'}'//NL
      rpcs = rpcs//'  // '//access_note(entity, OP_SHOW)//NL//'  rpc Get(Get'//table//'Request) returns ('//row//');'//NL
    end if

    if (entity%operations(OP_LIST)%declared) then
      filters = ''
      do i = 1, size(entity%table%columns)
        if (.not. entity%filtered(i)) cycle
        if (len(request_kind(entity%table%columns(i)%kind)) == 0) cycle
        if (entity%table%columns(i)%name == 'limit' .or. entity%table%columns(i)%name == 'offset' .or. &
            entity%table%columns(i)%name == 'q') then
          message = 'el filtro "'//entity%table%columns(i)%name//'" choca con un campo de la paginación de Connect'
          return
        end if
        filters = filters//'  optional '//request_kind(entity%table%columns(i)%kind)//' '//entity%table%columns(i)%name// &
                  ' = '//number_text(FILTER_BASE + entity%table%columns(i)%field)//';  // filtro por igualdad'//NL
      end do
      text = text//NL//'// Una página de filas, con los filtros y la búsqueda de la entidad.'//NL// &
             'message List'//table//'Request {'//NL//'  int32 limit = 1;   // tamaño de página; 0 es el de la entidad'//NL// &
             '  int32 offset = 2;'//NL
      if (any(entity%searched)) text = text//'  optional string q = 3;  // busca en: '//searched_columns(entity)//NL
      text = text//filters//'}'//NL//NL//'message List'//table//'Response {'//NL//'  repeated '//row//' items = 1;'//NL// &
             '  int32 limit = 2;'//NL//'  int32 offset = 3;'//NL//'  bool has_more = 4;'//NL//'}'//NL
      rpcs = '  // '//access_note(entity, OP_LIST)//NL//'  rpc List(List'//table//'Request) returns (List'//table//'Response);'// &
             NL//rpcs
    end if

    if (entity%operations(OP_CREATE)%declared) then
      text = text//NL//'// Crea una fila. Solo los campos que el cliente puede escribir, con presencia explícita:'//NL// &
             '// un campo que no llega es "no enviado", no "cero".'//NL//'message Create'//table//'Request {'//NL// &
             input_fields(entity)//'}'//NL
      rpcs = rpcs//'  // '//access_note(entity, OP_CREATE)//NL//'  rpc Create(Create'//table//'Request) returns ('//row//');'//NL
    end if

    if (entity%operations(OP_UPDATE)%declared) then
      key_kind = request_kind(entity%table%columns(entity%key)%kind)
      text = text//NL//'// Cambia los campos que llegan. `clear_fields` nombra los que se dejan en NULL'//NL// &
             '// (en JSON, un null hace lo mismo).'//NL//'message Update'//table//'Request {'//NL//'  '//key_kind//' '// &
             entity%table%columns(entity%key)%name//' = '// &
             number_text(entity%table%columns(entity%key)%field)//';  // la clave'//NL//input_fields(entity)// &
             '  repeated string clear_fields = '//number_text(CLEAR_FIELDS_NUMBER)//';'//NL//'}'//NL
      rpcs = rpcs//'  // '//access_note(entity, OP_UPDATE)//NL//'  rpc Update(Update'//table//'Request) returns ('//row//');'//NL
    end if

    if (entity%operations(OP_DELETE)%declared) then
      key_kind = request_kind(entity%table%columns(entity%key)%kind)
      text = text//NL//'// Borra una fila por su clave.'//NL//'message Delete'//table//'Request {'//NL//'  '//key_kind//' '// &
             entity%table%columns(entity%key)%name//' = 1;'//NL//'}'//NL//NL//'message Delete'//table//'Response {}'//NL
      rpcs = rpcs//'  // '//access_note(entity, OP_DELETE)//NL//'  rpc Delete(Delete'//table//'Request) returns (Delete'//table// &
             'Response);'//NL
    end if

    if (len(rpcs) > 0) text = text//NL//'// Connect unario sobre HTTP/1.1: POST /<paquete>.v1.'//service_name(entity%table%name)// &
                              '/<método>, en application/proto o application/json.'//NL//'service '// &
                              service_name(entity%table%name)//' {'//NL//rpcs//'}'//NL
  end subroutine render_service

  !> Los campos de un mensaje de entrada: las columnas escribibles, con el número de campo de la fila y presencia explícita.
  function input_fields(entity) result(fields)
    type(entity_t), intent(in) :: entity
    character(len=:), allocatable :: fields, kind
    integer :: i

    fields = ''
    do i = 1, size(entity%table%columns)
      if (.not. is_writable(entity, i)) cycle
      kind = proto_kind(entity%table%columns(i)%kind)
      if (len(kind) == 0) cycle
      if (kind == 'timestamp') kind = 'google.protobuf.Timestamp'
      fields = fields//'  optional '//kind//' '//entity%table%columns(i)%name//' = '// &
               number_text(entity%table%columns(i)%field)//';'//NL
    end do
  end function input_fields

  function access_note(entity, operation) result(note)
    type(entity_t), intent(in) :: entity
    integer, intent(in) :: operation
    character(len=:), allocatable :: note
    note = 'acceso: público'
    if (len(entity%operations(operation)%access) > 0) note = 'acceso: '//entity%operations(operation)%access
  end function access_note

  function searched_columns(entity) result(names)
    type(entity_t), intent(in) :: entity
    character(len=:), allocatable :: names
    integer :: i

    names = ''
    do i = 1, size(entity%table%columns)
      if (.not. entity%searched(i)) cycle
      if (len(names) > 0) names = names//', '
      names = names//entity%table%columns(i)%name
    end do
  end function searched_columns

  !> `tipos_de_pago` -> `TiposDePago`.
  function pascal(name) result(camel)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: camel
    integer :: i
    logical :: upper

    camel = ''
    upper = .true.
    do i = 1, len(name)
      if (name(i:i) == '_') then
        upper = .true.
      else if (upper) then
        camel = camel//to_upper(name(i:i))
        upper = .false.
      else
        camel = camel//name(i:i)
      end if
    end do
  end function pascal

  pure function to_upper(letter) result(up)
    character(len=1), intent(in) :: letter
    character(len=1) :: up
    up = letter
    if (letter >= 'a' .and. letter <= 'z') up = achar(iachar(letter) - 32)
  end function to_upper

end module forge_proto
