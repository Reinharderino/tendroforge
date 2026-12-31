!> El `.proto` de una entidad: un mensaje `<Tabla>Row` con las columnas que la API expone, listo para que un cliente genere
!> su código con sus propias herramientas. Es solo texto: no hace falta `protoc` para escribirlo.
!>
!> Los números de campo salen de schema.snapshot (`field N`), no de la posición de la columna: una columna nueva toma el
!> siguiente número, y una borrada queda como `reserved`, así que cambiar la tabla no rompe a los clientes ya compilados.
!> Las columnas `hidden` de la entidad no aparecen, como en la API JSON.
module forge_proto
  use forge_schema, only: table_info_t
  use forge_text, only: NL, number_text
  implicit none
  private
  public :: render_proto

contains

  !> `package` es el paquete proto sin versión (`tienda` da `tienda.v1`); `source` es el .f90f, solo para el encabezado.
  subroutine render_proto(package, source, table, hidden, text, message)
    character(len=*), intent(in) :: package, source
    type(table_info_t), intent(in) :: table
    logical, intent(in) :: hidden(:)
    character(len=:), allocatable, intent(out) :: text, message
    character(len=:), allocatable :: fields, reserved, kind, note
    integer :: i, at, status, number
    logical :: timestamps
    character(len=:), allocatable :: kept, rest

    message = ''
    text = ''
    fields = ''
    timestamps = .false.
    do i = 1, size(table%columns)
      if (hidden(i)) cycle
      associate (column => table%columns(i))
        if (column%field < 1) then
          message = 'schema.snapshot no trae números de campo ("'//column%name//'"): corre forge schema'
          return
        end if
        note = ''
        select case (column%kind)
        case ('text'); kind = 'string'
        case ('uuid'); kind = 'string'; note = '  // uuid'
        case ('date'); kind = 'string'; note = '  // fecha ISO 8601'
        case ('decimal'); kind = 'string'; note = '  // '//column%sql_type//', como texto: proto3 no tiene decimal'
        case ('int'); kind = 'int32'
        case ('int64'); kind = 'int64'
        case ('real'); kind = 'double'
        case ('logical'); kind = 'bool'
        case ('timestamp'); kind = 'google.protobuf.Timestamp'; timestamps = .true.
        case default
          fields = fields//'  // '//column%name//': '//column%sql_type//' no tiene equivalente en proto3; se omite'//NL
          cycle
        end select
        fields = fields//'  '//merge('         ', 'optional ', column%not_null)//kind//' '//column%name//' = '// &
                 number_text(column%field)//';'//note//NL
      end associate
    end do

    reserved = ''
    kept = table%reserved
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

    text = '// GENERADO por forge build desde '//source//' y schema.snapshot. No editar: cambia el .f90f o agrega una'//NL// &
           '// migración y corre forge schema. Los números de campo no se reutilizan.'//NL// &
           'syntax = "proto3";'//NL//NL// &
           'package '//package//'.v1;'//NL//NL
    if (timestamps) text = text//'import "google/protobuf/timestamp.proto";'//NL//NL
    text = text//'// Una fila de '//table%name//'.'//NL//'message '//pascal(table%name)//'Row {'//NL//fields
    if (len(reserved) > 0) text = text//'  reserved '//reserved//';'//NL
    text = text//'}'//NL
  end subroutine render_proto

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
