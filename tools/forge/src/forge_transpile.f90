!> Traduce un archivo .f90f a Fortran. Todo pasa intacto salvo dos extensiones:
!>
!> - las consultas, `q = from(tabla)%where(p => ...)` (forge_query);
!> - los bloques `entity tabla ... end entity`, que se convierten en un módulo completo a partir de
!>   `schema.snapshot` (forge_entity).
!>
!> El significado de cada palabra está en docs/GLOSARIO.md.
!>
!> En un .f90f, `from` está reservado: `a = from(b)` siempre es una consulta.
module forge_transpile
  use forge_entity, only: is_entity, translate_entity
  use forge_query, only: is_query, translate_query
  use forge_schema, only: schema_t
  use forge_text, only: NL, count_lines, next_statement, number_text
  implicit none
  private
  public :: transpile_text

contains

  !> `error` vuelve vacío si todo fue bien, o con "archivo:línea: mensaje". `header_name` es el nombre
  !> que va en la cabecera del archivo generado (por defecto, `name`); conviene que no dependa del
  !> directorio desde el que se invoca, para que `--check` sea estable. `schema` hace falta solo si hay
  !> un bloque `entity`. Con `markers`, el archivo lleva marcas `# línea "archivo"`: gfortran las
  !> entiende sin -cpp y sus errores señalan la línea del .f90f, que es la que hay que corregir.
  subroutine transpile_text(name, input, output, error, header_name, schema, markers)
    character(len=*), intent(in) :: name, input
    character(len=:), allocatable, intent(out) :: output, error
    character(len=*), intent(in), optional :: header_name
    type(schema_t), intent(in), optional :: schema
    logical, intent(in), optional :: markers
    character(len=:), allocatable :: source_name, target_name, code, raw, indent, lhs, rest, generated, message
    integer :: position, line_number, first_line, error_line
    logical :: marked

    marked = .false.
    if (present(markers)) marked = markers
    source_name = name
    if (present(header_name)) source_name = header_name
    target_name = source_name(:len(source_name) - 1)  ! .f90f -> .f90
    output = '! GENERADO por forge build desde '//source_name//'. No editar: cambia el .f90f.'//NL
    error = ''
    position = 1
    line_number = 0
    if (marked) output = output//marker(1, source_name)
    do while (position <= len(input))
      first_line = line_number + 1
      call next_statement(input, position, line_number, raw, code, indent)

      if (is_entity(code)) then
        if (.not. present(schema)) then
          error = name//':'//number_text(first_line)//': un bloque entity necesita schema.snapshot en '// &
                  'este directorio o en uno superior; créalo con forge schema'
          return
        end if
        call translate_entity(input, position, line_number, code, schema, generated, message, error_line)
        if (len(message) > 0) then
          error = name//':'//number_text(error_line)//': '//message
          return
        end if
        ! Este código no existe en el .f90f: sus errores deben señalar el .f90.
        if (marked) output = output//marker(count_lines(output) + 2, target_name)
        output = output//generated
        if (marked) output = output//marker(line_number + 1, source_name)
      else if (is_query(code, lhs, rest)) then
        call translate_query(rest, lhs, indent, generated, message)
        if (len(message) > 0) then
          error = name//':'//number_text(first_line)//': '//message
          return
        end if
        output = output//generated
        if (marked) output = output//marker(line_number + 1, source_name)
      else
        output = output//raw
      end if
    end do
  end subroutine transpile_text

  function marker(line, file) result(text)
    integer, intent(in) :: line
    character(len=*), intent(in) :: file
    character(len=:), allocatable :: text
    text = '# '//number_text(line)//' "'//file//'"'//NL
  end function marker

end module forge_transpile
