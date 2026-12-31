!> Traduce un archivo .f90f a Fortran. Todo pasa intacto salvo las extensiones, una por módulo:
!>
!> - `entity tabla ... end entity`, que se convierte en un módulo completo (forge_entity);
!> - `q = from(tabla)%where(p => ...)` (forge_query);
!> - `type, json :: nombre` (forge_json_type);
!> - `json(campo=valor, ...)` (forge_json_value);
!> - `handler`, `try call`, `x = request%json()` y sus hermanas (forge_flow);
!> - `x = db%query(...)` y sus hermanas (forge_db);
!> - `interface`, `implements`, `sealed` y `match` (forge_contract), que se comprueban con lo que se sabe
!>   de los tipos del proyecto (forge_types).
!>
!> El significado de cada palabra está en docs/GLOSARIO.md.
!>
!> En un .f90f, `from` está reservado: `a = from(b)` siempre es una consulta.
module forge_transpile
  use forge_contract, only: close_match, is_interface_type, is_match, open_match, scope_t, translate_interface, translate_type
  use forge_db, only: is_db, translate_db
  use forge_entity, only: is_entity, translate_entity
  use forge_modules, only: is_modules, translate_modules
  use forge_flow, only: close_handler, context_t, is_handler, is_request_read, is_try, open_handler, track_context, &
                        translate_request_read, translate_try
  use forge_json_type, only: has_json_type, is_json_type, translate_json_type
  use forge_json_value, only: has_json_value, rewrite_json_values
  use forge_query, only: is_query, translate_query
  use forge_schema, only: schema_t
  use forge_text, only: NL, count_lines, emit, next_statement, next_word, number_text, skip_spaces
  use forge_types, only: project_t
  implicit none
  private
  public :: transpile_text

contains

  !> `error` vuelve vacío si todo fue bien, o con "archivo:línea: mensaje". `header_name` es el nombre
  !> que va en la cabecera del archivo generado (por defecto, `name`); conviene que no dependa del
  !> directorio desde el que se invoca, para que `--check` sea estable. `schema` hace falta solo si hay
  !> un bloque `entity`. Con `markers`, el archivo lleva marcas `# línea "archivo"`: gfortran las
  !> entiende sin -cpp y sus errores señalan la línea del .f90f, que es la que hay que corregir.
  !> `project` son los tipos de todos los archivos; sin él, solo se conocen los de `input`.
  subroutine transpile_text(name, input, output, error, header_name, schema, markers, project, protos, proto_package)
    character(len=*), intent(in) :: name, input
    character(len=:), allocatable, intent(out) :: output, error
    !> Con `proto_package`: un .proto por cada `entity`, como "tabla" NUL "texto" NUL, uno tras otro.
    character(len=:), allocatable, intent(out), optional :: protos
    character(len=*), intent(in), optional :: proto_package
    character(len=:), allocatable :: entity_proto
    character(len=*), intent(in), optional :: header_name
    type(schema_t), intent(in), optional :: schema
    logical, intent(in), optional :: markers
    type(project_t), intent(in), optional, target :: project
    type(project_t), target :: own
    type(project_t), pointer :: known
    type(scope_t) :: scope
    character(len=:), allocatable :: source_name, target_name, code, raw, indent, lhs, rest, generated, message, procedures, &
                                     pending
    type(context_t) :: context
    integer :: position, line_number, first_line, error_line
    logical :: marked, json_types, json_values, in_module, in_type, rewritten

    marked = .false.
    if (present(markers)) marked = markers
    if (present(protos)) protos = ''
    if (present(project)) then
      known => project
    else
      call own%scan(name, input)
      known => own
    end if
    if (present(header_name)) then
      allocate (source_name, source=header_name)  ! con `=`, gfortran cree que podría estar sin asignar
    else
      allocate (source_name, source=name)
    end if
    target_name = source_name(:len(source_name) - 1)  ! .f90f -> .f90
    output = '! GENERADO por forge build desde '//source_name//'. No editar: cambia el .f90f.'//NL
    error = ''
    position = 1
    line_number = 0
    if (marked) output = output//marker(1, source_name)
    call context%reset()
    call scope%reset()
    json_types = has_json_type(input)
    json_values = has_json_value(input)
    pending = ''         ! procedimientos de los type json, a la espera del contains del módulo
    in_module = .false.  ! en la parte de declaraciones de un módulo
    in_type = .false.    ! su contains no es el del módulo
    do while (position <= len(input))
      first_line = line_number + 1
      call next_statement(input, position, line_number, raw, code, indent)
      rewritten = .false.
      if (json_values) then
        call rewrite_json_values(code, generated, rewritten, message)
        if (fails()) return
        if (rewritten) then
          code = generated
          raw = emit(indent, trim(adjustl(code)))
        end if
      end if

      call scope%track(code, known, message, error_line)
      if (len(message) > 0) then
        error = name//':'//number_text(error_line)//': '//message
        return
      end if
      if (is_entity(code)) then
        if (.not. present(schema)) then
          error = name//':'//number_text(first_line)//': un bloque entity necesita schema.snapshot en '// &
                  'este directorio o en uno superior; créalo con forge schema'
          return
        end if
        if (present(protos) .and. present(proto_package)) then
          call translate_entity(input, position, line_number, code, schema, generated, message, error_line, &
                                package=proto_package, source=source_name, proto=entity_proto)
          if (allocated(entity_proto)) protos = protos//entity_proto
        else
          call translate_entity(input, position, line_number, code, schema, generated, message, error_line)
        end if
        if (len(message) > 0) then
          error = name//':'//number_text(error_line)//': '//message
          return
        end if
        call add_generated()
      else if (is_modules(code)) then
        call translate_modules(known, name, code, generated, message)
        if (fails()) return
        call add_generated()
      else if (is_json_type(code)) then
        if (.not. in_module) then
          error = name//':'//number_text(first_line)//': un type json va en la parte de declaraciones de un módulo'
          return
        end if
        call translate_json_type(input, position, line_number, code, indent, generated, procedures, message, error_line)
        if (len(message) > 0) then
          error = name//':'//number_text(error_line)//': '//message
          return
        end if
        pending = pending//procedures
        call add_generated()
      else if (is_interface_type(code)) then
        if (.not. in_module) then
          error = name//':'//number_text(first_line)//': una interfaz va en la parte de declaraciones de un módulo'
          return
        end if
        call translate_interface(input, position, line_number, code, indent, generated, message, error_line)
        if (len(message) > 0) then
          error = name//':'//number_text(error_line)//': '//message
          return
        end if
        call add_generated()
      else if (translate_type(code, indent, generated, message)) then
        if (fails()) return
        raw = generated
        call follow_module()
        if (marked) output = output//marker(line_number + 1, source_name)
      else if (is_match(code)) then
        call open_match(code, indent, first_line, known, scope, generated, message)
        if (fails()) return
        call track_context(code, context)
        call add_at_source()
      else if (close_match(code, indent, known, scope, generated, message, error_line)) then
        if (len(message) > 0) then
          if (error_line == 0) error_line = first_line
          error = name//':'//number_text(error_line)//': '//message
          return
        end if
        call add_at_source()
      else if (is_query(code, lhs, rest)) then
        call translate_query(rest, lhs, indent, generated, message)
        if (fails()) return
        output = output//generated
        if (marked) output = output//marker(line_number + 1, source_name)
      else if (is_handler(code)) then
        call open_handler(code, indent, first_line, context, generated, message)
        if (fails()) return
        call add_generated()
      else if (close_handler(code, indent, context, generated, message)) then
        if (fails()) return
        call add_generated()
      else if (is_try(code)) then
        call translate_try(code, indent, context, generated, message)
        if (fails()) return
        call add_at_source()
      else if (is_db(code)) then
        call translate_db(code, indent, context, generated, message)
        if (fails()) return
        call add_at_source()
      else if (is_request_read(code, context)) then
        call translate_request_read(code, indent, context, generated, message)
        if (fails()) return
        call add_at_source()
      else
        call track_context(code, context)
        if (rewritten) then
          generated = raw
          call add_at_source()
        else
          call follow_module()
        end if
      end if
    end do
    if (len(context%handler) > 0) then
      error = name//':'//number_text(context%handler_line)//': falta end handler '//context%handler
    else if (len(pending) > 0) then
      error = name//':'//number_text(line_number)//': el módulo debe cerrarse con end module'
    else
      call known%check(name, error)
    end if

  contains

    logical function fails()
      fails = len(message) > 0
      if (fails) error = name//':'//number_text(first_line)//': '//message
    end function fails

    !> Código que no existe en el .f90f: sus errores deben señalar el .f90.
    subroutine add_generated()
      if (marked) output = output//marker(count_lines(output) + 2, target_name)
      output = output//generated
      if (marked) output = output//marker(line_number + 1, source_name)
    end subroutine add_generated

    !> Todas las líneas de una sentencia traducida señalan a la original.
    subroutine add_at_source()
      integer :: start, finish
      if (.not. marked) then
        output = output//generated
        return
      end if
      start = 1
      do while (start <= len(generated))
        finish = start + index(generated(start:), NL) - 1
        if (start == 1 .or. index(adjustl(generated(start:finish)), 'call ') == 1) output = output//marker(first_line, source_name)
        output = output//generated(start:finish)
        start = finish + 1
      end do
      output = output//marker(line_number + 1, source_name)
    end subroutine add_at_source

    !> Copia una sentencia corriente, y coloca lo que los type json necesitan en su módulo.
    subroutine follow_module()
      character(len=:), allocatable :: first, second
      integer :: cursor

      cursor = 1
      first = next_word(code, cursor)
      second = ''
      if (first == 'end' .or. first == 'module' .or. first == 'program') second = next_word(code, cursor)
      if (first == 'end' .and. (second == 'module' .or. second == 'submodule')) first = 'endmodule'

      if (first == 'endmodule' .or. first == 'endsubmodule') then
        if (len(pending) > 0) then
          generated = 'contains'//NL//pending
          pending = ''
          call add_generated()
        end if
        in_module = .false.
        output = output//raw
      else if (first == 'contains' .and. in_module .and. .not. in_type) then
        in_module = .false.
        output = output//raw
        if (len(pending) > 0) then
          generated = pending
          pending = ''
          call add_generated()
        end if
      else
        output = output//raw
        if (first == 'submodule' .or. (first == 'module' .and. len(second) > 0 .and. second /= 'procedure' .and. &
            second /= 'subroutine' .and. second /= 'function' .and. second /= 'pure' .and. second /= 'recursive')) then
          in_module = .true.
          in_type = .false.
          call add_imports()
        else if (first == 'program' .and. len(second) > 0) then
          call add_imports()
        else if (first == 'type') then
          call skip_spaces(code, cursor)
          if (cursor <= len(code)) in_type = in_type .or. code(cursor:cursor) /= '('
        else if (first == 'endtype' .or. (first == 'end' .and. second == 'type')) then
          in_type = .false.
        end if
      end if
    end subroutine follow_module

    !> Lo que nombra el código generado. Repetir un `use` que ya está es válido en Fortran.
    subroutine add_imports()
      generated = ''
      if (json_types) generated = '  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, fields_t, to_text'//NL
      if (json_values) generated = generated//'  use tendroforge, only: json_member, json_new'//NL
      if (len(generated) > 0) call add_generated()
    end subroutine add_imports

  end subroutine transpile_text

  function marker(line, file) result(text)
    integer, intent(in) :: line
    character(len=*), intent(in) :: file
    character(len=:), allocatable :: text
    text = '# '//number_text(line)//' "'//file//'"'//NL
  end function marker

end module forge_transpile
