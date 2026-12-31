! GENERADO por forge build desde piezas.f90f. No editar: cambia el .f90f.
# 1 "piezas.f90f"
!> Clave entera de 32 bits, y una tabla sin nada opcional.
# 5 "piezas.f90"
module piezas_entity
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      read_page, to_text, pair_list_t, cell, entity_page, error_response, form_value, link_to, &
      notice_html, pager, action_notice, load_options, option_cell, form_field, input_field, &
      read_entity_form, static_field, entity_error_page, entity_form, json_add, read_key, fail, &
      changes_t, json_t, read_field, read_object, set_value, db_insert, db_delete
  use tendroforge, only: connect_decode, connect_fail, connect_add, pb_writer_t, CONTENT_JSON, &
      CONTENT_PROTO, pair_list_t, to_text, connect_rest_body, connect_inner_request
  implicit none
  private
  public :: piezas, piezas_t, piezas_row_t, init_piezas, register_piezas

  !> La tabla, para consultas: from(piezas)%where(p => p%id == ...)
  type, extends(table_t) :: piezas_t
    type(column_t) :: id
    type(column_t) :: gadget_id
  end type piezas_t

  !> Una fila. Un campo sin asignar es NULL.
  type :: piezas_row_t
    integer, allocatable :: id
    character(len=:), allocatable :: gadget_id
  end type piezas_row_t

  type(piezas_t), save :: piezas
  logical, save :: ready = .false.

contains

  !> Prepara la tabla para usarla en consultas. Se puede llamar más de una vez.
  subroutine init_piezas()
    if (ready) return
    call piezas%init('piezas')
    piezas%id = piezas%column('id')
    piezas%gadget_id = piezas%column('gadget_id')
    ready = .true.
  end subroutine init_piezas

  subroutine register_piezas(app)
    type(app_t), intent(inout) :: app
    call init_piezas()
    call app%get('/piezas', list_rows, summary='Lista piezas.')
    call app%get('/piezas/{id}', show_row, summary='Muestra una fila de piezas.')
    call app%post('/piezas', create_row, summary='Crea una fila de piezas.')
    call app%delete('/piezas/{id}', delete_row, summary='Borra una fila de piezas.')
    call app%get('/ver/piezas', list_page, summary='Página: lista de piezas.')
    call app%get('/ver/piezas/nuevo', new_page, summary='Página: formulario de alta.')
    call app%post('/ver/piezas/nuevo', new_submit, summary='Página: guarda el alta.')
    call app%get('/ver/piezas/{id}/borrar', delete_page, summary='Página: confirma el borrado.')
    call app%post('/ver/piezas/{id}/borrar', delete_submit, summary='Página: borra.')
    call app%post('/tendroforge.v1.PiezasService/List', connect_list, &
        summary='Connect: lista piezas.')
    call app%post('/tendroforge.v1.PiezasService/Get', connect_get, &
        summary='Connect: muestra una fila de piezas.')
    call app%post('/tendroforge.v1.PiezasService/Create', connect_create, &
        summary='Connect: crea una fila de piezas.')
    call app%post('/tendroforge.v1.PiezasService/Delete', connect_delete, &
        summary='Connect: borra una fila de piezas.')
  end subroutine register_piezas

  subroutine list_rows(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(piezas_row_t) :: row
    character(len=:), allocatable :: items
    integer :: limit, offset, i

    call fetch_rows(request, result, limit, offset, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    items = ''
    do i = 1, min(result%rows(), limit)
      call load_row(result, i, row)
      if (i > 1) items = items//','
      items = items//row_json(row)
    end do
    call response%json('{"items":['//items//'],"limit":'//to_text(limit)// &
        ',"offset":'//to_text(offset)// ',"has_more":'//trim(merge('true ', 'false', result%rows() &
        > limit))//'}')
  end subroutine list_rows

  subroutine show_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(piezas_row_t) :: row
    integer :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call response%json(row_json(row))
  end subroutine show_row

  subroutine create_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(piezas_row_t) :: row
    logical :: seen(1)
    character(len=:), allocatable :: id

    call read_object(request, 'gadget_id', body, error)
    call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call insert_row(row, seen, id, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call response%add_header('Location', '/piezas/'//id)
    call response%json(row_json(row), 201)
  end subroutine create_row

  subroutine delete_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call remove_row(key, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    response%status = 204
  end subroutine delete_row

  subroutine list_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(piezas_row_t) :: row
    type(pair_list_t) :: values
    type(pair_list_t) :: options1
    logical :: complete1
    character(len=:), allocatable :: html, items, message
    integer :: limit, offset, status, i

    call fetch_rows(request, result, limit, offset, error)
    call load_options('gadgets', 'id', 'name', options1, complete1, error)
    status = 200
    message = ''
    if (allocated(error)) call error_response(request, error, status, message)
    html = action_notice(request)//notice_html(message, .false.)
    html = html//'<p>'//link_to('/ver/piezas/nuevo', 'Nuevo')//'</p>'
    if (status == 200) then
      items = ''
      do i = 1, min(result%rows(), limit)
        call load_row(result, i, row)
        values = row_values(row)
        items = items//'<tr>'
        items = items//cell(row%id)
        items = items//option_cell(options1, values, 'gadget_id')
        items = items//'<td>'
        items = items//link_to('/ver/piezas/'//values%get('id')//'/borrar', 'Borrar')
        items = items//'</td>'
        items = items//'</tr>'
      end do
      if (result%rows() == 0) then
        html = html//'<p>No hay registros.</p>'
      else
        html = html//'<div class="scroll"><table><thead><tr>'
        html = html//'<th>Id</th>'
        html = html//'<th>Gadget</th>'
        html = html//'<th></th>'
        html = html//'</tr></thead><tbody>'//items//'</tbody></table></div>'
      end if
      html = html//pager(request, '/ver/piezas', limit, offset, result%rows() > limit)
    end if
    call entity_page(request, response, 'Piezas', html, status)
  end subroutine list_page

  subroutine new_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: values
    call show_form(request, response, values, .true., '', 200)
  end subroutine new_page

  subroutine new_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(pair_list_t) :: form
    type(piezas_row_t) :: row
    logical :: seen(1)
    character(len=:), allocatable :: id, message
    integer :: status

    call read_entity_form(request, form, error)
    call read_form_row(form, row, seen, error)
    if (.not. allocated(error)) call insert_row(row, seen, id, error)
    if (allocated(error)) then
      call error_response(request, error, status, message)
      call show_form(request, response, form, .true., message, status)
      return
    end if
    call response%redirect('/ver/piezas?aviso=creado')
  end subroutine new_submit

  !> Pide confirmación: un enlace nunca borra.
  subroutine delete_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(piezas_row_t) :: row
    type(pair_list_t) :: values
    integer :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Piezas', '/ver/piezas', error)
      return
    end if
    values = row_values(row)
    call entity_page(request, response, 'Piezas', &
        '<p>¿Borrar este registro? No se puede deshacer.</p>'// static_field(values, 'id', 'Id')// &
        entity_form(request, '/ver/piezas/'//request%param('id')//'/borrar', '', 'Borrar')// &
        '<p>'//link_to('/ver/piezas', 'Cancelar')//'</p>')
  end subroutine delete_page

  subroutine delete_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call remove_row(key, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Piezas', '/ver/piezas', error)
      return
    end if
    call response%redirect('/ver/piezas?aviso=borrado')
  end subroutine delete_submit

  subroutine show_form(request, response, values, creating, message, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t), intent(in) :: values
    logical, intent(in) :: creating
    character(len=*), intent(in) :: message
    integer, intent(in) :: status
    type(error_t), allocatable :: error
    type(pair_list_t) :: options1
    logical :: complete1
    character(len=:), allocatable :: html

    call load_options('gadgets', 'id', 'name', options1, complete1, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Piezas', '/ver/piezas', error)
      return
    end if
    html = ''
    html = html//input_field(values, 'gadget_id', 'Gadget', trim(merge('choice', 'text  ', &
        complete1)), required=.true., options=options1)
    if (creating) then
      html = entity_form(request, '/ver/piezas/nuevo', html, 'Crear')
    else
      html = entity_form(request, '/ver/piezas/'//request%param('id'), html, 'Guardar')
      html = html//static_field(values, 'id', 'Id')
      html = html//'<p>'//link_to('/ver/piezas/'//request%param('id')//'/borrar', 'Borrar')//'</p>'
    end if
    html = notice_html(message, .false.)//html//'<p>'//link_to('/ver/piezas', &
        'Volver a la lista')//'</p>'
    call entity_page(request, response, 'Piezas', html, status)
  end subroutine show_form

  !> Como read_row, desde un formulario HTML: vacío es NULL.
  subroutine read_form_row(form, row, seen, error)
    type(pair_list_t), intent(in) :: form
    type(piezas_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call form_field(form, 'gadget_id', 'Gadget', row%gadget_id, seen(1), error, not_null=.true., &
        optional=.false.)
  end subroutine read_form_row

  !> Los campos visibles de la fila como textos, para mostrarlos o editarlos.
  function row_values(row) result(values)
    type(piezas_row_t), intent(in) :: row
    type(pair_list_t) :: values
    call form_value(values, 'id', row%id)
    call form_value(values, 'gadget_id', row%gadget_id)
  end function row_values

  !> Las filas que piden los filtros y la página de la URL, y una más si hay otra página.
  subroutine fetch_rows(request, result, limit, offset, error)
    type(request_t), intent(in) :: request
    type(result_t), intent(out) :: result
    integer, intent(out) :: limit, offset
    type(error_t), allocatable, intent(inout) :: error
    type(query_t) :: query

    call read_page(request, 20, 100, limit, offset, error)
    if (allocated(error)) return
    call query%from(piezas)
    call query%select(piezas%id, piezas%gadget_id)
    call query%order_by(piezas%id)
    call query%limit(limit + 1)
    call query%offset(offset)
    call db_fetch(query, result, error)
  end subroutine fetch_rows

  !> Guarda una fila nueva, con sus reglas. `row` vuelve como quedó en la base.
  subroutine insert_row(row, seen, id, error)
    type(piezas_row_t), intent(inout) :: row
    logical, intent(in) :: seen(:)
    character(len=:), allocatable, intent(out) :: id
    type(error_t), allocatable, intent(inout) :: error
    type(changes_t) :: changes
    type(result_t) :: result

    id = ''
    if (allocated(error)) return
    if (seen(1)) call set_value(changes, piezas%gadget_id, row%gadget_id)
    if (changes%count() == 0) then
      call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')
    else
      call db_insert(piezas, changes, error, returning=piezas%id, result=result)
    end if
    if (.not. allocated(error)) then
      id = result%as_text(1, 'id')
      call find_row(result%as_int(1, 'id'), row, error)
    end if
    if (allocated(error)) return
  end subroutine insert_row

  subroutine remove_row(key, error)
    integer, intent(in) :: key
    type(error_t), allocatable, intent(inout) :: error
    integer :: affected

    if (.not. allocated(error)) then
      call db_delete(piezas, piezas%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
    end if
    if (allocated(error)) return
  end subroutine remove_row

  !> Lee los campos que el cliente puede escribir. Al crear exige los obligatorios.
  subroutine read_row(body, row, seen, creating, error)
    type(json_t), intent(in) :: body
    type(piezas_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    logical, intent(in) :: creating
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call read_field(body, 'gadget_id', row%gadget_id, seen(1), error, required=creating, &
        not_null=.true.)
  end subroutine read_row

  subroutine find_row(key, row, error)
    integer, intent(in) :: key
    type(piezas_row_t), intent(inout) :: row
    type(error_t), allocatable, intent(out) :: error
    type(query_t) :: query
    type(result_t) :: result
    call query%from(piezas)
    call query%select(piezas%id, piezas%gadget_id)
    call query%where(piezas%id == key)
    call db_fetch(query, result, error)
    if (allocated(error)) return
    if (result%rows() == 0) then
      call fail(error, 'entity.not_found', 'El recurso no existe')
    else
      call load_row(result, 1, row)
    end if
  end subroutine find_row

  subroutine load_row(result, i, row)
    type(result_t), intent(in) :: result
    integer, intent(in) :: i
    type(piezas_row_t), intent(inout) :: row
    call load_value(result, i, 'id', row%id)
    call load_value(result, i, 'gadget_id', row%gadget_id)
  end subroutine load_row

  function row_json(row) result(json)
    type(piezas_row_t), intent(in) :: row
    character(len=:), allocatable :: json
    json = ''
    call json_add(json, 'id', row%id)
    call json_add(json, 'gadget_id', row%gadget_id)
    json = '{'//json//'}'
  end function row_json

  !> Connect `List`: el mismo `fetch_rows` del REST, con los filtros del mensaje.
  subroutine connect_list(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=6), parameter :: field_names(2) = [character(len=6) :: 'limit', 'offset']
    integer, parameter :: field_numbers(2) = [1, 2]
    character(len=9), parameter :: field_kinds(2) = [character(len=9) :: 'int32', 'int32']
    type(request_t) :: inner
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(piezas_row_t) :: row
    type(pb_writer_t) :: message
    character(len=:), allocatable :: items
    logical :: binary
    integer :: limit, offset, i

    call connect_decode(request, field_names, field_numbers, field_kinds, values, binary, error)
    if (.not. allocated(error)) then
      inner = request
      do i = 1, values%count()
        call inner%query%add(values%name_at(i), values%value_at(i))
      end do
      call fetch_rows(inner, result, limit, offset, error)
    end if
    if (allocated(error)) then
      call connect_fail(request, response, error)
      return
    end if
    if (binary) then
      do i = 1, min(result%rows(), limit)
        call load_row(result, i, row)
        call message%message(1, row_proto(row))
      end do
      call message%int32(2, limit)
      call message%int32(3, offset)
      call message%bool(4, result%rows() > limit)
      call response%bytes(CONTENT_PROTO, message%contents())
    else
      items = ''
      do i = 1, min(result%rows(), limit)
        call load_row(result, i, row)
        if (i > 1) items = items//','
        items = items//row_connect_json(row)
      end do
      call response%bytes(CONTENT_JSON, '{"items":['//items//'],"limit":'//to_text(limit)// &
          ',"offset":'//to_text(offset)// ',"has_more":'//trim(merge('true ', 'false', &
          result%rows() > limit))//'}')
    end if
  end subroutine connect_list

  !> Connect `Get`: el mismo `find_row` del REST. La clave llega en el mensaje.
  subroutine connect_get(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=2), parameter :: field_names(1) = [character(len=2) :: 'id']
    integer, parameter :: field_numbers(1) = [1]
    character(len=9), parameter :: field_kinds(1) = [character(len=9) :: 'int32']
    type(request_t) :: inner
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(piezas_row_t) :: row
    integer :: key
    logical :: binary

    call connect_decode(request, field_names, field_numbers, field_kinds, values, binary, error)
    if (.not. allocated(error)) then
      inner = request
      if (values%has('id')) call inner%params%add('id', values%get('id'))
      call read_key(inner, key, error)
    end if
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call connect_fail(request, response, error)
      return
    end if
    call connect_reply(response, binary, row)
  end subroutine connect_get

  !> Connect `Create`: el mensaje entra por el mismo `read_row` e `insert_row` del REST.
  subroutine connect_create(incoming, response)
    type(request_t), intent(in) :: incoming
    type(response_t), intent(inout) :: response
    character(len=9), parameter :: field_names(1) = [character(len=9) :: 'gadget_id']
    integer, parameter :: field_numbers(1) = [2]
    character(len=9), parameter :: field_kinds(1) = [character(len=9) :: 'string']
    type(request_t) :: request
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(piezas_row_t) :: row
    logical :: seen(1), binary
    character(len=:), allocatable :: id, rest

    call connect_rest_body(incoming, field_names, field_numbers, field_kinds, rest, binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'POST', rest)
      call read_object(request, 'gadget_id', body, error)
    end if
    if (.not. allocated(error)) call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call insert_row(row, seen, id, error)
    if (allocated(error)) then
      call connect_fail(incoming, response, error)
      return
    end if
    call connect_reply(response, binary, row)
  end subroutine connect_create

  !> Connect `Delete`: la clave llega en el mensaje; la respuesta es un mensaje vacío.
  subroutine connect_delete(incoming, response)
    type(request_t), intent(in) :: incoming
    type(response_t), intent(inout) :: response
    character(len=2), parameter :: key_names(1) = [character(len=2) :: 'id']
    integer, parameter :: key_numbers(1) = [1]
    character(len=9), parameter :: key_kinds(1) = [character(len=9) :: 'int32']
    type(request_t) :: request
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    integer :: key
    logical :: binary

    call connect_decode(incoming, key_names, key_numbers, key_kinds, values, binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'DELETE', '', values%get('id'))
      call read_key(request, key, error)
    end if
    if (.not. allocated(error)) call remove_row(key, error)
    if (allocated(error)) then
      call connect_fail(incoming, response, error)
      return
    end if
    if (binary) then
      call response%bytes(CONTENT_PROTO, '')
    else
      call response%bytes(CONTENT_JSON, '{}')
    end if
  end subroutine connect_delete

  subroutine connect_reply(response, binary, row)
    type(response_t), intent(inout) :: response
    logical, intent(in) :: binary
    type(piezas_row_t), intent(in) :: row
    if (binary) then
      call response%bytes(CONTENT_PROTO, row_proto(row))
    else
      call response%bytes(CONTENT_JSON, row_connect_json(row))
    end if
  end subroutine connect_reply

  !> La fila como mensaje protobuf. Un campo sin asignar (NULL) no se escribe.
  function row_proto(row) result(bytes)
    type(piezas_row_t), intent(in) :: row
    character(len=:), allocatable :: bytes
    type(pb_writer_t) :: message

    if (allocated(row%id)) call message%int32(1, row%id)
    if (allocated(row%gadget_id)) call message%string(2, row%gadget_id)
    bytes = message%contents()
  end function row_proto

  !> La fila como proto3-JSON: los enteros de 64 bits van como texto y lo que es NULL se omite.
  function row_connect_json(row) result(json)
    type(piezas_row_t), intent(in) :: row
    character(len=:), allocatable :: json

    json = ''
    call connect_add(json, 'id', row%id)
    call connect_add(json, 'gadget_id', row%gadget_id)
    json = '{'//json//'}'
  end function row_connect_json

end module piezas_entity
# 11 "piezas.f90f"
