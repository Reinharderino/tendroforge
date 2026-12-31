! GENERADO por forge build desde categorias.f90f. No editar: cambia el .f90f.
# 1 "categorias.f90f"
!> CRUD de categorías: API y páginas, sin reglas propias.
# 5 "categorias.f90"
module categorias_entity
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      read_page, to_text, pair_list_t, cell, entity_page, error_response, form_value, link_to, &
      notice_html, pager, action_notice, has_permission, filter_field, form_field, input_field, &
      read_entity_form, static_field, entity_error_page, entity_form, read_filter, ilike, &
      like_pattern, operator(.or.), json_add, read_key, fail, changes_t, json_t, read_field, &
      read_object, set_value, db_insert, db_update, db_delete, audit
  use tendroforge, only: connect_decode, connect_fail, connect_add, pb_writer_t, CONTENT_JSON, &
      CONTENT_PROTO, pair_list_t, to_text, connect_rest_body, connect_inner_request
  implicit none
  private
  public :: categorias, categorias_t, categorias_row_t, init_categorias, register_categorias

  !> La tabla, para consultas: from(categorias)%where(p => p%id == ...)
  type, extends(table_t) :: categorias_t
    type(column_t) :: id
    type(column_t) :: nombre
  end type categorias_t

  !> Una fila. Un campo sin asignar es NULL.
  type :: categorias_row_t
    integer(int64), allocatable :: id
    character(len=:), allocatable :: nombre
  end type categorias_row_t

  type(categorias_t), save :: categorias
  logical, save :: ready = .false.

contains

  !> Prepara la tabla para usarla en consultas. Se puede llamar más de una vez.
  subroutine init_categorias()
    if (ready) return
    call categorias%init('categorias')
    categorias%id = categorias%column('id')
    categorias%nombre = categorias%column('nombre')
    ready = .true.
  end subroutine init_categorias

  subroutine register_categorias(app)
    type(app_t), intent(inout) :: app
    call init_categorias()
    call app%get('/api/categorias', list_rows, permission='catalogo.ver', &
        summary='Lista categorias.')
    call app%get('/api/categorias/{id}', show_row, permission='catalogo.ver', &
        summary='Muestra una fila de categorias.')
    call app%post('/api/categorias', create_row, permission='catalogo.editar', &
        summary='Crea una fila de categorias.')
    call app%patch('/api/categorias/{id}', update_row, permission='catalogo.editar', &
        summary='Cambia los campos enviados de una fila de categorias.')
    call app%delete('/api/categorias/{id}', delete_row, permission='catalogo.editar', &
        summary='Borra una fila de categorias.')
    call app%get('/categorias', list_page, permission='catalogo.ver', &
        summary='Página: lista de categorias.')
    call app%get('/categorias/nuevo', new_page, permission='catalogo.editar', &
        summary='Página: formulario de alta.')
    call app%post('/categorias/nuevo', new_submit, permission='catalogo.editar', &
        summary='Página: guarda el alta.')
    call app%get('/categorias/{id}', edit_page, permission='catalogo.editar', &
        summary='Página: formulario de edición.')
    call app%post('/categorias/{id}', edit_submit, permission='catalogo.editar', &
        summary='Página: guarda los cambios.')
    call app%get('/categorias/{id}/borrar', delete_page, permission='catalogo.editar', &
        summary='Página: confirma el borrado.')
    call app%post('/categorias/{id}/borrar', delete_submit, permission='catalogo.editar', &
        summary='Página: borra.')
    call app%post('/hola.v1.CategoriasService/List', connect_list, permission='catalogo.ver', &
        summary='Connect: lista categorias.')
    call app%post('/hola.v1.CategoriasService/Get', connect_get, permission='catalogo.ver', &
        summary='Connect: muestra una fila de categorias.')
    call app%post('/hola.v1.CategoriasService/Create', connect_create, &
        permission='catalogo.editar', summary='Connect: crea una fila de categorias.')
    call app%post('/hola.v1.CategoriasService/Update', connect_update, &
        permission='catalogo.editar', summary='Connect: cambia una fila de categorias.')
    call app%post('/hola.v1.CategoriasService/Delete', connect_delete, &
        permission='catalogo.editar', summary='Connect: borra una fila de categorias.')
  end subroutine register_categorias

  subroutine list_rows(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(categorias_row_t) :: row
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
    type(categorias_row_t) :: row
    integer(int64) :: key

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
    type(categorias_row_t) :: row
    logical :: seen(1)
    character(len=:), allocatable :: id

    call read_object(request, 'nombre', body, error)
    call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call insert_row(request, row, seen, id, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call response%add_header('Location', '/api/categorias/'//id)
    call response%json(row_json(row), 201)
  end subroutine create_row

  !> Solo cambia los campos que llegan; un null los deja en NULL.
  subroutine update_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(categorias_row_t) :: input, row
    logical :: seen(1)
    integer(int64) :: key

    call read_key(request, key, error)
    call read_object(request, 'nombre', body, error)
    call read_row(body, input, seen, .false., error)
    if (.not. allocated(error)) call change_row(request, key, input, seen, row, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call response%json(row_json(row))
  end subroutine update_row

  subroutine delete_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call remove_row(request, key, error)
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
    type(categorias_row_t) :: row
    type(pair_list_t) :: values
    character(len=:), allocatable :: html, items, message
    integer :: limit, offset, status, i

    call fetch_rows(request, result, limit, offset, error)
    status = 200
    message = ''
    if (allocated(error)) call error_response(request, error, status, message)
    html = action_notice(request)//notice_html(message, .false.)
    if (has_permission(request, 'catalogo.editar')) html = &
        html//'<p>'//link_to('/categorias/nuevo', 'Nuevo')//'</p>'
    html = html//'<form method="get" action="/categorias" class="grid filters">'
    html = html//filter_field(request, 'q', 'Buscar', 'text')
    html = html//'<button class="plain">Filtrar</button></form>'
    if (status == 200) then
      items = ''
      do i = 1, min(result%rows(), limit)
        call load_row(result, i, row)
        values = row_values(row)
        items = items//'<tr>'
        items = items//cell(row%id)
        items = items//cell(row%nombre)
        items = items//'<td>'
        if (has_permission(request, 'catalogo.editar')) items = &
            items//link_to('/categorias/'//values%get('id'), 'Editar')//' '
        if (has_permission(request, 'catalogo.editar')) items = &
            items//link_to('/categorias/'//values%get('id')//'/borrar', 'Borrar')
        items = items//'</td>'
        items = items//'</tr>'
      end do
      if (result%rows() == 0) then
        html = html//'<p>No hay registros.</p>'
      else
        html = html//'<div class="scroll"><table><thead><tr>'
        html = html//'<th>Id</th>'
        html = html//'<th>Nombre</th>'
        html = html//'<th></th>'
        html = html//'</tr></thead><tbody>'//items//'</tbody></table></div>'
      end if
      html = html//pager(request, '/categorias', limit, offset, result%rows() > limit)
    end if
    call entity_page(request, response, 'Categorías', html, status)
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
    type(categorias_row_t) :: row
    logical :: seen(1)
    character(len=:), allocatable :: id, message
    integer :: status

    call read_entity_form(request, form, error)
    call read_form_row(form, row, seen, error)
    if (.not. allocated(error)) call insert_row(request, row, seen, id, error)
    if (allocated(error)) then
      call error_response(request, error, status, message)
      call show_form(request, response, form, .true., message, status)
      return
    end if
    call response%redirect('/categorias?aviso=creado')
  end subroutine new_submit

  subroutine edit_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(categorias_row_t) :: row
    integer(int64) :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Categorías', '/categorias', error)
      return
    end if
    call show_form(request, response, row_values(row), .false., '', 200)
  end subroutine edit_page

  subroutine edit_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(pair_list_t) :: form
    type(categorias_row_t) :: input, row
    logical :: seen(1)
    character(len=:), allocatable :: message
    integer :: status
    integer(int64) :: key

    call read_key(request, key, error)
    call read_entity_form(request, form, error)
    call read_form_row(form, input, seen, error)
    if (.not. allocated(error)) call change_row(request, key, input, seen, row, error)
    if (allocated(error)) then
      if (error%code == 'entity.not_found') then
        call entity_error_page(request, response, 'Categorías', '/categorias', error)
        return
      end if
      call error_response(request, error, status, message)
      call show_form(request, response, form, .false., message, status)
      return
    end if
    call response%redirect('/categorias?aviso=guardado')
  end subroutine edit_submit

  !> Pide confirmación: un enlace nunca borra.
  subroutine delete_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(categorias_row_t) :: row
    type(pair_list_t) :: values
    integer(int64) :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Categorías', '/categorias', error)
      return
    end if
    values = row_values(row)
    call entity_page(request, response, 'Categorías', &
        '<p>¿Borrar este registro? No se puede deshacer.</p>'// static_field(values, 'nombre', &
        'Nombre')// entity_form(request, '/categorias/'//request%param('id')//'/borrar', '', &
        'Borrar')// '<p>'//link_to('/categorias', 'Cancelar')//'</p>')
  end subroutine delete_page

  subroutine delete_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call remove_row(request, key, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Categorías', '/categorias', error)
      return
    end if
    call response%redirect('/categorias?aviso=borrado')
  end subroutine delete_submit

  subroutine show_form(request, response, values, creating, message, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t), intent(in) :: values
    logical, intent(in) :: creating
    character(len=*), intent(in) :: message
    integer, intent(in) :: status
    character(len=:), allocatable :: html

    html = ''
    html = html//input_field(values, 'nombre', 'Nombre', 'text', required=.true., max_length=60)
    if (creating) then
      html = entity_form(request, '/categorias/nuevo', html, 'Crear')
    else
      html = entity_form(request, '/categorias/'//request%param('id'), html, 'Guardar')
      html = html//static_field(values, 'id', 'Id')
      if (has_permission(request, 'catalogo.editar')) html = &
          html//'<p>'//link_to('/categorias/'//request%param('id')//'/borrar', 'Borrar')//'</p>'
    end if
    html = notice_html(message, .false.)//html//'<p>'//link_to('/categorias', &
        'Volver a la lista')//'</p>'
    call entity_page(request, response, 'Categorías', html, status)
  end subroutine show_form

  !> Como read_row, desde un formulario HTML: vacío es NULL.
  subroutine read_form_row(form, row, seen, error)
    type(pair_list_t), intent(in) :: form
    type(categorias_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call form_field(form, 'nombre', 'Nombre', row%nombre, seen(1), error, not_null=.true., &
        optional=.false., max_length=60)
  end subroutine read_form_row

  !> Los campos visibles de la fila como textos, para mostrarlos o editarlos.
  function row_values(row) result(values)
    type(categorias_row_t), intent(in) :: row
    type(pair_list_t) :: values
    call form_value(values, 'id', row%id)
    call form_value(values, 'nombre', row%nombre)
  end function row_values

  !> Las filas que piden los filtros y la página de la URL, y una más si hay otra página.
  subroutine fetch_rows(request, result, limit, offset, error)
    type(request_t), intent(in) :: request
    type(result_t), intent(out) :: result
    integer, intent(out) :: limit, offset
    type(error_t), allocatable, intent(inout) :: error
    type(query_t) :: query
    character(len=:), allocatable :: search_text

    call read_page(request, 20, 100, limit, offset, error)
    call read_filter(request, 'q', search_text, error)
    if (allocated(error)) return
    call query%from(categorias)
    call query%select(categorias%id, categorias%nombre)
    if (allocated(search_text)) call query%where(ilike(categorias%nombre, &
        like_pattern(search_text)))
    call query%order_by(categorias%nombre)
    call query%order_by(categorias%id)
    call query%limit(limit + 1)
    call query%offset(offset)
    call db_fetch(query, result, error)
  end subroutine fetch_rows

  !> Guarda una fila nueva, con sus reglas. `row` vuelve como quedó en la base.
  subroutine insert_row(request, row, seen, id, error)
    type(request_t), intent(in) :: request
    type(categorias_row_t), intent(inout) :: row
    logical, intent(in) :: seen(:)
    character(len=:), allocatable, intent(out) :: id
    type(error_t), allocatable, intent(inout) :: error
    type(changes_t) :: changes
    type(result_t) :: result

    id = ''
    if (allocated(error)) return
    if (seen(1)) call set_value(changes, categorias%nombre, row%nombre)
    if (changes%count() == 0) then
      call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')
    else
      call db_insert(categorias, changes, error, returning=categorias%id, result=result)
    end if
    if (.not. allocated(error)) then
      id = result%as_text(1, 'id')
      call find_row(result%as_int64(1, 'id'), row, error)
    end if
    if (allocated(error)) return
    call audit(request, 'categorias.creado', 'categorias', id)
  end subroutine insert_row

  !> Aplica a la fila los campos vistos de `input`, con sus reglas.
  !> `row` vuelve como quedó en la base.
  subroutine change_row(request, key, input, seen, row, error)
    type(request_t), intent(in) :: request
    integer(int64), intent(in) :: key
    type(categorias_row_t), intent(inout) :: input
    logical, intent(in) :: seen(:)
    type(categorias_row_t), intent(out) :: row
    type(error_t), allocatable, intent(inout) :: error
    type(changes_t) :: changes
    integer :: affected

    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) return
    if (seen(1)) call move_alloc(input%nombre, row%nombre)
    if (seen(1)) call set_value(changes, categorias%nombre, row%nombre)
    if (changes%count() > 0) then
      call db_update(categorias, changes, categorias%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
      if (.not. allocated(error)) call find_row(key, row, error)
    end if
    if (allocated(error)) return
    if (changes%count() > 0) then
      call audit(request, 'categorias.modificado', 'categorias', request%param('id'))
    end if
  end subroutine change_row

  subroutine remove_row(request, key, error)
    type(request_t), intent(in) :: request
    integer(int64), intent(in) :: key
    type(error_t), allocatable, intent(inout) :: error
    integer :: affected

    if (.not. allocated(error)) then
      call db_delete(categorias, categorias%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
    end if
    if (allocated(error)) return
    call audit(request, 'categorias.borrado', 'categorias', request%param('id'))
  end subroutine remove_row

  !> Lee los campos que el cliente puede escribir. Al crear exige los obligatorios.
  subroutine read_row(body, row, seen, creating, error)
    type(json_t), intent(in) :: body
    type(categorias_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    logical, intent(in) :: creating
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call read_field(body, 'nombre', row%nombre, seen(1), error, required=creating, not_null=.true., &
        max_length=60)
  end subroutine read_row

  subroutine find_row(key, row, error)
    integer(int64), intent(in) :: key
    type(categorias_row_t), intent(inout) :: row
    type(error_t), allocatable, intent(out) :: error
    type(query_t) :: query
    type(result_t) :: result
    call query%from(categorias)
    call query%select(categorias%id, categorias%nombre)
    call query%where(categorias%id == key)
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
    type(categorias_row_t), intent(inout) :: row
    call load_value(result, i, 'id', row%id)
    call load_value(result, i, 'nombre', row%nombre)
  end subroutine load_row

  function row_json(row) result(json)
    type(categorias_row_t), intent(in) :: row
    character(len=:), allocatable :: json
    json = ''
    call json_add(json, 'id', row%id)
    call json_add(json, 'nombre', row%nombre)
    json = '{'//json//'}'
  end function row_json

  !> Connect `List`: el mismo `fetch_rows` del REST, con los filtros del mensaje.
  subroutine connect_list(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=6), parameter :: field_names(3) = [character(len=6) :: 'limit', 'offset', 'q']
    integer, parameter :: field_numbers(3) = [1, 2, 3]
    character(len=9), parameter :: field_kinds(3) = [character(len=9) :: 'int32', 'int32', 'string']
    type(request_t) :: inner
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(categorias_row_t) :: row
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
    character(len=9), parameter :: field_kinds(1) = [character(len=9) :: 'int64']
    type(request_t) :: inner
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(categorias_row_t) :: row
    integer(int64) :: key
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
    character(len=6), parameter :: field_names(1) = [character(len=6) :: 'nombre']
    integer, parameter :: field_numbers(1) = [2]
    character(len=9), parameter :: field_kinds(1) = [character(len=9) :: 'string']
    type(request_t) :: request
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(categorias_row_t) :: row
    logical :: seen(1), binary
    character(len=:), allocatable :: id, rest

    call connect_rest_body(incoming, field_names, field_numbers, field_kinds, rest, binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'POST', rest)
      call read_object(request, 'nombre', body, error)
    end if
    if (.not. allocated(error)) call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call insert_row(request, row, seen, id, error)
    if (allocated(error)) then
      call connect_fail(incoming, response, error)
      return
    end if
    call connect_reply(response, binary, row)
  end subroutine connect_create

  !> Connect `Update`: lo que llega se cambia; `clear_fields` (o un null) deja un campo en NULL.
  subroutine connect_update(incoming, response)
    type(request_t), intent(in) :: incoming
    type(response_t), intent(inout) :: response
    character(len=12), parameter :: field_names(2) = [character(len=12) :: 'nombre', 'clear_fields']
    integer, parameter :: field_numbers(2) = [2, 1000]
    character(len=9), parameter :: field_kinds(2) = [character(len=9) :: 'string', 'strings']
    character(len=2), parameter :: key_names(1) = [character(len=2) :: 'id']
    integer, parameter :: key_numbers(1) = [1]
    character(len=9), parameter :: key_kinds(1) = [character(len=9) :: 'int64']
    type(request_t) :: request
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(categorias_row_t) :: input, row
    logical :: seen(1), binary
    character(len=:), allocatable :: rest
    integer(int64) :: key

    call connect_decode(incoming, key_names, key_numbers, key_kinds, values, binary, error)
    if (.not. allocated(error)) call connect_rest_body(incoming, field_names, field_numbers, &
        field_kinds, rest, &
      binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'PATCH', rest, values%get('id'))
      call read_key(request, key, error)
    end if
    if (.not. allocated(error)) call read_object(request, 'nombre', body, error)
    if (.not. allocated(error)) call read_row(body, input, seen, .false., error)
    if (.not. allocated(error)) call change_row(request, key, input, seen, row, error)
    if (allocated(error)) then
      call connect_fail(incoming, response, error)
      return
    end if
    call connect_reply(response, binary, row)
  end subroutine connect_update

  !> Connect `Delete`: la clave llega en el mensaje; la respuesta es un mensaje vacío.
  subroutine connect_delete(incoming, response)
    type(request_t), intent(in) :: incoming
    type(response_t), intent(inout) :: response
    character(len=2), parameter :: key_names(1) = [character(len=2) :: 'id']
    integer, parameter :: key_numbers(1) = [1]
    character(len=9), parameter :: key_kinds(1) = [character(len=9) :: 'int64']
    type(request_t) :: request
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    integer(int64) :: key
    logical :: binary

    call connect_decode(incoming, key_names, key_numbers, key_kinds, values, binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'DELETE', '', values%get('id'))
      call read_key(request, key, error)
    end if
    if (.not. allocated(error)) call remove_row(request, key, error)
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
    type(categorias_row_t), intent(in) :: row
    if (binary) then
      call response%bytes(CONTENT_PROTO, row_proto(row))
    else
      call response%bytes(CONTENT_JSON, row_connect_json(row))
    end if
  end subroutine connect_reply

  !> La fila como mensaje protobuf. Un campo sin asignar (NULL) no se escribe.
  function row_proto(row) result(bytes)
    type(categorias_row_t), intent(in) :: row
    character(len=:), allocatable :: bytes
    type(pb_writer_t) :: message

    if (allocated(row%id)) call message%int64(1, row%id)
    if (allocated(row%nombre)) call message%string(2, row%nombre)
    bytes = message%contents()
  end function row_proto

  !> La fila como proto3-JSON: los enteros de 64 bits van como texto y lo que es NULL se omite.
  function row_connect_json(row) result(json)
    type(categorias_row_t), intent(in) :: row
    character(len=:), allocatable :: json

    json = ''
    call connect_add(json, 'id', row%id)
    call connect_add(json, 'nombre', row%nombre)
    json = '{'//json//'}'
  end function row_connect_json

end module categorias_entity
# 15 "categorias.f90f"
