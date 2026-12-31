! GENERADO por forge build desde gadgets.f90f. No editar: cambia el .f90f.
# 1 "gadgets.f90f"
!> Entidad de prueba: ejerce todas las palabras del bloque entity.
# 5 "gadgets.f90"
module gadgets_entity
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t, AUTHENTICATED
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      load_timestamp, read_page, to_text, pair_list_t, cell, entity_page, error_response, &
      form_value, link_to, notice_html, pager, action_notice, has_permission, filter_field, &
      form_field, input_field, read_entity_form, static_field, entity_error_page, entity_form, &
      read_filter, ilike, like_pattern, operator(.or.), json_add, read_key, fail, changes_t, &
      json_t, read_field, read_object, set_value, db_insert, db_update, db_delete, db_begin, &
      db_commit, db_rollback, audit
  use tendroforge, only: connect_decode, connect_fail, connect_add, pb_writer_t, CONTENT_JSON, &
      CONTENT_PROTO, pair_list_t, to_text, connect_rest_body, connect_inner_request
  implicit none
  private
  public :: gadgets, gadgets_t, gadgets_row_t, init_gadgets, register_gadgets
  public :: gadgets_validate
  public :: gadgets_before_create
  public :: gadgets_before_update
  public :: gadgets_before_delete

  !> La tabla, para consultas: from(gadgets)%where(p => p%id == ...)
  type, extends(table_t) :: gadgets_t
    type(column_t) :: id
    type(column_t) :: name
    type(column_t) :: init_
    type(column_t) :: column_
    type(column_t) :: peso
    type(column_t) :: alto
    type(column_t) :: nivel
    type(column_t) :: fecha
    type(column_t) :: hecho_en
    type(column_t) :: activo
    type(column_t) :: grande
    type(column_t) :: precio
    type(column_t) :: revision
    type(column_t) :: duplicado
    type(column_t) :: a
    type(column_t) :: b
    type(column_t) :: c
    type(column_t) :: d
    type(column_t) :: e
  end type gadgets_t

  !> Una fila. Un campo sin asignar es NULL.
  type :: gadgets_row_t
    character(len=:), allocatable :: id
    character(len=:), allocatable :: name
    integer, allocatable :: init_
    character(len=:), allocatable :: column_
    real(real64), allocatable :: peso
    real(real64), allocatable :: alto
    integer, allocatable :: nivel
    character(len=:), allocatable :: fecha
    character(len=:), allocatable :: hecho_en
    logical, allocatable :: activo
    integer(int64), allocatable :: grande
    character(len=:), allocatable :: precio
    integer, allocatable :: revision
    integer, allocatable :: duplicado
    character(len=:), allocatable :: a
    character(len=:), allocatable :: b
    character(len=:), allocatable :: c
    character(len=:), allocatable :: d
    character(len=:), allocatable :: e
  end type gadgets_row_t

  type(gadgets_t), save :: gadgets
  logical, save :: ready = .false.

  ! Reglas propias: se implementan en un submódulo, `submodule (gadgets_entity) ...`.
  interface
    module subroutine gadgets_validate(row, error)
      type(gadgets_row_t), intent(in) :: row
      type(error_t), allocatable, intent(out) :: error
    end subroutine gadgets_validate
    module subroutine gadgets_before_create(request, row, error)
      type(request_t), intent(in) :: request
      type(gadgets_row_t), intent(inout) :: row
      type(error_t), allocatable, intent(out) :: error
    end subroutine gadgets_before_create
    module subroutine gadgets_before_update(request, row, error)
      type(request_t), intent(in) :: request
      type(gadgets_row_t), intent(inout) :: row
      type(error_t), allocatable, intent(out) :: error
    end subroutine gadgets_before_update
    module subroutine gadgets_before_delete(request, row, error)
      type(request_t), intent(in) :: request
      type(gadgets_row_t), intent(in) :: row
      type(error_t), allocatable, intent(out) :: error
    end subroutine gadgets_before_delete
  end interface

contains

  !> Prepara la tabla para usarla en consultas. Se puede llamar más de una vez.
  subroutine init_gadgets()
    if (ready) return
    call gadgets%init('gadgets')
    gadgets%id = gadgets%column('id')
    gadgets%name = gadgets%column('name')
    gadgets%init_ = gadgets%column('init')
    gadgets%column_ = gadgets%column('column')
    gadgets%peso = gadgets%column('peso')
    gadgets%alto = gadgets%column('alto')
    gadgets%nivel = gadgets%column('nivel')
    gadgets%fecha = gadgets%column('fecha')
    gadgets%hecho_en = gadgets%column('hecho_en')
    gadgets%activo = gadgets%column('activo')
    gadgets%grande = gadgets%column('grande')
    gadgets%precio = gadgets%column('precio')
    gadgets%revision = gadgets%column('revision')
    gadgets%duplicado = gadgets%column('duplicado')
    gadgets%a = gadgets%column('a')
    gadgets%b = gadgets%column('b')
    gadgets%c = gadgets%column('c')
    gadgets%d = gadgets%column('d')
    gadgets%e = gadgets%column('e')
    ready = .true.
  end subroutine init_gadgets

  subroutine register_gadgets(app)
    type(app_t), intent(inout) :: app
    call init_gadgets()
    call app%get('/gadgets', list_rows, summary='Lista gadgets.')
    call app%get('/gadgets/{id}', show_row, permission=AUTHENTICATED, &
        summary='Muestra una fila de gadgets.')
    call app%post('/gadgets', create_row, summary='Crea una fila de gadgets.')
    call app%patch('/gadgets/{id}', update_row, &
        summary='Cambia los campos enviados de una fila de gadgets.')
    call app%delete('/gadgets/{id}', delete_row, permission='gadgets.borrar', &
        summary='Borra una fila de gadgets.')
    call app%get('/ver/gadgets', list_page, summary='Página: lista de gadgets.')
    call app%get('/ver/gadgets/nuevo', new_page, summary='Página: formulario de alta.')
    call app%post('/ver/gadgets/nuevo', new_submit, summary='Página: guarda el alta.')
    call app%get('/ver/gadgets/{id}', edit_page, summary='Página: formulario de edición.')
    call app%post('/ver/gadgets/{id}', edit_submit, summary='Página: guarda los cambios.')
    call app%get('/ver/gadgets/{id}/borrar', delete_page, permission='gadgets.borrar', &
        summary='Página: confirma el borrado.')
    call app%post('/ver/gadgets/{id}/borrar', delete_submit, permission='gadgets.borrar', &
        summary='Página: borra.')
    call app%post('/tendroforge.v1.GadgetsService/List', connect_list, &
        summary='Connect: lista gadgets.')
    call app%post('/tendroforge.v1.GadgetsService/Get', connect_get, permission=AUTHENTICATED, &
        summary='Connect: muestra una fila de gadgets.')
    call app%post('/tendroforge.v1.GadgetsService/Create', connect_create, &
        summary='Connect: crea una fila de gadgets.')
    call app%post('/tendroforge.v1.GadgetsService/Update', connect_update, &
        summary='Connect: cambia una fila de gadgets.')
    call app%post('/tendroforge.v1.GadgetsService/Delete', connect_delete, &
        permission='gadgets.borrar', summary='Connect: borra una fila de gadgets.')
  end subroutine register_gadgets

  subroutine list_rows(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(gadgets_row_t) :: row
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
    type(gadgets_row_t) :: row
    character(len=:), allocatable :: key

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
    type(gadgets_row_t) :: row
    logical :: seen(16)
    character(len=:), allocatable :: id

    call read_object(request, &
        'name init column peso alto nivel fecha hecho_en activo grande precio a b c d e', body, &
        error)
    call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call insert_row(request, row, seen, id, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call response%add_header('Location', '/gadgets/'//id)
    call response%json(row_json(row), 201)
  end subroutine create_row

  !> Solo cambia los campos que llegan; un null los deja en NULL.
  subroutine update_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(gadgets_row_t) :: input, row
    logical :: seen(16)
    character(len=:), allocatable :: key

    call read_key(request, key, error)
    call read_object(request, &
        'name init column peso alto nivel fecha hecho_en activo grande precio a b c d e', body, &
        error)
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
    character(len=:), allocatable :: key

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
    type(gadgets_row_t) :: row
    type(pair_list_t) :: values
    character(len=:), allocatable :: html, items, message
    integer :: limit, offset, status, i

    call fetch_rows(request, result, limit, offset, error)
    status = 200
    message = ''
    if (allocated(error)) call error_response(request, error, status, message)
    html = action_notice(request)//notice_html(message, .false.)
    html = html//'<p>'//link_to('/ver/gadgets/nuevo', 'Nuevo')//'</p>'
    html = html//'<form method="get" action="/ver/gadgets" class="grid filters">'
    html = html//filter_field(request, 'q', 'Buscar', 'text')
    html = html//filter_field(request, 'name', 'Nombre <propio>', 'long')
    html = html//filter_field(request, 'init', 'Init', 'int')
    html = html//filter_field(request, 'peso', 'Peso', 'real')
    html = html//filter_field(request, 'activo', 'Activo', 'logical')
    html = html//filter_field(request, 'grande', 'Grande', 'int')
    html = html//'<button class="plain">Filtrar</button></form>'
    if (status == 200) then
      items = ''
      do i = 1, min(result%rows(), limit)
        call load_row(result, i, row)
        values = row_values(row)
        items = items//'<tr>'
        items = items//cell(row%id)
        items = items//cell(row%name)
        items = items//cell(row%init_)
        items = items//cell(row%column_)
        items = items//cell(row%peso)
        items = items//cell(row%alto)
        items = items//cell(row%nivel)
        items = items//cell(row%fecha)
        items = items//cell(row%hecho_en)
        items = items//cell(row%activo)
        items = items//cell(row%grande)
        items = items//cell(row%precio)
        items = items//cell(row%revision)
        items = items//cell(row%duplicado)
        items = items//cell(row%a)
        items = items//cell(row%b)
        items = items//cell(row%c)
        items = items//cell(row%d)
        items = items//cell(row%e)
        items = items//'<td>'
        items = items//link_to('/ver/gadgets/'//values%get('id'), 'Editar')//' '
        if (has_permission(request, 'gadgets.borrar')) items = &
            items//link_to('/ver/gadgets/'//values%get('id')//'/borrar', 'Borrar')
        items = items//'</td>'
        items = items//'</tr>'
      end do
      if (result%rows() == 0) then
        html = html//'<p>No hay registros.</p>'
      else
        html = html//'<div class="scroll"><table><thead><tr>'
        html = html//'<th>Id</th>'
        html = html//'<th>Nombre &lt;propio&gt;</th>'
        html = html//'<th>Init</th>'
        html = html//'<th>Column</th>'
        html = html//'<th>Peso</th>'
        html = html//'<th>Alto</th>'
        html = html//'<th>Nivel</th>'
        html = html//'<th>Fecha</th>'
        html = html//'<th>Hecho en</th>'
        html = html//'<th>Activo</th>'
        html = html//'<th>Grande</th>'
        html = html//'<th>Precio</th>'
        html = html//'<th>Revision</th>'
        html = html//'<th>Duplicado</th>'
        html = html//'<th>A</th>'
        html = html//'<th>B</th>'
        html = html//'<th>C</th>'
        html = html//'<th>D</th>'
        html = html//'<th>E</th>'
        html = html//'<th></th>'
        html = html//'</tr></thead><tbody>'//items//'</tbody></table></div>'
      end if
      html = html//pager(request, '/ver/gadgets', limit, offset, result%rows() > limit)
    end if
    call entity_page(request, response, 'Gadgets & <más>', html, status)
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
    type(gadgets_row_t) :: row
    logical :: seen(16)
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
    call response%redirect('/ver/gadgets?aviso=creado')
  end subroutine new_submit

  subroutine edit_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(gadgets_row_t) :: row
    character(len=:), allocatable :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Gadgets & <más>', '/ver/gadgets', error)
      return
    end if
    call show_form(request, response, row_values(row), .false., '', 200)
  end subroutine edit_page

  subroutine edit_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(pair_list_t) :: form
    type(gadgets_row_t) :: input, row
    logical :: seen(16)
    character(len=:), allocatable :: message
    integer :: status
    character(len=:), allocatable :: key

    call read_key(request, key, error)
    call read_entity_form(request, form, error)
    call read_form_row(form, input, seen, error)
    if (.not. allocated(error)) call change_row(request, key, input, seen, row, error)
    if (allocated(error)) then
      if (error%code == 'entity.not_found') then
        call entity_error_page(request, response, 'Gadgets & <más>', '/ver/gadgets', error)
        return
      end if
      call error_response(request, error, status, message)
      call show_form(request, response, form, .false., message, status)
      return
    end if
    call response%redirect('/ver/gadgets?aviso=guardado')
  end subroutine edit_submit

  !> Pide confirmación: un enlace nunca borra.
  subroutine delete_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(gadgets_row_t) :: row
    type(pair_list_t) :: values
    character(len=:), allocatable :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Gadgets & <más>', '/ver/gadgets', error)
      return
    end if
    values = row_values(row)
    call entity_page(request, response, 'Gadgets & <más>', &
        '<p>¿Borrar este registro? No se puede deshacer.</p>'// static_field(values, 'name', &
        'Nombre <propio>')// entity_form(request, '/ver/gadgets/'//request%param('id')//'/borrar', &
        '', 'Borrar')// '<p>'//link_to('/ver/gadgets', 'Cancelar')//'</p>')
  end subroutine delete_page

  subroutine delete_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call remove_row(request, key, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Gadgets & <más>', '/ver/gadgets', error)
      return
    end if
    call response%redirect('/ver/gadgets?aviso=borrado')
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
    html = html//input_field(values, 'name', 'Nombre <propio>', 'long', required=.true.)
    html = html//input_field(values, 'init', 'Init', 'int')
    html = html//input_field(values, 'column', 'Column', 'text', max_length=3)
    html = html//input_field(values, 'peso', 'Peso', 'real')
    html = html//input_field(values, 'alto', 'Alto', 'real')
    html = html//input_field(values, 'nivel', 'Nivel', 'int')
    html = html//input_field(values, 'fecha', 'Fecha', 'date')
    html = html//input_field(values, 'hecho_en', 'Hecho en', 'datetime')
    html = html//input_field(values, 'activo', 'Activo', 'logical')
    html = html//input_field(values, 'grande', 'Grande', 'int')
    html = html//input_field(values, 'precio', 'Precio', 'decimal')
    html = html//input_field(values, 'a', 'A', 'long')
    html = html//input_field(values, 'b', 'B', 'long')
    html = html//input_field(values, 'c', 'C', 'long')
    html = html//input_field(values, 'd', 'D', 'long')
    html = html//input_field(values, 'e', 'E', 'long')
    if (creating) then
      html = entity_form(request, '/ver/gadgets/nuevo', html, 'Crear')
    else
      html = entity_form(request, '/ver/gadgets/'//request%param('id'), html, 'Guardar')
      html = html//static_field(values, 'id', 'Id')
      html = html//static_field(values, 'revision', 'Revision')
      html = html//static_field(values, 'duplicado', 'Duplicado')
      if (has_permission(request, 'gadgets.borrar')) html = &
          html//'<p>'//link_to('/ver/gadgets/'//request%param('id')//'/borrar', 'Borrar')//'</p>'
    end if
    html = notice_html(message, .false.)//html//'<p>'//link_to('/ver/gadgets', &
        'Volver a la lista')//'</p>'
    call entity_page(request, response, 'Gadgets & <más>', html, status)
  end subroutine show_form

  !> Como read_row, desde un formulario HTML: vacío es NULL.
  subroutine read_form_row(form, row, seen, error)
    type(pair_list_t), intent(in) :: form
    type(gadgets_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call form_field(form, 'name', 'Nombre <propio>', row%name, seen(1), error, not_null=.true., &
        optional=.false.)
    call form_field(form, 'init', 'Init', row%init_, seen(2), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'column', 'Column', row%column_, seen(3), error, not_null=.false., &
        optional=.false., max_length=3)
    call form_field(form, 'peso', 'Peso', row%peso, seen(4), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'alto', 'Alto', row%alto, seen(5), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'nivel', 'Nivel', row%nivel, seen(6), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'fecha', 'Fecha', row%fecha, seen(7), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'hecho_en', 'Hecho en', row%hecho_en, seen(8), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'activo', 'Activo', row%activo, seen(9), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'grande', 'Grande', row%grande, seen(10), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'precio', 'Precio', row%precio, seen(11), error, not_null=.false., &
        optional=.false.)
    call form_field(form, 'a', 'A', row%a, seen(12), error, not_null=.false., optional=.false.)
    call form_field(form, 'b', 'B', row%b, seen(13), error, not_null=.false., optional=.false.)
    call form_field(form, 'c', 'C', row%c, seen(14), error, not_null=.false., optional=.false.)
    call form_field(form, 'd', 'D', row%d, seen(15), error, not_null=.false., optional=.false.)
    call form_field(form, 'e', 'E', row%e, seen(16), error, not_null=.false., optional=.false.)
  end subroutine read_form_row

  !> Los campos visibles de la fila como textos, para mostrarlos o editarlos.
  function row_values(row) result(values)
    type(gadgets_row_t), intent(in) :: row
    type(pair_list_t) :: values
    call form_value(values, 'id', row%id)
    call form_value(values, 'name', row%name)
    call form_value(values, 'init', row%init_)
    call form_value(values, 'column', row%column_)
    call form_value(values, 'peso', row%peso)
    call form_value(values, 'alto', row%alto)
    call form_value(values, 'nivel', row%nivel)
    call form_value(values, 'fecha', row%fecha)
    call form_value(values, 'hecho_en', row%hecho_en)
    call form_value(values, 'activo', row%activo)
    call form_value(values, 'grande', row%grande)
    call form_value(values, 'precio', row%precio)
    call form_value(values, 'revision', row%revision)
    call form_value(values, 'duplicado', row%duplicado)
    call form_value(values, 'a', row%a)
    call form_value(values, 'b', row%b)
    call form_value(values, 'c', row%c)
    call form_value(values, 'd', row%d)
    call form_value(values, 'e', row%e)
  end function row_values

  !> Las filas que piden los filtros y la página de la URL, y una más si hay otra página.
  subroutine fetch_rows(request, result, limit, offset, error)
    type(request_t), intent(in) :: request
    type(result_t), intent(out) :: result
    integer, intent(out) :: limit, offset
    type(error_t), allocatable, intent(inout) :: error
    type(query_t) :: query
    character(len=:), allocatable :: search_text
    character(len=:), allocatable :: by_name
    integer, allocatable :: by_init
    real(real64), allocatable :: by_peso
    logical, allocatable :: by_activo
    integer(int64), allocatable :: by_grande

    call read_page(request, 2, 3, limit, offset, error)
    call read_filter(request, 'name', by_name, error)
    call read_filter(request, 'init', by_init, error)
    call read_filter(request, 'peso', by_peso, error)
    call read_filter(request, 'activo', by_activo, error)
    call read_filter(request, 'grande', by_grande, error)
    call read_filter(request, 'q', search_text, error)
    if (allocated(error)) return
    call query%from(gadgets)
    if (allocated(by_name)) call query%where(gadgets%name == by_name)
    if (allocated(by_init)) call query%where(gadgets%init_ == by_init)
    if (allocated(by_peso)) call query%where(gadgets%peso == by_peso)
    if (allocated(by_activo)) call query%where(gadgets%activo == by_activo)
    if (allocated(by_grande)) call query%where(gadgets%grande == by_grande)
    if (allocated(search_text)) call query%where(ilike(gadgets%name, like_pattern(search_text)) &
        .or. ilike(gadgets%column_, like_pattern(search_text)))
    call query%order_by(gadgets%nivel, descending=.true.)
    call query%order_by(gadgets%name)
    call query%order_by(gadgets%id)
    call query%limit(limit + 1)
    call query%offset(offset)
    call db_fetch(query, result, error)
  end subroutine fetch_rows

  !> Guarda una fila nueva, con sus reglas. `row` vuelve como quedó en la base.
  subroutine insert_row(request, row, seen, id, error)
    type(request_t), intent(in) :: request
    type(gadgets_row_t), intent(inout) :: row
    logical, intent(in) :: seen(:)
    character(len=:), allocatable, intent(out) :: id
    type(error_t), allocatable, intent(inout) :: error
    type(changes_t) :: changes
    type(result_t) :: result

    id = ''
    call db_begin(error)
    if (.not. allocated(error)) call gadgets_before_create(request, row, error)
    if (.not. allocated(error)) call gadgets_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    if (seen(1) .or. allocated(row%name)) call set_value(changes, gadgets%name, row%name)
    if (seen(2) .or. allocated(row%init_)) call set_value(changes, gadgets%init_, row%init_)
    if (seen(3) .or. allocated(row%column_)) call set_value(changes, gadgets%column_, row%column_)
    if (seen(4) .or. allocated(row%peso)) call set_value(changes, gadgets%peso, row%peso)
    if (seen(5) .or. allocated(row%alto)) call set_value(changes, gadgets%alto, row%alto)
    if (seen(6) .or. allocated(row%nivel)) call set_value(changes, gadgets%nivel, row%nivel)
    if (seen(7) .or. allocated(row%fecha)) call set_value(changes, gadgets%fecha, row%fecha)
    if (seen(8) .or. allocated(row%hecho_en)) call set_value(changes, gadgets%hecho_en, &
        row%hecho_en)
    if (seen(9) .or. allocated(row%activo)) call set_value(changes, gadgets%activo, row%activo)
    if (seen(10) .or. allocated(row%grande)) call set_value(changes, gadgets%grande, row%grande)
    if (seen(11) .or. allocated(row%precio)) call set_value(changes, gadgets%precio, row%precio)
    if (allocated(row%revision)) call set_value(changes, gadgets%revision, row%revision)
    if (seen(12) .or. allocated(row%a)) call set_value(changes, gadgets%a, row%a)
    if (seen(13) .or. allocated(row%b)) call set_value(changes, gadgets%b, row%b)
    if (seen(14) .or. allocated(row%c)) call set_value(changes, gadgets%c, row%c)
    if (seen(15) .or. allocated(row%d)) call set_value(changes, gadgets%d, row%d)
    if (seen(16) .or. allocated(row%e)) call set_value(changes, gadgets%e, row%e)
    if (changes%count() == 0) then
      call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')
    else
      call db_insert(gadgets, changes, error, returning=gadgets%id, result=result)
    end if
    if (.not. allocated(error)) then
      id = result%as_text(1, 'id')
      call find_row(result%as_text(1, 'id'), row, error)
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    call audit(request, 'gadgets.creado', 'gadgets', id)
  end subroutine insert_row

  !> Aplica a la fila los campos vistos de `input`, con sus reglas.
  !> `row` vuelve como quedó en la base.
  subroutine change_row(request, key, input, seen, row, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: key
    type(gadgets_row_t), intent(inout) :: input
    logical, intent(in) :: seen(:)
    type(gadgets_row_t), intent(out) :: row
    type(error_t), allocatable, intent(inout) :: error
    type(changes_t) :: changes
    integer :: affected

    call db_begin(error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    if (seen(1)) call move_alloc(input%name, row%name)
    if (seen(2)) call move_alloc(input%init_, row%init_)
    if (seen(3)) call move_alloc(input%column_, row%column_)
    if (seen(4)) call move_alloc(input%peso, row%peso)
    if (seen(5)) call move_alloc(input%alto, row%alto)
    if (seen(6)) call move_alloc(input%nivel, row%nivel)
    if (seen(7)) call move_alloc(input%fecha, row%fecha)
    if (seen(8)) call move_alloc(input%hecho_en, row%hecho_en)
    if (seen(9)) call move_alloc(input%activo, row%activo)
    if (seen(10)) call move_alloc(input%grande, row%grande)
    if (seen(11)) call move_alloc(input%precio, row%precio)
    if (seen(12)) call move_alloc(input%a, row%a)
    if (seen(13)) call move_alloc(input%b, row%b)
    if (seen(14)) call move_alloc(input%c, row%c)
    if (seen(15)) call move_alloc(input%d, row%d)
    if (seen(16)) call move_alloc(input%e, row%e)
    call gadgets_before_update(request, row, error)
    if (.not. allocated(error)) call gadgets_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    if (seen(1)) call set_value(changes, gadgets%name, row%name)
    if (seen(2)) call set_value(changes, gadgets%init_, row%init_)
    if (seen(3)) call set_value(changes, gadgets%column_, row%column_)
    if (seen(4)) call set_value(changes, gadgets%peso, row%peso)
    if (seen(5)) call set_value(changes, gadgets%alto, row%alto)
    if (seen(6)) call set_value(changes, gadgets%nivel, row%nivel)
    if (seen(7)) call set_value(changes, gadgets%fecha, row%fecha)
    if (seen(8)) call set_value(changes, gadgets%hecho_en, row%hecho_en)
    if (seen(9)) call set_value(changes, gadgets%activo, row%activo)
    if (seen(10)) call set_value(changes, gadgets%grande, row%grande)
    if (seen(11)) call set_value(changes, gadgets%precio, row%precio)
    call set_value(changes, gadgets%revision, row%revision)
    if (seen(12)) call set_value(changes, gadgets%a, row%a)
    if (seen(13)) call set_value(changes, gadgets%b, row%b)
    if (seen(14)) call set_value(changes, gadgets%c, row%c)
    if (seen(15)) call set_value(changes, gadgets%d, row%d)
    if (seen(16)) call set_value(changes, gadgets%e, row%e)
    if (changes%count() > 0) then
      call db_update(gadgets, changes, gadgets%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
      if (.not. allocated(error)) call find_row(key, row, error)
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    if (changes%count() > 0) then
      call audit(request, 'gadgets.modificado', 'gadgets', request%param('id'))
    end if
  end subroutine change_row

  subroutine remove_row(request, key, error)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: key
    type(error_t), allocatable, intent(inout) :: error
    type(gadgets_row_t) :: row
    integer :: affected

    call db_begin(error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (.not. allocated(error)) call gadgets_before_delete(request, row, error)
    if (.not. allocated(error)) then
      call db_delete(gadgets, gadgets%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    call audit(request, 'gadgets.borrado', 'gadgets', request%param('id'))
  end subroutine remove_row

  !> Lee los campos que el cliente puede escribir. Al crear exige los obligatorios.
  subroutine read_row(body, row, seen, creating, error)
    type(json_t), intent(in) :: body
    type(gadgets_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    logical, intent(in) :: creating
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call read_field(body, 'name', row%name, seen(1), error, required=creating, not_null=.true.)
    call read_field(body, 'init', row%init_, seen(2), error)
    call read_field(body, 'column', row%column_, seen(3), error, max_length=3)
    call read_field(body, 'peso', row%peso, seen(4), error)
    call read_field(body, 'alto', row%alto, seen(5), error)
    call read_field(body, 'nivel', row%nivel, seen(6), error)
    call read_field(body, 'fecha', row%fecha, seen(7), error)
    call read_field(body, 'hecho_en', row%hecho_en, seen(8), error)
    call read_field(body, 'activo', row%activo, seen(9), error)
    call read_field(body, 'grande', row%grande, seen(10), error)
    call read_field(body, 'precio', row%precio, seen(11), error)
    call read_field(body, 'a', row%a, seen(12), error)
    call read_field(body, 'b', row%b, seen(13), error)
    call read_field(body, 'c', row%c, seen(14), error)
    call read_field(body, 'd', row%d, seen(15), error)
    call read_field(body, 'e', row%e, seen(16), error)
  end subroutine read_row

  subroutine find_row(key, row, error)
    character(len=*), intent(in) :: key
    type(gadgets_row_t), intent(inout) :: row
    type(error_t), allocatable, intent(out) :: error
    type(query_t) :: query
    type(result_t) :: result
    call query%from(gadgets)
    call query%where(gadgets%id == key)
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
    type(gadgets_row_t), intent(inout) :: row
    call load_value(result, i, 'id', row%id)
    call load_value(result, i, 'name', row%name)
    call load_value(result, i, 'init', row%init_)
    call load_value(result, i, 'column', row%column_)
    call load_value(result, i, 'peso', row%peso)
    call load_value(result, i, 'alto', row%alto)
    call load_value(result, i, 'nivel', row%nivel)
    call load_value(result, i, 'fecha', row%fecha)
    call load_timestamp(result, i, 'hecho_en', row%hecho_en)
    call load_value(result, i, 'activo', row%activo)
    call load_value(result, i, 'grande', row%grande)
    call load_value(result, i, 'precio', row%precio)
    call load_value(result, i, 'revision', row%revision)
    call load_value(result, i, 'duplicado', row%duplicado)
    call load_value(result, i, 'a', row%a)
    call load_value(result, i, 'b', row%b)
    call load_value(result, i, 'c', row%c)
    call load_value(result, i, 'd', row%d)
    call load_value(result, i, 'e', row%e)
  end subroutine load_row

  function row_json(row) result(json)
    type(gadgets_row_t), intent(in) :: row
    character(len=:), allocatable :: json
    json = ''
    call json_add(json, 'id', row%id)
    call json_add(json, 'name', row%name)
    call json_add(json, 'init', row%init_)
    call json_add(json, 'column', row%column_)
    call json_add(json, 'peso', row%peso)
    call json_add(json, 'alto', row%alto)
    call json_add(json, 'nivel', row%nivel)
    call json_add(json, 'fecha', row%fecha)
    call json_add(json, 'hecho_en', row%hecho_en)
    call json_add(json, 'activo', row%activo)
    call json_add(json, 'grande', row%grande)
    call json_add(json, 'precio', row%precio)
    call json_add(json, 'revision', row%revision)
    call json_add(json, 'duplicado', row%duplicado)
    call json_add(json, 'a', row%a)
    call json_add(json, 'b', row%b)
    call json_add(json, 'c', row%c)
    call json_add(json, 'd', row%d)
    call json_add(json, 'e', row%e)
    json = '{'//json//'}'
  end function row_json

  !> Connect `List`: el mismo `fetch_rows` del REST, con los filtros del mensaje.
  subroutine connect_list(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=6), parameter :: field_names(8) = [character(len=6) :: 'limit', 'offset', 'q', &
        'name', 'init', 'peso', 'activo', 'grande']
    integer, parameter :: field_numbers(8) = [1, 2, 3, 5, 6, 8, 13, 14]
    character(len=9), parameter :: field_kinds(8) = [character(len=9) :: 'int32', 'int32', &
        'string', 'string', 'int32', 'double', 'bool', 'int64']
    type(request_t) :: inner
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(gadgets_row_t) :: row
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
    character(len=9), parameter :: field_kinds(1) = [character(len=9) :: 'string']
    type(request_t) :: inner
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(gadgets_row_t) :: row
    character(len=:), allocatable :: key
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
    character(len=8), parameter :: field_names(16) = [character(len=8) :: 'name', 'init', 'column', &
        'peso', 'alto', 'nivel', 'fecha', 'hecho_en', 'activo', 'grande', 'precio', 'a', 'b', 'c', &
        'd', 'e']
    integer, parameter :: field_numbers(16) = [2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 16, 17, 18, 19, &
        20]
    character(len=9), parameter :: field_kinds(16) = [character(len=9) :: 'string', 'int32', &
        'string', 'double', 'double', 'int32', 'string', 'timestamp', 'bool', 'int64', 'string', &
        'string', 'string', 'string', 'string', 'string']
    type(request_t) :: request
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(gadgets_row_t) :: row
    logical :: seen(16), binary
    character(len=:), allocatable :: id, rest

    call connect_rest_body(incoming, field_names, field_numbers, field_kinds, rest, binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'POST', rest)
      call read_object(request, &
          'name init column peso alto nivel fecha hecho_en activo grande precio a b c d e', body, &
          error)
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
    character(len=12), parameter :: field_names(17) = [character(len=12) :: 'name', 'init', &
        'column', 'peso', 'alto', 'nivel', 'fecha', 'hecho_en', 'activo', 'grande', 'precio', 'a', &
        'b', 'c', 'd', 'e', 'clear_fields']
    integer, parameter :: field_numbers(17) = [2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 16, 17, 18, 19, &
        20, 1000]
    character(len=9), parameter :: field_kinds(17) = [character(len=9) :: 'string', 'int32', &
        'string', 'double', 'double', 'int32', 'string', 'timestamp', 'bool', 'int64', 'string', &
        'string', 'string', 'string', 'string', 'string', 'strings']
    character(len=2), parameter :: key_names(1) = [character(len=2) :: 'id']
    integer, parameter :: key_numbers(1) = [1]
    character(len=9), parameter :: key_kinds(1) = [character(len=9) :: 'string']
    type(request_t) :: request
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(gadgets_row_t) :: input, row
    logical :: seen(16), binary
    character(len=:), allocatable :: rest
    character(len=:), allocatable :: key

    call connect_decode(incoming, key_names, key_numbers, key_kinds, values, binary, error)
    if (.not. allocated(error)) call connect_rest_body(incoming, field_names, field_numbers, &
        field_kinds, rest, &
      binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'PATCH', rest, values%get('id'))
      call read_key(request, key, error)
    end if
    if (.not. allocated(error)) call read_object(request, &
        'name init column peso alto nivel fecha hecho_en activo grande precio a b c d e', body, &
        error)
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
    character(len=9), parameter :: key_kinds(1) = [character(len=9) :: 'string']
    type(request_t) :: request
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    character(len=:), allocatable :: key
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
    type(gadgets_row_t), intent(in) :: row
    if (binary) then
      call response%bytes(CONTENT_PROTO, row_proto(row))
    else
      call response%bytes(CONTENT_JSON, row_connect_json(row))
    end if
  end subroutine connect_reply

  !> La fila como mensaje protobuf. Un campo sin asignar (NULL) no se escribe.
  function row_proto(row) result(bytes)
    type(gadgets_row_t), intent(in) :: row
    character(len=:), allocatable :: bytes
    type(pb_writer_t) :: message

    if (allocated(row%id)) call message%string(1, row%id)
    if (allocated(row%name)) call message%string(2, row%name)
    if (allocated(row%init_)) call message%int32(3, row%init_)
    if (allocated(row%column_)) call message%string(4, row%column_)
    if (allocated(row%peso)) call message%double(5, row%peso)
    if (allocated(row%alto)) call message%double(6, row%alto)
    if (allocated(row%nivel)) call message%int32(7, row%nivel)
    if (allocated(row%fecha)) call message%string(8, row%fecha)
    if (allocated(row%hecho_en)) call message%timestamp(9, row%hecho_en)
    if (allocated(row%activo)) call message%bool(10, row%activo)
    if (allocated(row%grande)) call message%int64(11, row%grande)
    if (allocated(row%precio)) call message%string(12, row%precio)
    if (allocated(row%revision)) call message%int32(13, row%revision)
    if (allocated(row%duplicado)) call message%int32(14, row%duplicado)
    if (allocated(row%a)) call message%string(16, row%a)
    if (allocated(row%b)) call message%string(17, row%b)
    if (allocated(row%c)) call message%string(18, row%c)
    if (allocated(row%d)) call message%string(19, row%d)
    if (allocated(row%e)) call message%string(20, row%e)
    bytes = message%contents()
  end function row_proto

  !> La fila como proto3-JSON: los enteros de 64 bits van como texto y lo que es NULL se omite.
  function row_connect_json(row) result(json)
    type(gadgets_row_t), intent(in) :: row
    character(len=:), allocatable :: json

    json = ''
    call connect_add(json, 'id', row%id)
    call connect_add(json, 'name', row%name)
    call connect_add(json, 'init', row%init_)
    call connect_add(json, 'column', row%column_)
    call connect_add(json, 'peso', row%peso)
    call connect_add(json, 'alto', row%alto)
    call connect_add(json, 'nivel', row%nivel)
    call connect_add(json, 'fecha', row%fecha)
    call connect_add(json, 'hecho_en', row%hecho_en)
    call connect_add(json, 'activo', row%activo)
    call connect_add(json, 'grande', row%grande)
    call connect_add(json, 'precio', row%precio)
    call connect_add(json, 'revision', row%revision)
    call connect_add(json, 'duplicado', row%duplicado)
    call connect_add(json, 'a', row%a)
    call connect_add(json, 'b', row%b)
    call connect_add(json, 'c', row%c)
    call connect_add(json, 'd', row%d)
    call connect_add(json, 'e', row%e)
    json = '{'//json//'}'
  end function row_connect_json

end module gadgets_entity
# 22 "gadgets.f90f"
