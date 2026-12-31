! GENERADO por forge build desde productos.f90f. No editar: cambia el .f90f.
# 1 "productos.f90f"
!> CRUD de productos: API y páginas. Las reglas propias están en productos_rules.f90.
# 5 "productos.f90"
module productos_entity
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      load_timestamp, read_page, to_text, pair_list_t, cell, entity_page, error_response, &
      form_value, link_to, notice_html, pager, action_notice, has_permission, filter_field, &
      load_options, option_cell, form_field, input_field, read_entity_form, static_field, &
      entity_error_page, entity_form, read_filter, ilike, like_pattern, operator(.or.), json_add, &
      read_key, fail, changes_t, json_t, read_field, read_object, set_value, db_insert, db_update, &
      db_delete, db_begin, db_commit, db_rollback, audit
  use tendroforge, only: connect_decode, connect_fail, connect_add, pb_writer_t, CONTENT_JSON, &
      CONTENT_PROTO, pair_list_t, to_text, connect_rest_body, connect_inner_request
  implicit none
  private
  public :: productos, productos_t, productos_row_t, init_productos, register_productos
  public :: productos_validate
  public :: productos_before_create

  !> La tabla, para consultas: from(productos)%where(p => p%id == ...)
  type, extends(table_t) :: productos_t
    type(column_t) :: id
    type(column_t) :: nombre
    type(column_t) :: descripcion
    type(column_t) :: precio
    type(column_t) :: stock
    type(column_t) :: activo
    type(column_t) :: categoria_id
    type(column_t) :: creado_por
    type(column_t) :: costo
    type(column_t) :: creado_en
  end type productos_t

  !> Una fila. Un campo sin asignar es NULL.
  type :: productos_row_t
    integer(int64), allocatable :: id
    character(len=:), allocatable :: nombre
    character(len=:), allocatable :: descripcion
    character(len=:), allocatable :: precio
    integer, allocatable :: stock
    logical, allocatable :: activo
    integer(int64), allocatable :: categoria_id
    integer(int64), allocatable :: creado_por
    character(len=:), allocatable :: costo
    character(len=:), allocatable :: creado_en
  end type productos_row_t

  type(productos_t), save :: productos
  logical, save :: ready = .false.

  ! Reglas propias: se implementan en un submódulo, `submodule (productos_entity) ...`.
  interface
    module subroutine productos_validate(row, error)
      type(productos_row_t), intent(in) :: row
      type(error_t), allocatable, intent(out) :: error
    end subroutine productos_validate
    module subroutine productos_before_create(request, row, error)
      type(request_t), intent(in) :: request
      type(productos_row_t), intent(inout) :: row
      type(error_t), allocatable, intent(out) :: error
    end subroutine productos_before_create
  end interface

contains

  !> Prepara la tabla para usarla en consultas. Se puede llamar más de una vez.
  subroutine init_productos()
    if (ready) return
    call productos%init('productos')
    productos%id = productos%column('id')
    productos%nombre = productos%column('nombre')
    productos%descripcion = productos%column('descripcion')
    productos%precio = productos%column('precio')
    productos%stock = productos%column('stock')
    productos%activo = productos%column('activo')
    productos%categoria_id = productos%column('categoria_id')
    productos%creado_por = productos%column('creado_por')
    productos%costo = productos%column('costo')
    productos%creado_en = productos%column('creado_en')
    ready = .true.
  end subroutine init_productos

  subroutine register_productos(app)
    type(app_t), intent(inout) :: app
    call init_productos()
    call app%get('/api/productos', list_rows, permission='catalogo.ver', summary='Lista productos.')
    call app%get('/api/productos/{id}', show_row, permission='catalogo.ver', &
        summary='Muestra una fila de productos.')
    call app%post('/api/productos', create_row, permission='catalogo.editar', &
        summary='Crea una fila de productos.')
    call app%patch('/api/productos/{id}', update_row, permission='catalogo.editar', &
        summary='Cambia los campos enviados de una fila de productos.')
    call app%delete('/api/productos/{id}', delete_row, permission='catalogo.editar', &
        summary='Borra una fila de productos.')
    call app%get('/productos', list_page, permission='catalogo.ver', &
        summary='Página: lista de productos.')
    call app%get('/productos/nuevo', new_page, permission='catalogo.editar', &
        summary='Página: formulario de alta.')
    call app%post('/productos/nuevo', new_submit, permission='catalogo.editar', &
        summary='Página: guarda el alta.')
    call app%get('/productos/{id}', edit_page, permission='catalogo.editar', &
        summary='Página: formulario de edición.')
    call app%post('/productos/{id}', edit_submit, permission='catalogo.editar', &
        summary='Página: guarda los cambios.')
    call app%get('/productos/{id}/borrar', delete_page, permission='catalogo.editar', &
        summary='Página: confirma el borrado.')
    call app%post('/productos/{id}/borrar', delete_submit, permission='catalogo.editar', &
        summary='Página: borra.')
    call app%post('/hola.v1.ProductosService/List', connect_list, permission='catalogo.ver', &
        summary='Connect: lista productos.')
    call app%post('/hola.v1.ProductosService/Get', connect_get, permission='catalogo.ver', &
        summary='Connect: muestra una fila de productos.')
    call app%post('/hola.v1.ProductosService/Create', connect_create, permission='catalogo.editar', &
        summary='Connect: crea una fila de productos.')
    call app%post('/hola.v1.ProductosService/Update', connect_update, permission='catalogo.editar', &
        summary='Connect: cambia una fila de productos.')
    call app%post('/hola.v1.ProductosService/Delete', connect_delete, permission='catalogo.editar', &
        summary='Connect: borra una fila de productos.')
  end subroutine register_productos

  subroutine list_rows(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(productos_row_t) :: row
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
    type(productos_row_t) :: row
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
    type(productos_row_t) :: row
    logical :: seen(6)
    character(len=:), allocatable :: id

    call read_object(request, 'nombre descripcion precio stock activo categoria_id', body, error)
    call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call insert_row(request, row, seen, id, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call response%add_header('Location', '/api/productos/'//id)
    call response%json(row_json(row), 201)
  end subroutine create_row

  !> Solo cambia los campos que llegan; un null los deja en NULL.
  subroutine update_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(productos_row_t) :: input, row
    logical :: seen(6)
    integer(int64) :: key

    call read_key(request, key, error)
    call read_object(request, 'nombre descripcion precio stock activo categoria_id', body, error)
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
    type(productos_row_t) :: row
    type(pair_list_t) :: values
    type(pair_list_t) :: options1
    logical :: complete1
    character(len=:), allocatable :: html, items, message
    integer :: limit, offset, status, i

    call fetch_rows(request, result, limit, offset, error)
    call load_options('categorias', 'id', 'nombre', options1, complete1, error)
    status = 200
    message = ''
    if (allocated(error)) call error_response(request, error, status, message)
    html = action_notice(request)//notice_html(message, .false.)
    if (has_permission(request, 'catalogo.editar')) html = html//'<p>'//link_to('/productos/nuevo', &
        'Nuevo')//'</p>'
    html = html//'<form method="get" action="/productos" class="grid filters">'
    html = html//filter_field(request, 'q', 'Buscar', 'text')
    html = html//filter_field(request, 'activo', 'Activo', 'logical')
    html = html//filter_field(request, 'categoria_id', 'Categoría', trim(merge('choice', 'int   ', &
        complete1)), options1)
    html = html//'<button class="plain">Filtrar</button></form>'
    if (status == 200) then
      items = ''
      do i = 1, min(result%rows(), limit)
        call load_row(result, i, row)
        values = row_values(row)
        items = items//'<tr>'
        items = items//cell(row%nombre)
        items = items//option_cell(options1, values, 'categoria_id')
        items = items//cell(row%precio)
        items = items//cell(row%stock)
        items = items//cell(row%activo)
        items = items//'<td>'
        if (has_permission(request, 'catalogo.editar')) items = &
            items//link_to('/productos/'//values%get('id'), 'Editar')//' '
        if (has_permission(request, 'catalogo.editar')) items = &
            items//link_to('/productos/'//values%get('id')//'/borrar', 'Borrar')
        items = items//'</td>'
        items = items//'</tr>'
      end do
      if (result%rows() == 0) then
        html = html//'<p>No hay registros.</p>'
      else
        html = html//'<div class="scroll"><table><thead><tr>'
        html = html//'<th>Nombre</th>'
        html = html//'<th>Categoría</th>'
        html = html//'<th>Precio</th>'
        html = html//'<th>Stock</th>'
        html = html//'<th>Activo</th>'
        html = html//'<th></th>'
        html = html//'</tr></thead><tbody>'//items//'</tbody></table></div>'
      end if
      html = html//pager(request, '/productos', limit, offset, result%rows() > limit)
    end if
    call entity_page(request, response, 'Productos', html, status)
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
    type(productos_row_t) :: row
    logical :: seen(6)
    character(len=:), allocatable :: id, message
    integer :: status

    call read_entity_form(request, form, error)
    call read_form_row(form, row, seen, .true., error)
    if (.not. allocated(error)) call insert_row(request, row, seen, id, error)
    if (allocated(error)) then
      call error_response(request, error, status, message)
      call show_form(request, response, form, .true., message, status)
      return
    end if
    call response%redirect('/productos?aviso=creado')
  end subroutine new_submit

  subroutine edit_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(productos_row_t) :: row
    integer(int64) :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Productos', '/productos', error)
      return
    end if
    call show_form(request, response, row_values(row), .false., '', 200)
  end subroutine edit_page

  subroutine edit_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(pair_list_t) :: form
    type(productos_row_t) :: input, row
    logical :: seen(6)
    character(len=:), allocatable :: message
    integer :: status
    integer(int64) :: key

    call read_key(request, key, error)
    call read_entity_form(request, form, error)
    call read_form_row(form, input, seen, .false., error)
    if (.not. allocated(error)) call change_row(request, key, input, seen, row, error)
    if (allocated(error)) then
      if (error%code == 'entity.not_found') then
        call entity_error_page(request, response, 'Productos', '/productos', error)
        return
      end if
      call error_response(request, error, status, message)
      call show_form(request, response, form, .false., message, status)
      return
    end if
    call response%redirect('/productos?aviso=guardado')
  end subroutine edit_submit

  !> Pide confirmación: un enlace nunca borra.
  subroutine delete_page(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(productos_row_t) :: row
    type(pair_list_t) :: values
    integer(int64) :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Productos', '/productos', error)
      return
    end if
    values = row_values(row)
    call entity_page(request, response, 'Productos', &
        '<p>¿Borrar este registro? No se puede deshacer.</p>'// static_field(values, 'nombre', &
        'Nombre')// entity_form(request, '/productos/'//request%param('id')//'/borrar', '', &
        'Borrar')// '<p>'//link_to('/productos', 'Cancelar')//'</p>')
  end subroutine delete_page

  subroutine delete_submit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: key

    call read_key(request, key, error)
    if (.not. allocated(error)) call remove_row(request, key, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Productos', '/productos', error)
      return
    end if
    call response%redirect('/productos?aviso=borrado')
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

    call load_options('categorias', 'id', 'nombre', options1, complete1, error)
    if (allocated(error)) then
      call entity_error_page(request, response, 'Productos', '/productos', error)
      return
    end if
    html = ''
    html = html//input_field(values, 'nombre', 'Nombre', 'text', required=.true., max_length=80)
    html = html//input_field(values, 'descripcion', 'Descripción', 'long')
    html = html//input_field(values, 'precio', 'Precio', 'decimal', required=.true.)
    html = html//input_field(values, 'stock', 'Stock', 'int', required=.not. creating)
    html = html//input_field(values, 'activo', 'Activo', 'logical', required=.not. creating)
    html = html//input_field(values, 'categoria_id', 'Categoría', trim(merge('choice', 'int   ', &
        complete1)), options=options1)
    if (creating) then
      html = entity_form(request, '/productos/nuevo', html, 'Crear')
    else
      html = entity_form(request, '/productos/'//request%param('id'), html, 'Guardar')
      html = html//static_field(values, 'id', 'Id')
      html = html//static_field(values, 'creado_por', 'Creado por')
      html = html//static_field(values, 'creado_en', 'Creado en')
      if (has_permission(request, 'catalogo.editar')) html = &
          html//'<p>'//link_to('/productos/'//request%param('id')//'/borrar', 'Borrar')//'</p>'
    end if
    html = notice_html(message, .false.)//html//'<p>'//link_to('/productos', &
        'Volver a la lista')//'</p>'
    call entity_page(request, response, 'Productos', html, status)
  end subroutine show_form

  !> Como read_row, desde un formulario HTML: vacío es NULL.
  subroutine read_form_row(form, row, seen, creating, error)
    type(pair_list_t), intent(in) :: form
    type(productos_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    logical, intent(in) :: creating
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call form_field(form, 'nombre', 'Nombre', row%nombre, seen(1), error, not_null=.true., &
        optional=.false., max_length=80)
    call form_field(form, 'descripcion', 'Descripción', row%descripcion, seen(2), error, &
        not_null=.false., optional=.false.)
    call form_field(form, 'precio', 'Precio', row%precio, seen(3), error, not_null=.true., &
        optional=.false.)
    call form_field(form, 'stock', 'Stock', row%stock, seen(4), error, not_null=.true., &
        optional=creating)
    call form_field(form, 'activo', 'Activo', row%activo, seen(5), error, not_null=.true., &
        optional=creating)
    call form_field(form, 'categoria_id', 'Categoría', row%categoria_id, seen(6), error, &
        not_null=.false., optional=.false.)
  end subroutine read_form_row

  !> Los campos visibles de la fila como textos, para mostrarlos o editarlos.
  function row_values(row) result(values)
    type(productos_row_t), intent(in) :: row
    type(pair_list_t) :: values
    call form_value(values, 'id', row%id)
    call form_value(values, 'nombre', row%nombre)
    call form_value(values, 'descripcion', row%descripcion)
    call form_value(values, 'precio', row%precio)
    call form_value(values, 'stock', row%stock)
    call form_value(values, 'activo', row%activo)
    call form_value(values, 'categoria_id', row%categoria_id)
    call form_value(values, 'creado_por', row%creado_por)
    call form_value(values, 'creado_en', row%creado_en)
  end function row_values

  !> Las filas que piden los filtros y la página de la URL, y una más si hay otra página.
  subroutine fetch_rows(request, result, limit, offset, error)
    type(request_t), intent(in) :: request
    type(result_t), intent(out) :: result
    integer, intent(out) :: limit, offset
    type(error_t), allocatable, intent(inout) :: error
    type(query_t) :: query
    character(len=:), allocatable :: search_text
    logical, allocatable :: by_activo
    integer(int64), allocatable :: by_categoria_id

    call read_page(request, 20, 100, limit, offset, error)
    call read_filter(request, 'activo', by_activo, error)
    call read_filter(request, 'categoria_id', by_categoria_id, error)
    call read_filter(request, 'q', search_text, error)
    if (allocated(error)) return
    call query%from(productos)
    call query%select(productos%id, productos%nombre, productos%descripcion, productos%precio, &
        productos%stock, productos%activo, productos%categoria_id, productos%creado_por, &
        productos%costo, productos%creado_en)
    if (allocated(by_activo)) call query%where(productos%activo == by_activo)
    if (allocated(by_categoria_id)) call query%where(productos%categoria_id == by_categoria_id)
    if (allocated(search_text)) call query%where(ilike(productos%nombre, like_pattern(search_text)) &
        .or. ilike(productos%descripcion, like_pattern(search_text)))
    call query%order_by(productos%nombre)
    call query%order_by(productos%id)
    call query%limit(limit + 1)
    call query%offset(offset)
    call db_fetch(query, result, error)
  end subroutine fetch_rows

  !> Guarda una fila nueva, con sus reglas. `row` vuelve como quedó en la base.
  subroutine insert_row(request, row, seen, id, error)
    type(request_t), intent(in) :: request
    type(productos_row_t), intent(inout) :: row
    logical, intent(in) :: seen(:)
    character(len=:), allocatable, intent(out) :: id
    type(error_t), allocatable, intent(inout) :: error
    type(changes_t) :: changes
    type(result_t) :: result

    id = ''
    call db_begin(error)
    if (.not. allocated(error)) call productos_before_create(request, row, error)
    if (.not. allocated(error)) call productos_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    if (seen(1) .or. allocated(row%nombre)) call set_value(changes, productos%nombre, row%nombre)
    if (seen(2) .or. allocated(row%descripcion)) call set_value(changes, productos%descripcion, &
        row%descripcion)
    if (seen(3) .or. allocated(row%precio)) call set_value(changes, productos%precio, row%precio)
    if (seen(4) .or. allocated(row%stock)) call set_value(changes, productos%stock, row%stock)
    if (seen(5) .or. allocated(row%activo)) call set_value(changes, productos%activo, row%activo)
    if (seen(6) .or. allocated(row%categoria_id)) call set_value(changes, productos%categoria_id, &
        row%categoria_id)
    if (allocated(row%creado_por)) call set_value(changes, productos%creado_por, row%creado_por)
    if (allocated(row%costo)) call set_value(changes, productos%costo, row%costo)
    if (allocated(row%creado_en)) call set_value(changes, productos%creado_en, row%creado_en)
    if (changes%count() == 0) then
      call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')
    else
      call db_insert(productos, changes, error, returning=productos%id, result=result)
    end if
    if (.not. allocated(error)) then
      id = result%as_text(1, 'id')
      call find_row(result%as_int64(1, 'id'), row, error)
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    call audit(request, 'productos.creado', 'productos', id)
  end subroutine insert_row

  !> Aplica a la fila los campos vistos de `input`, con sus reglas.
  !> `row` vuelve como quedó en la base.
  subroutine change_row(request, key, input, seen, row, error)
    type(request_t), intent(in) :: request
    integer(int64), intent(in) :: key
    type(productos_row_t), intent(inout) :: input
    logical, intent(in) :: seen(:)
    type(productos_row_t), intent(out) :: row
    type(error_t), allocatable, intent(inout) :: error
    type(changes_t) :: changes
    integer :: affected

    call db_begin(error)
    if (.not. allocated(error)) call find_row(key, row, error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    if (seen(1)) call move_alloc(input%nombre, row%nombre)
    if (seen(2)) call move_alloc(input%descripcion, row%descripcion)
    if (seen(3)) call move_alloc(input%precio, row%precio)
    if (seen(4)) call move_alloc(input%stock, row%stock)
    if (seen(5)) call move_alloc(input%activo, row%activo)
    if (seen(6)) call move_alloc(input%categoria_id, row%categoria_id)
    if (.not. allocated(error)) call productos_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    if (seen(1)) call set_value(changes, productos%nombre, row%nombre)
    if (seen(2)) call set_value(changes, productos%descripcion, row%descripcion)
    if (seen(3)) call set_value(changes, productos%precio, row%precio)
    if (seen(4)) call set_value(changes, productos%stock, row%stock)
    if (seen(5)) call set_value(changes, productos%activo, row%activo)
    if (seen(6)) call set_value(changes, productos%categoria_id, row%categoria_id)
    if (changes%count() > 0) then
      call db_update(productos, changes, productos%id == key, error, affected)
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
      call audit(request, 'productos.modificado', 'productos', request%param('id'))
    end if
  end subroutine change_row

  subroutine remove_row(request, key, error)
    type(request_t), intent(in) :: request
    integer(int64), intent(in) :: key
    type(error_t), allocatable, intent(inout) :: error
    integer :: affected

    call db_begin(error)
    if (.not. allocated(error)) then
      call db_delete(productos, productos%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    call audit(request, 'productos.borrado', 'productos', request%param('id'))
  end subroutine remove_row

  !> Lee los campos que el cliente puede escribir. Al crear exige los obligatorios.
  subroutine read_row(body, row, seen, creating, error)
    type(json_t), intent(in) :: body
    type(productos_row_t), intent(inout) :: row
    logical, intent(out) :: seen(:)
    logical, intent(in) :: creating
    type(error_t), allocatable, intent(inout) :: error
    seen = .false.
    call read_field(body, 'nombre', row%nombre, seen(1), error, required=creating, not_null=.true., &
        max_length=80)
    call read_field(body, 'descripcion', row%descripcion, seen(2), error)
    call read_field(body, 'precio', row%precio, seen(3), error, required=creating, not_null=.true.)
    call read_field(body, 'stock', row%stock, seen(4), error, not_null=.true.)
    call read_field(body, 'activo', row%activo, seen(5), error, not_null=.true.)
    call read_field(body, 'categoria_id', row%categoria_id, seen(6), error)
  end subroutine read_row

  subroutine find_row(key, row, error)
    integer(int64), intent(in) :: key
    type(productos_row_t), intent(inout) :: row
    type(error_t), allocatable, intent(out) :: error
    type(query_t) :: query
    type(result_t) :: result
    call query%from(productos)
    call query%select(productos%id, productos%nombre, productos%descripcion, productos%precio, &
        productos%stock, productos%activo, productos%categoria_id, productos%creado_por, &
        productos%costo, productos%creado_en)
    call query%where(productos%id == key)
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
    type(productos_row_t), intent(inout) :: row
    call load_value(result, i, 'id', row%id)
    call load_value(result, i, 'nombre', row%nombre)
    call load_value(result, i, 'descripcion', row%descripcion)
    call load_value(result, i, 'precio', row%precio)
    call load_value(result, i, 'stock', row%stock)
    call load_value(result, i, 'activo', row%activo)
    call load_value(result, i, 'categoria_id', row%categoria_id)
    call load_value(result, i, 'creado_por', row%creado_por)
    call load_value(result, i, 'costo', row%costo)
    call load_timestamp(result, i, 'creado_en', row%creado_en)
  end subroutine load_row

  function row_json(row) result(json)
    type(productos_row_t), intent(in) :: row
    character(len=:), allocatable :: json
    json = ''
    call json_add(json, 'id', row%id)
    call json_add(json, 'nombre', row%nombre)
    call json_add(json, 'descripcion', row%descripcion)
    call json_add(json, 'precio', row%precio)
    call json_add(json, 'stock', row%stock)
    call json_add(json, 'activo', row%activo)
    call json_add(json, 'categoria_id', row%categoria_id)
    call json_add(json, 'creado_por', row%creado_por)
    call json_add(json, 'creado_en', row%creado_en)
    json = '{'//json//'}'
  end function row_json

  !> Connect `List`: el mismo `fetch_rows` del REST, con los filtros del mensaje.
  subroutine connect_list(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=12), parameter :: field_names(5) = [character(len=12) :: 'limit', 'offset', 'q', &
        'activo', 'categoria_id']
    integer, parameter :: field_numbers(5) = [1, 2, 3, 9, 10]
    character(len=9), parameter :: field_kinds(5) = [character(len=9) :: 'int32', 'int32', &
        'string', 'bool', 'int64']
    type(request_t) :: inner
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(result_t) :: result
    type(productos_row_t) :: row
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
    type(productos_row_t) :: row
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
    character(len=12), parameter :: field_names(6) = [character(len=12) :: 'nombre', 'descripcion', &
        'precio', 'stock', 'activo', 'categoria_id']
    integer, parameter :: field_numbers(6) = [2, 3, 4, 5, 6, 7]
    character(len=9), parameter :: field_kinds(6) = [character(len=9) :: 'string', 'string', &
        'string', 'int32', 'bool', 'int64']
    type(request_t) :: request
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(productos_row_t) :: row
    logical :: seen(6), binary
    character(len=:), allocatable :: id, rest

    call connect_rest_body(incoming, field_names, field_numbers, field_kinds, rest, binary, error)
    if (.not. allocated(error)) then
      request = connect_inner_request(incoming, 'POST', rest)
      call read_object(request, 'nombre descripcion precio stock activo categoria_id', body, error)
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
    character(len=12), parameter :: field_names(7) = [character(len=12) :: 'nombre', 'descripcion', &
        'precio', 'stock', 'activo', 'categoria_id', 'clear_fields']
    integer, parameter :: field_numbers(7) = [2, 3, 4, 5, 6, 7, 1000]
    character(len=9), parameter :: field_kinds(7) = [character(len=9) :: 'string', 'string', &
        'string', 'int32', 'bool', 'int64', 'strings']
    character(len=2), parameter :: key_names(1) = [character(len=2) :: 'id']
    integer, parameter :: key_numbers(1) = [1]
    character(len=9), parameter :: key_kinds(1) = [character(len=9) :: 'int64']
    type(request_t) :: request
    type(pair_list_t) :: values
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(productos_row_t) :: input, row
    logical :: seen(6), binary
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
    if (.not. allocated(error)) call read_object(request, &
        'nombre descripcion precio stock activo categoria_id', body, error)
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
    type(productos_row_t), intent(in) :: row
    if (binary) then
      call response%bytes(CONTENT_PROTO, row_proto(row))
    else
      call response%bytes(CONTENT_JSON, row_connect_json(row))
    end if
  end subroutine connect_reply

  !> La fila como mensaje protobuf. Un campo sin asignar (NULL) no se escribe.
  function row_proto(row) result(bytes)
    type(productos_row_t), intent(in) :: row
    character(len=:), allocatable :: bytes
    type(pb_writer_t) :: message

    if (allocated(row%id)) call message%int64(1, row%id)
    if (allocated(row%nombre)) call message%string(2, row%nombre)
    if (allocated(row%descripcion)) call message%string(3, row%descripcion)
    if (allocated(row%precio)) call message%string(4, row%precio)
    if (allocated(row%stock)) call message%int32(5, row%stock)
    if (allocated(row%activo)) call message%bool(6, row%activo)
    if (allocated(row%categoria_id)) call message%int64(7, row%categoria_id)
    if (allocated(row%creado_por)) call message%int64(8, row%creado_por)
    if (allocated(row%creado_en)) call message%timestamp(10, row%creado_en)
    bytes = message%contents()
  end function row_proto

  !> La fila como proto3-JSON: los enteros de 64 bits van como texto y lo que es NULL se omite.
  function row_connect_json(row) result(json)
    type(productos_row_t), intent(in) :: row
    character(len=:), allocatable :: json

    json = ''
    call connect_add(json, 'id', row%id)
    call connect_add(json, 'nombre', row%nombre)
    call connect_add(json, 'descripcion', row%descripcion)
    call connect_add(json, 'precio', row%precio)
    call connect_add(json, 'stock', row%stock)
    call connect_add(json, 'activo', row%activo)
    call connect_add(json, 'categoria_id', row%categoria_id)
    call connect_add(json, 'creado_por', row%creado_por)
    call connect_add(json, 'creado_en', row%creado_en)
    json = '{'//json//'}'
  end function row_connect_json

end module productos_entity
# 26 "productos.f90f"
