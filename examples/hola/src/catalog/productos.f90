! GENERADO por forge build desde productos.f90f. No editar: cambia el .f90f.
# 1 "productos.f90f"
!> CRUD de productos. Las reglas propias están en productos_rules.f90.
# 5 "productos.f90"
module productos_entity
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      load_timestamp, read_page, to_text, read_filter, ilike, like_pattern, operator(.or.), &
      json_add, read_key, fail, changes_t, json_t, read_field, read_object, set_value, db_insert, &
      db_update, db_delete, db_begin, db_commit, db_rollback, audit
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
  end subroutine register_productos

  subroutine list_rows(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(query_t) :: query
    type(result_t) :: result
    type(productos_row_t) :: row
    character(len=:), allocatable :: items
    character(len=:), allocatable :: search_text
    logical, allocatable :: by_activo
    integer(int64), allocatable :: by_categoria_id
    integer :: limit, offset, i

    call read_page(request, 20, 100, limit, offset, error)
    call read_filter(request, 'activo', by_activo, error)
    call read_filter(request, 'categoria_id', by_categoria_id, error)
    call read_filter(request, 'q', search_text, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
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
    call query%limit(limit + 1)  ! una de más: dice si queda otra página
    call query%offset(offset)
    call db_fetch(query, result, error)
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
    type(changes_t) :: changes
    type(productos_row_t) :: row
    logical :: seen(6)
    type(result_t) :: result
    integer(int64) :: key

    call read_object(request, 'nombre descripcion precio stock activo categoria_id', body, error)
    call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call db_begin(error)
    if (.not. allocated(error)) call productos_before_create(request, row, error)
    if (.not. allocated(error)) call productos_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      call respond_error(request, response, error)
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
      key = result%as_int64(1, 'id')
      call find_row(key, row, error)
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      call respond_error(request, response, error)
      return
    end if
    call audit(request, 'productos.creado', 'productos', result%as_text(1, 'id'))
    call response%add_header('Location', '/api/productos/'//result%as_text(1, 'id'))
    call response%json(row_json(row), 201)
  end subroutine create_row

  !> Solo cambia los campos que llegan; un null los deja en NULL.
  subroutine update_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(changes_t) :: changes
    type(productos_row_t) :: row
    logical :: seen(6)
    integer(int64) :: key
    integer :: affected

    call read_key(request, key, error)
    call read_object(request, 'nombre descripcion precio stock activo categoria_id', body, error)
    if (.not. allocated(error)) call db_begin(error)
    if (.not. allocated(error)) call find_row(key, row, error)
    call read_row(body, row, seen, .false., error)
    if (.not. allocated(error)) call productos_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      call respond_error(request, response, error)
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
      call respond_error(request, response, error)
      return
    end if
    if (changes%count() > 0) then
      call audit(request, 'productos.modificado', 'productos', request%param('id'))
    end if
    call response%json(row_json(row))
  end subroutine update_row

  subroutine delete_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: key
    integer :: affected

    call read_key(request, key, error)
    if (.not. allocated(error)) call db_begin(error)
    if (.not. allocated(error)) then
      call db_delete(productos, productos%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      call respond_error(request, response, error)
      return
    end if
    call audit(request, 'productos.borrado', 'productos', request%param('id'))
    response%status = 204
  end subroutine delete_row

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

end module productos_entity
# 20 "productos.f90f"
