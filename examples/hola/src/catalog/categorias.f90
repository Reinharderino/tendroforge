! GENERADO por forge build desde categorias.f90f. No editar: cambia el .f90f.
# 1 "categorias.f90f"
!> CRUD de categorías, sin reglas propias.
# 5 "categorias.f90"
module categorias_entity
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      read_page, to_text, read_filter, ilike, like_pattern, operator(.or.), json_add, read_key, &
      fail, changes_t, json_t, read_field, read_object, set_value, db_insert, db_update, db_delete, &
      audit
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
  end subroutine register_categorias

  subroutine list_rows(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(query_t) :: query
    type(result_t) :: result
    type(categorias_row_t) :: row
    character(len=:), allocatable :: items
    character(len=:), allocatable :: search_text
    integer :: limit, offset, i

    call read_page(request, 20, 100, limit, offset, error)
    call read_filter(request, 'q', search_text, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call query%from(categorias)
    call query%select(categorias%id, categorias%nombre)
    if (allocated(search_text)) call query%where(ilike(categorias%nombre, &
        like_pattern(search_text)))
    call query%order_by(categorias%nombre)
    call query%order_by(categorias%id)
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
    type(changes_t) :: changes
    type(categorias_row_t) :: row
    logical :: seen(1)
    type(result_t) :: result
    integer(int64) :: key

    call read_object(request, 'nombre', body, error)
    call read_row(body, row, seen, .true., error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    if (seen(1)) call set_value(changes, categorias%nombre, row%nombre)
    if (changes%count() == 0) then
      call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')
    else
      call db_insert(categorias, changes, error, returning=categorias%id, result=result)
    end if
    if (.not. allocated(error)) then
      key = result%as_int64(1, 'id')
      call find_row(key, row, error)
    end if
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call audit(request, 'categorias.creado', 'categorias', result%as_text(1, 'id'))
    call response%add_header('Location', '/api/categorias/'//result%as_text(1, 'id'))
    call response%json(row_json(row), 201)
  end subroutine create_row

  !> Solo cambia los campos que llegan; un null los deja en NULL.
  subroutine update_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(changes_t) :: changes
    type(categorias_row_t) :: row
    logical :: seen(1)
    integer(int64) :: key
    integer :: affected

    call read_key(request, key, error)
    call read_object(request, 'nombre', body, error)
    if (.not. allocated(error)) call find_row(key, row, error)
    call read_row(body, row, seen, .false., error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    if (seen(1)) call set_value(changes, categorias%nombre, row%nombre)
    if (changes%count() > 0) then
      call db_update(categorias, changes, categorias%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
      if (.not. allocated(error)) call find_row(key, row, error)
    end if
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    if (changes%count() > 0) then
      call audit(request, 'categorias.modificado', 'categorias', request%param('id'))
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
    if (.not. allocated(error)) then
      call db_delete(categorias, categorias%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
    end if
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call audit(request, 'categorias.borrado', 'categorias', request%param('id'))
    response%status = 204
  end subroutine delete_row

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

end module categorias_entity
# 13 "categorias.f90f"
