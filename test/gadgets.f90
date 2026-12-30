! GENERADO por forge build desde gadgets.f90f. No editar: cambia el .f90f.
# 1 "gadgets.f90f"
!> Entidad de prueba: ejerce todas las palabras del bloque entity.
# 5 "gadgets.f90"
module gadgets_entity
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t, AUTHENTICATED
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      load_timestamp, read_page, to_text, read_filter, ilike, like_pattern, operator(.or.), &
      json_add, read_key, fail, changes_t, json_t, read_field, read_object, set_value, db_insert, &
      db_update, db_delete, db_begin, db_commit, db_rollback, audit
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
  end subroutine register_gadgets

  subroutine list_rows(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(query_t) :: query
    type(result_t) :: result
    type(gadgets_row_t) :: row
    character(len=:), allocatable :: items
    character(len=:), allocatable :: search_text
    character(len=:), allocatable :: by_name
    integer, allocatable :: by_init
    real(real64), allocatable :: by_peso
    logical, allocatable :: by_activo
    integer(int64), allocatable :: by_grande
    integer :: limit, offset, i

    call read_page(request, 2, 3, limit, offset, error)
    call read_filter(request, 'name', by_name, error)
    call read_filter(request, 'init', by_init, error)
    call read_filter(request, 'peso', by_peso, error)
    call read_filter(request, 'activo', by_activo, error)
    call read_filter(request, 'grande', by_grande, error)
    call read_filter(request, 'q', search_text, error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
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
    type(changes_t) :: changes
    type(gadgets_row_t) :: row
    logical :: seen(16)
    type(result_t) :: result
    character(len=:), allocatable :: key

    call read_object(request, &
        'name init column peso alto nivel fecha hecho_en activo grande precio a b c d e', body, &
        error)
    call read_row(body, row, seen, .true., error)
    if (.not. allocated(error)) call db_begin(error)
    if (.not. allocated(error)) call gadgets_before_create(request, row, error)
    if (.not. allocated(error)) call gadgets_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      call respond_error(request, response, error)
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
      key = result%as_text(1, 'id')
      call find_row(key, row, error)
    end if
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      call respond_error(request, response, error)
      return
    end if
    call audit(request, 'gadgets.creado', 'gadgets', result%as_text(1, 'id'))
    call response%add_header('Location', '/gadgets/'//result%as_text(1, 'id'))
    call response%json(row_json(row), 201)
  end subroutine create_row

  !> Solo cambia los campos que llegan; un null los deja en NULL.
  subroutine update_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(json_t) :: body
    type(changes_t) :: changes
    type(gadgets_row_t) :: row
    logical :: seen(16)
    character(len=:), allocatable :: key
    integer :: affected

    call read_key(request, key, error)
    call read_object(request, &
        'name init column peso alto nivel fecha hecho_en activo grande precio a b c d e', body, &
        error)
    if (.not. allocated(error)) call db_begin(error)
    if (.not. allocated(error)) call find_row(key, row, error)
    call read_row(body, row, seen, .false., error)
    if (.not. allocated(error)) call gadgets_before_update(request, row, error)
    if (.not. allocated(error)) call gadgets_validate(row, error)
    if (allocated(error)) then
      call db_rollback()
      call respond_error(request, response, error)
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
      call respond_error(request, response, error)
      return
    end if
    if (changes%count() > 0) then
      call audit(request, 'gadgets.modificado', 'gadgets', request%param('id'))
    end if
    call response%json(row_json(row))
  end subroutine update_row

  subroutine delete_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(gadgets_row_t) :: row
    character(len=:), allocatable :: key
    integer :: affected

    call read_key(request, key, error)
    if (.not. allocated(error)) call db_begin(error)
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
      call respond_error(request, response, error)
      return
    end if
    call audit(request, 'gadgets.borrado', 'gadgets', request%param('id'))
    response%status = 204
  end subroutine delete_row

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

end module gadgets_entity
# 19 "gadgets.f90f"
