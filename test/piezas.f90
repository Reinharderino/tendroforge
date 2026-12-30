! GENERADO por forge build desde piezas.f90f. No editar: cambia el .f90f.
# 1 "piezas.f90f"
!> Clave entera de 32 bits, y una tabla sin nada opcional.
# 5 "piezas.f90"
module piezas_entity
  use tendroforge, only: app_t, column_t, error_t, request_t, response_t, table_t
  use tendroforge, only: operator(==), respond_error, query_t, result_t, db_fetch, load_value, &
      json_add, read_key, fail, changes_t, json_t, read_field, read_object, set_value, db_insert, &
      db_delete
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
    call app%get('/piezas/{id}', show_row, summary='Muestra una fila de piezas.')
    call app%post('/piezas', create_row, summary='Crea una fila de piezas.')
    call app%delete('/piezas/{id}', delete_row, summary='Borra una fila de piezas.')
  end subroutine register_piezas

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
    type(changes_t) :: changes
    type(piezas_row_t) :: row
    logical :: seen(1)
    type(result_t) :: result
    integer :: key

    call read_object(request, 'gadget_id', body, error)
    call read_row(body, row, seen, .true., error)
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    if (seen(1)) call set_value(changes, piezas%gadget_id, row%gadget_id)
    if (changes%count() == 0) then
      call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')
    else
      call db_insert(piezas, changes, error, returning=piezas%id, result=result)
    end if
    if (.not. allocated(error)) then
      key = result%as_int(1, 'id')
      call find_row(key, row, error)
    end if
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    call response%add_header('Location', '/piezas/'//result%as_text(1, 'id'))
    call response%json(row_json(row), 201)
  end subroutine create_row

  subroutine delete_row(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer :: key
    integer :: affected

    call read_key(request, key, error)
    if (.not. allocated(error)) then
      call db_delete(piezas, piezas%id == key, error, affected)
      if (.not. allocated(error) .and. affected == 0) then
        call fail(error, 'entity.not_found', 'El recurso no existe')
      end if
    end if
    if (allocated(error)) then
      call respond_error(request, response, error)
      return
    end if
    response%status = 204
  end subroutine delete_row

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

end module piezas_entity
# 8 "piezas.f90f"
