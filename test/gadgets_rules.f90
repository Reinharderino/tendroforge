submodule(gadgets_entity) gadgets_rules
  implicit none
contains
  module subroutine gadgets_validate(row, error)
    type(gadgets_row_t), intent(in) :: row
    type(error_t), allocatable, intent(out) :: error
    if (row%name == 'prohibido') call fail(error, 'gadgets.nombre', 'Ese nombre no se permite')
  end subroutine gadgets_validate

  module subroutine gadgets_before_create(request, row, error)
    type(request_t), intent(in) :: request
    type(gadgets_row_t), intent(inout) :: row
    type(error_t), allocatable, intent(out) :: error
    if (allocated(error)) return
    row%revision = 1
    if (request%header('x-nivel') == 'alto') row%nivel = 9
  end subroutine gadgets_before_create

  module subroutine gadgets_before_update(request, row, error)
    type(request_t), intent(in) :: request
    type(gadgets_row_t), intent(inout) :: row
    type(error_t), allocatable, intent(out) :: error
    if (request%header('x-bloquear') == 'si') then
      call fail(error, 'entity.forbidden', 'Bloqueado')
      return
    end if
    row%revision = row%revision + 1
  end subroutine gadgets_before_update

  module subroutine gadgets_before_delete(request, row, error)
    type(request_t), intent(in) :: request
    type(gadgets_row_t), intent(in) :: row
    type(error_t), allocatable, intent(out) :: error
    if (row%name == 'intocable' .and. request%method == 'DELETE') then
      call fail(error, 'gadgets.intocable', 'No se puede borrar')
    end if
  end subroutine gadgets_before_delete
end submodule gadgets_rules
