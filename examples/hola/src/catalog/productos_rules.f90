!> Reglas de productos: lo que `forge build` no puede saber. Regenerar nunca toca este archivo.
submodule(productos_entity) productos_rules
  use tendroforge, only: current_user_id  ! lo demás (error_t, fail...) se hereda del módulo generado
  implicit none

contains

  !> Corre al crear y al modificar, con la fila completa como quedaría guardada.
  module subroutine productos_validate(row, error)
    type(productos_row_t), intent(in) :: row
    type(error_t), allocatable, intent(out) :: error

    if (len_trim(row%nombre) == 0) then
      call fail(error, 'productos.nombre_vacio', 'El nombre no puede estar vacío')
    else if (allocated(row%stock)) then
      if (row%stock < 0) call fail(error, 'productos.stock_negativo', 'El stock no puede ser negativo')
    end if
  end subroutine productos_validate

  !> `creado_por` es de solo lectura para el cliente: lo pone el servidor.
  module subroutine productos_before_create(request, row, error)
    type(request_t), intent(in) :: request
    type(productos_row_t), intent(inout) :: row
    type(error_t), allocatable, intent(out) :: error

    if (allocated(error)) return
    if (current_user_id(request) > 0) row%creado_por = current_user_id(request)
  end subroutine productos_before_create

end submodule productos_rules
