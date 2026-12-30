! GENERADO por forge build desde orders.f90f. No editar: cambia el .f90f.
# 1 "orders.f90f"
!> Módulo de prueba escrito como lo haría una app: tipos json, handlers y try.
module orders
# 6 "orders.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, fields_t, to_text
  use tendroforge, only: json_member, json_new
# 3 "orders.f90f"
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge
  implicit none
  private
  public :: item_t, order_t, tree_t, save_order, register_orders

# 16 "orders.f90"
  type, extends(json_object_t) :: item_t
    character(len=:), allocatable :: nombre
    integer :: cantidad = 1
  contains
    procedure :: from_json => item_t_from_json
    procedure :: from_fields => item_t_from_fields
    procedure :: write_json => item_t_write_json
  end type item_t
# 13 "orders.f90f"

# 27 "orders.f90"
  type, public, extends(json_object_t) :: address_t
    character(len=:), allocatable :: calle
  contains
    procedure :: from_json => address_t_from_json
    procedure :: from_fields => address_t_from_fields
    procedure :: write_json => address_t_write_json
  end type address_t
# 17 "orders.f90f"

# 37 "orders.f90"
  type, extends(json_object_t) :: order_t
    character(len=:), allocatable :: clienteNombre
    character(len=:), allocatable :: nota
    integer(int64) :: numero
    real(real64) :: total
    logical :: pagado = .false.
    integer, allocatable :: descuento
    integer, allocatable :: mesa
    real(real64), allocatable :: propina
    logical, allocatable :: regalo
    type(address_t) :: envio
    type(address_t), allocatable :: facturacion

    type(item_t), allocatable :: items(:)
    type(item_t), allocatable :: extras(:)
    type(string_t), allocatable :: etiquetas(:)
    integer, allocatable :: codigos(:)
    real(real64), allocatable :: medidas(:)
    logical, allocatable :: marcas(:)
  contains
    procedure :: from_json => order_t_from_json
    procedure :: from_fields => order_t_from_fields
    procedure :: write_json => order_t_write_json
  end type order_t
# 37 "orders.f90f"

# 64 "orders.f90"
  type, extends(json_object_t) :: tree_t
    integer :: valor
    type(tree_t), allocatable :: hijos(:)
  contains
    procedure :: from_json => tree_t_from_json
    procedure :: from_fields => tree_t_from_fields
    procedure :: write_json => tree_t_write_json
  end type tree_t
# 42 "orders.f90f"

contains
# 76 "orders.f90"
  recursive subroutine item_t_from_json(self, json, node, path, error)
    class(item_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_text(node, path, 'nombre', self%nombre, error, .true.)
    self%cantidad = 1
    call json%read_int(node, path, 'cantidad', self%cantidad, error, required=.false.)
  end subroutine item_t_from_json

  subroutine item_t_from_fields(self, fields, error)
    class(item_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_text('nombre', self%nombre, error, .true.)
    self%cantidad = 1
    call fields%read_int('cantidad', self%cantidad, error, .false.)
  end subroutine item_t_from_fields

  recursive subroutine item_t_write_json(self, out)
    class(item_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('nombre', self%nombre)
    call out%member_int('cantidad', self%cantidad)
    call out%raw('}')
  end subroutine item_t_write_json

  recursive subroutine address_t_from_json(self, json, node, path, error)
    class(address_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_text(node, path, 'calle', self%calle, error, .true.)
  end subroutine address_t_from_json

  subroutine address_t_from_fields(self, fields, error)
    class(address_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_text('calle', self%calle, error, .true.)
  end subroutine address_t_from_fields

  recursive subroutine address_t_write_json(self, out)
    class(address_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('calle', self%calle)
    call out%raw('}')
  end subroutine address_t_write_json

  recursive subroutine order_t_from_json(self, json, node, path, error)
    class(order_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    integer :: child
    integer :: i
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_text(node, path, 'clienteNombre', self%clienteNombre, error, .true.)
    call json%read_text(node, path, 'nota', self%nota, error, .false.)
    call json%read_int64(node, path, 'numero', self%numero, error, required=.true.)
    call json%read_real(node, path, 'total', self%total, error, required=.true.)
    self%pagado = .false.
    call json%read_logical(node, path, 'pagado', self%pagado, error, required=.false.)
    call json%optional_int(node, path, 'descuento', self%descuento, error)
    call json%optional_int(node, path, 'mesa', self%mesa, error)
    call json%optional_real(node, path, 'propina', self%propina, error)
    call json%optional_logical(node, path, 'regalo', self%regalo, error)
    child = json%object_member(node, path, 'envio', error, .true.)
    if (child > 0) then
      call self%envio%from_json(json, child, path//'/envio', error)
    end if
    if (allocated(self%facturacion)) deallocate (self%facturacion)
    child = json%object_member(node, path, 'facturacion', error, .false.)
    if (child > 0) then
      allocate (self%facturacion)
      call self%facturacion%from_json(json, child, path//'/facturacion', error)
    end if
    if (allocated(self%items)) deallocate (self%items)
    child = json%array_member(node, path, 'items', error, .true.)
    if (child > 0) then
      allocate (self%items(json%size(child)))
      child = json%first(child)
      do i = 1, size(self%items)
        call self%items(i)%from_json(json, child, path//'/items/'//to_text(i - 1), error)
        if (allocated(error)) return
        child = json%next(child)
      end do
    end if
    if (allocated(self%extras)) deallocate (self%extras)
    child = json%array_member(node, path, 'extras', error, .false.)
    if (child > 0) then
      allocate (self%extras(json%size(child)))
      child = json%first(child)
      do i = 1, size(self%extras)
        call self%extras(i)%from_json(json, child, path//'/extras/'//to_text(i - 1), error)
        if (allocated(error)) return
        child = json%next(child)
      end do
    end if
    call json%items_text(node, path, 'etiquetas', self%etiquetas, error, .false.)
    call json%items_int(node, path, 'codigos', self%codigos, error, .false.)
    call json%items_real(node, path, 'medidas', self%medidas, error, .false.)
    call json%items_logical(node, path, 'marcas', self%marcas, error, .false.)
  end subroutine order_t_from_json

  subroutine order_t_from_fields(self, fields, error)
    class(order_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_text('clienteNombre', self%clienteNombre, error, .true.)
    call fields%read_text('nota', self%nota, error, .false.)
    call fields%read_int64('numero', self%numero, error, .true.)
    call fields%read_real('total', self%total, error, .true.)
    self%pagado = .false.
    call fields%read_logical('pagado', self%pagado, error, .false.)
    call fields%optional_int('descuento', self%descuento, error)
    call fields%optional_int('mesa', self%mesa, error)
    call fields%optional_real('propina', self%propina, error)
    call fields%optional_logical('regalo', self%regalo, error)
    if (allocated(self%facturacion)) deallocate (self%facturacion)
    if (allocated(self%items)) deallocate (self%items)
    allocate (self%items(0))
    if (allocated(self%extras)) deallocate (self%extras)
    if (allocated(self%etiquetas)) deallocate (self%etiquetas)
    if (allocated(self%codigos)) deallocate (self%codigos)
    if (allocated(self%medidas)) deallocate (self%medidas)
    if (allocated(self%marcas)) deallocate (self%marcas)
  end subroutine order_t_from_fields

  recursive subroutine order_t_write_json(self, out)
    class(order_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    integer :: i
    call out%separate()
    call out%raw('{')
    call out%member_text('clienteNombre', self%clienteNombre)
    call out%member_text('nota', self%nota)
    call out%member_int64('numero', self%numero)
    call out%member_real('total', self%total)
    call out%member_logical('pagado', self%pagado)
    call out%member_int('descuento', self%descuento)
    call out%member_int('mesa', self%mesa)
    call out%member_real('propina', self%propina)
    call out%member_logical('regalo', self%regalo)
      call out%key('envio')
      call self%envio%write_json(out)
    if (allocated(self%facturacion)) then
      call out%key('facturacion')
      call self%facturacion%write_json(out)
    else
      call out%member_null('facturacion')
    end if
    if (allocated(self%items)) then
      call out%key('items')
      call out%raw('[')
      do i = 1, size(self%items)
        call self%items(i)%write_json(out)
      end do
      call out%raw(']')
    else
      call out%member_null('items')
    end if
    if (allocated(self%extras)) then
      call out%key('extras')
      call out%raw('[')
      do i = 1, size(self%extras)
        call self%extras(i)%write_json(out)
      end do
      call out%raw(']')
    else
      call out%member_null('extras')
    end if
    call out%items_text('etiquetas', self%etiquetas)
    call out%items_int('codigos', self%codigos)
    call out%items_real('medidas', self%medidas)
    call out%items_logical('marcas', self%marcas)
    call out%raw('}')
  end subroutine order_t_write_json

  recursive subroutine tree_t_from_json(self, json, node, path, error)
    class(tree_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    integer :: child
    integer :: i
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_int(node, path, 'valor', self%valor, error, required=.true.)
    if (allocated(self%hijos)) deallocate (self%hijos)
    child = json%array_member(node, path, 'hijos', error, .false.)
    if (child > 0) then
      allocate (self%hijos(json%size(child)))
      child = json%first(child)
      do i = 1, size(self%hijos)
        call self%hijos(i)%from_json(json, child, path//'/hijos/'//to_text(i - 1), error)
        if (allocated(error)) return
        child = json%next(child)
      end do
    end if
  end subroutine tree_t_from_json

  subroutine tree_t_from_fields(self, fields, error)
    class(tree_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_int('valor', self%valor, error, .true.)
    if (allocated(self%hijos)) deallocate (self%hijos)
  end subroutine tree_t_from_fields

  recursive subroutine tree_t_write_json(self, out)
    class(tree_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    integer :: i
    call out%separate()
    call out%raw('{')
    call out%member_int('valor', self%valor)
    if (allocated(self%hijos)) then
      call out%key('hijos')
      call out%raw('[')
      do i = 1, size(self%hijos)
        call self%hijos(i)%write_json(out)
      end do
      call out%raw(']')
    else
      call out%member_null('hijos')
    end if
    call out%raw('}')
  end subroutine tree_t_write_json

# 44 "orders.f90f"

  subroutine register_orders(app)
    type(app_t), intent(inout) :: app
    call app%post('/pedidos', create_order)
    call app%post('/pedidos/manual', create_by_hand)
    call app%get('/pedidos', list_orders)
    call app%get('/fijo', fixed)
    call app%get('/anonimo', anonymous)
  end subroutine register_orders

# 331 "orders.f90"
  subroutine create_order(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 55 "orders.f90f"
    type(order_t) :: pedido

# 57 "orders.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 57 "orders.f90f"
      call request%read_json(pedido, error=tf_error)
      if (allocated(tf_error)) then
# 57 "orders.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 58 "orders.f90f"
# 58 "orders.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 58 "orders.f90f"
      call save_order(pedido, error=tf_error)
      if (allocated(tf_error)) then
# 58 "orders.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 59 "orders.f90f"
    call response%json(pedido, 201)
# 366 "orders.f90"
  end subroutine create_order
# 61 "orders.f90f"

  !> Lo mismo, con la subrutina escrita a mano y otros nombres.
  subroutine create_by_hand(peticion, respuesta)
    type(request_t), intent(in) :: peticion
    type(response_t), intent(inout) :: respuesta
    type(order_t) :: pedido

# 68 "orders.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 68 "orders.f90f"
      call peticion%read_json(pedido, error=tf_error)
      if (allocated(tf_error)) then
# 68 "orders.f90f"
        call tf_respond_error(peticion, respuesta, tf_error)
        return
      end if
    end block
# 69 "orders.f90f"
    if (pedido%numero > 0) then
# 70 "orders.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
        type(tf_error_t), allocatable :: tf_error
# 70 "orders.f90f"
        call save_order( pedido, error=tf_error)
        if (allocated(tf_error)) then
# 70 "orders.f90f"
          call tf_respond_error(peticion, respuesta, tf_error)
          return
        end if
      end block
# 72 "orders.f90f"
    end if
    call respuesta%json(pedido)
  end subroutine create_by_hand

# 407 "orders.f90"
  subroutine list_orders(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 77 "orders.f90f"
    type(item_t) :: items(2)
    integer, allocatable :: limite

# 80 "orders.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 80 "orders.f90f"
      call read_filter(request, 'limite', limite, error=tf_error)
      if (allocated(tf_error)) then
# 80 "orders.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 81 "orders.f90f"
    items(1)%nombre = 'a "b"'
    items(2)%nombre = 'ñ'
    if (allocated(limite)) items(1)%cantidad = limite
    call response%json(items)
# 433 "orders.f90"
  end subroutine list_orders
# 86 "orders.f90f"

# 437 "orders.f90"
  subroutine fixed(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 88 "orders.f90f"
    call response%text('hola')
# 444 "orders.f90"
    if (len(request%path) < 0) return
  end subroutine fixed
# 90 "orders.f90f"

  !> Un objeto sin tipo, con todo lo que puede llevar.
# 450 "orders.f90"
  subroutine anonymous(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 93 "orders.f90f"
    type(item_t) :: items(2), one
    type(item_t), allocatable :: no_items(:), no_item
    type(string_t) :: tags(2)
    integer, allocatable :: no_number, no_numbers(:)
    character(len=:), allocatable :: text, no_text
    character(len=5) :: fixed_text = 'fijo'
    real :: single = 0.1
    integer(int64) :: wide = 9007199254740993_int64

    text = 'ñ "x" '
    items(1)%nombre = 'a'
    items(2)%nombre = 'b'
    one%nombre = 'c'
    tags(1)%text = 'uno'
    if (request%method == 'NUNCA') then  ! para que el compilador no sepa que quedan sin asignar
      no_text = ''
      allocate (no_number, no_numbers(1), source=1)
      allocate (no_item, no_items(1), source=one)
    end if
    tags(2)%text = ''
# 113 "orders.f90f"
    call response%json(json_new(json_member('texto', text)//json_member('fijo', &
        trim(fixed_text))//json_member('entero', -1)//json_member('largo', &
        wide)//json_member('real', 1.5_real64)//json_member('simple', &
        single)//json_member('logico', .true.)//json_member('sinTexto', &
        no_text)//json_member('sinNumero', no_number)//json_member('sinLista', &
        no_numbers)//json_member('sinObjeto', no_item)//json_member('sinObjetos', &
        no_items)//json_member('numeros', [1, 2])//json_member('reales', &
        [0.5_real64])//json_member('logicos', [.true., .false.])//json_member('etiquetas', &
        tags)//json_member('objeto', one)//json_member('objetos', items)//json_member('vacios', &
        items(1:0))//json_member('con-guion', json_new(json_member('anidado', &
        json_new(json_member('hondo', size(items))))//json_member('nada', json_new(''))))), 202)
# 118 "orders.f90f"
# 489 "orders.f90"
  end subroutine anonymous
# 119 "orders.f90f"

  !> Regla de negocio: propaga con try lo que falle más adentro.
  subroutine save_order(pedido, error)
    type(order_t), intent(inout) :: pedido
    type(error_t), allocatable, intent(out) :: error

# 125 "orders.f90f"
    call check_items(pedido%items, error=error)
    if (allocated(error)) return
# 126 "orders.f90f"
    pedido%pagado = .true.
  end subroutine save_order

  subroutine check_items(items, error)
    type(item_t), intent(in) :: items(:)
    type(error_t), allocatable, intent(out) :: error
    integer :: i
    do i = 1, size(items)
      if (items(i)%cantidad < 1) call fail(error, 'pedidos.cantidad', 'La cantidad debe ser positiva')
    end do
  end subroutine check_items

end module orders
