!> Lista ordenada de pares nombre/valor (cabeceras, query, formularios, parámetros de ruta).
module tendroforge_pairs
  implicit none
  private
  public :: pair_t, pair_list_t

  integer, parameter :: INITIAL_CAPACITY = 8

  type :: pair_t
    character(len=:), allocatable :: name
    character(len=:), allocatable :: value
  end type pair_t

  type :: pair_list_t
    private
    type(pair_t), allocatable :: items(:)
    integer :: used = 0
  contains
    procedure :: add
    procedure :: set
    procedure :: count => count_items
    procedure :: has
    procedure :: get
    procedure :: name_at
    procedure :: value_at
    procedure, private :: index_of
  end type pair_list_t

contains

  pure subroutine add(self, name, value)
    class(pair_list_t), intent(inout) :: self
    character(len=*), intent(in) :: name, value
    type(pair_t), allocatable :: grown(:)
    integer :: i

    if (.not. allocated(self%items)) allocate (self%items(INITIAL_CAPACITY))
    if (self%used == size(self%items)) then
      ! Duplicar capacidad evita coste cuadrático con listas largas enviadas por un cliente.
      allocate (grown(2*size(self%items)))
      do i = 1, self%used
        call move_alloc(self%items(i)%name, grown(i)%name)
        call move_alloc(self%items(i)%value, grown(i)%value)
      end do
      call move_alloc(grown, self%items)
    end if
    self%used = self%used + 1
    self%items(self%used)%name = name
    self%items(self%used)%value = value
  end subroutine add

  !> Reemplaza el valor de `name` (la primera aparición) o lo agrega si no estaba.
  pure subroutine set(self, name, value)
    class(pair_list_t), intent(inout) :: self
    character(len=*), intent(in) :: name, value
    integer :: at

    at = self%index_of(name)
    if (at > 0) then
      self%items(at)%value = value
    else
      call self%add(name, value)
    end if
  end subroutine set

  pure integer function count_items(self)
    class(pair_list_t), intent(in) :: self
    count_items = self%used
  end function count_items

  pure integer function index_of(self, name)
    class(pair_list_t), intent(in) :: self
    character(len=*), intent(in) :: name
    integer :: i

    index_of = 0
    do i = 1, self%used
      ! Fortran ignora los espacios finales al comparar; por eso también se compara el largo.
      if (len(self%items(i)%name) /= len(name)) cycle
      if (self%items(i)%name == name) then
        index_of = i
        return
      end if
    end do
  end function index_of

  pure logical function has(self, name)
    class(pair_list_t), intent(in) :: self
    character(len=*), intent(in) :: name
    has = self%index_of(name) > 0
  end function has

  !> Primer valor con ese nombre, o cadena vacía. Usa `has` para distinguir ausente de vacío.
  pure function get(self, name) result(value)
    class(pair_list_t), intent(in) :: self
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    integer :: position

    position = self%index_of(name)
    if (position > 0) then
      value = self%items(position)%value
    else
      value = ''
    end if
  end function get

  pure function name_at(self, position) result(name)
    class(pair_list_t), intent(in) :: self
    integer, intent(in) :: position
    character(len=:), allocatable :: name
    name = self%items(position)%name
  end function name_at

  pure function value_at(self, position) result(value)
    class(pair_list_t), intent(in) :: self
    integer, intent(in) :: position
    character(len=:), allocatable :: value
    value = self%items(position)%value
  end function value_at

end module tendroforge_pairs
