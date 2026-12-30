!> Un bloque `entity` ya leído. Lo llena forge_entity y lo consume forge_entity_code.
module forge_entity_model
  use forge_schema, only: table_info_t
  implicit none
  public
  private :: table_info_t

  integer, parameter :: OP_LIST = 1, OP_SHOW = 2, OP_CREATE = 3, OP_UPDATE = 4, OP_DELETE = 5
  character(len=*), parameter :: OPERATIONS(5) = [character(len=6) :: 'list', 'show', 'create', 'update', 'delete']
  integer, parameter :: HOOK_VALIDATE = 1, HOOK_CREATE = 2, HOOK_UPDATE = 3, HOOK_DELETE = 4
  character(len=*), parameter :: HOOKS(4) = &
    [character(len=13) :: 'validate', 'before_create', 'before_update', 'before_delete']

  integer, parameter :: DEFAULT_PAGE = 20, DEFAULT_MAX_PAGE = 100

  type :: operation_t
    logical :: declared = .false.
    !> Argumento `permission=` ya escrito en Fortran; vacío si la operación es pública.
    character(len=:), allocatable :: access
  end type operation_t

  type :: text_t
    character(len=:), allocatable :: text
  end type text_t

  type :: entity_t
    character(len=:), allocatable :: name, path
    type(table_info_t) :: table
    type(operation_t) :: operations(5)
    logical :: hooks(4) = .false.
    logical :: audited = .false.
    integer :: page_size = DEFAULT_PAGE, max_page_size = DEFAULT_MAX_PAGE
    integer :: key = 0
    logical, allocatable :: filtered(:), searched(:), read_only(:), hidden(:)
    integer, allocatable :: ordered(:)     !< columnas en orden de aparición
    logical, allocatable :: descending(:)
    integer :: order_count = 0
    ! Páginas HTML
    character(len=:), allocatable :: pages, title
    type(text_t), allocatable :: labels(:)
    integer, allocatable :: shown(:)       !< columnas de la tabla, en orden
    integer :: shown_count = 0
    type(text_t), allocatable :: reference_label(:)  !< columna que se muestra de la tabla referida
    logical :: page_words = .false.        !< hay title, label, columns o reference
  end type entity_t

end module forge_entity_model
