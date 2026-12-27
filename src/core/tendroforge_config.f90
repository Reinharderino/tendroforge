!> Configuración por variables de entorno, la forma nativa en Kubernetes y ECS.
module tendroforge_config
  use, intrinsic :: iso_c_binding, only: c_int
  use tendroforge_error, only: error_t, fail
  use tendroforge_text, only: to_text
  implicit none
  private
  public :: config_t, load_config

  type :: config_t
    character(len=:), allocatable :: host
    integer :: port = 0
    integer :: max_body_bytes = 0
    integer :: max_connections = 0
    integer :: idle_timeout_s = 0
    integer :: shutdown_grace_s = 0
    integer :: workers = 0
  end type config_t

  integer, parameter :: MAX_WORKERS = 256

  interface
    integer(c_int) function tendroforge_cpu_count() bind(C)
      import :: c_int
    end function tendroforge_cpu_count
  end interface

contains

  !> Un valor inválido es un error: arrancar con otra configuración sería peor que no arrancar.
  subroutine load_config(config, error)
    type(config_t), intent(out) :: config
    type(error_t), allocatable, intent(out) :: error

    config%host = read_text('TENDROFORGE_HOST', '0.0.0.0')
    call read_integer('TENDROFORGE_PORT', 8080, 1, 65535, config%port, error)
    if (allocated(error)) return
    call read_integer('TENDROFORGE_MAX_BODY_BYTES', 1048576, 0, 104857600, config%max_body_bytes, error)
    if (allocated(error)) return
    call read_integer('TENDROFORGE_MAX_CONNECTIONS', 1000, 1, 60000, config%max_connections, error)
    if (allocated(error)) return
    call read_integer('TENDROFORGE_IDLE_TIMEOUT_S', 30, 1, 3600, config%idle_timeout_s, error)
    if (allocated(error)) return
    call read_integer('TENDROFORGE_SHUTDOWN_GRACE_S', 20, 0, 3600, config%shutdown_grace_s, error)
    if (allocated(error)) return
    call read_integer('TENDROFORGE_WORKERS', min(int(tendroforge_cpu_count()), MAX_WORKERS), 1, MAX_WORKERS, &
                      config%workers, error)
  end subroutine load_config

  function read_text(name, default) result(value)
    character(len=*), intent(in) :: name, default
    character(len=:), allocatable :: value
    integer :: length

    call get_environment_variable(name, length=length)
    if (length == 0) then
      value = default
    else
      allocate (character(len=length) :: value)
      call get_environment_variable(name, value)
    end if
  end function read_text

  subroutine read_integer(name, default, minimum, maximum, value, error)
    character(len=*), intent(in) :: name
    integer, intent(in) :: default, minimum, maximum
    integer, intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: text
    integer :: status

    value = default
    text = read_text(name, '')
    if (len(text) == 0) return
    status = 1
    ! `read` acepta formas como "80 80" o "8*1": primero se exige que sean solo dígitos.
    if (verify(text, '0123456789') == 0) read (text, *, iostat=status) value
    if (status == 0) then
      if (value >= minimum .and. value <= maximum) return
    end if
    call fail(error, 'config.invalid', name//' debe ser un entero entre '// &
              to_text(minimum)//' y '//to_text(maximum)//'; se recibió "'//text//'"')
  end subroutine read_integer

end module tendroforge_config
