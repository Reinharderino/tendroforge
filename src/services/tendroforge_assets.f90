!> Archivos estáticos del framework (fuentes, hoja de estilos del tema) en /_tf/assets/{archivo}.
!>
!> Se cargan en memoria al arrancar desde ASSETS_DIR: no se lee el disco en cada petición y funciona
!> con un disco de solo lectura. Solo se sirven extensiones conocidas de un único nivel de directorio,
!> sin archivos ocultos; un nombre con barras o "..", aunque venga codificado, no existe. Cada archivo
!> lleva un ETag para responder 304 a quien ya lo tiene.
module tendroforge_assets
  use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_null_char, c_ptr
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t
  use tendroforge_http, only: request_t, response_t
  use tendroforge_log, only: log_error, log_info
  use tendroforge_text, only: from_c_string, to_lower, to_text
  implicit none
  private
  public :: use_assets, ASSETS_PATH

  character(len=*), parameter :: ASSETS_PATH = '/_tf/assets'
  integer, parameter :: MAX_ASSET_BYTES = 4194304
  character(len=*), parameter :: CACHE_CONTROL = 'public, max-age=604800'

  type :: asset_t
    character(len=:), allocatable :: name, content_type, etag, body
  end type asset_t

  type(asset_t), allocatable, save :: assets(:)

  interface
    type(c_ptr) function tendroforge_list_dir(directory) bind(C)
      import :: c_char, c_ptr
      character(kind=c_char), intent(in) :: directory(*)
    end function tendroforge_list_dir
    subroutine c_free(memory) bind(C, name='free')
      import :: c_ptr
      type(c_ptr), value :: memory
    end subroutine c_free
  end interface

contains

  subroutine use_assets(app, config)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    character(len=:), allocatable :: directory

    directory = 'assets'
    if (allocated(config%assets_dir)) directory = config%assets_dir
    call load(directory)
    call app%get(ASSETS_PATH//'/{file}', serve, summary='Fuentes y hoja de estilos del tema, con ETag.')
  end subroutine use_assets

  subroutine load(directory)
    character(len=*), intent(in) :: directory
    character(len=:), allocatable :: names, name, content_type, body
    type(c_ptr) :: listing
    integer :: start, finish
    logical :: ok

    if (allocated(assets)) deallocate (assets)
    allocate (assets(0))
    listing = tendroforge_list_dir(directory//c_null_char)
    if (.not. c_associated(listing)) then
      call log_error('could not read ASSETS_DIR '//directory)
      return
    end if
    names = from_c_string(listing)
    call c_free(listing)
    if (len(names) == 0) then
      call log_info('ASSETS_DIR '//directory//' is empty or missing; pages fall back to system fonts')
      return
    end if
    start = 1
    do while (start <= len(names))
      finish = start + index(names(start:), achar(10)) - 2
      name = names(start:finish)
      start = finish + 2
      content_type = type_of(name)
      if (len(content_type) == 0 .or. .not. is_safe_name(name)) cycle
      call read_file(directory//'/'//name, body, ok)
      if (ok) call add(name, content_type, body)
    end do
    call log_info('serving '//to_text(size(assets))//' assets from '//directory)
  end subroutine load

  !> Solo estas extensiones; cualquier otro archivo del directorio se ignora.
  pure function type_of(name) result(content_type)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: content_type
    character(len=:), allocatable :: lower
    integer :: dot
    content_type = ''
    dot = index(name, '.', back=.true.)
    if (dot == 0) return
    lower = to_lower(name(dot + 1:))
    select case (lower)
    case ('woff2'); content_type = 'font/woff2'
    case ('css'); content_type = 'text/css; charset=utf-8'
    case ('svg'); content_type = 'image/svg+xml'
    case ('png'); content_type = 'image/png'
    case ('ico'); content_type = 'image/x-icon'
    case ('txt'); content_type = 'text/plain; charset=utf-8'
    end select
  end function type_of

  pure logical function is_safe_name(name)
    character(len=*), intent(in) :: name
    is_safe_name = len(name) > 0 .and. len(name) <= 100
    if (.not. is_safe_name) return
    is_safe_name = name(1:1) /= '.' .and. index(name, '/') == 0 .and. index(name, '\') == 0 .and. &
                   index(name, '..') == 0 .and. &
                   verify(name, 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789._-') == 0
  end function is_safe_name

  subroutine read_file(path, body, ok)
    character(len=*), intent(in) :: path
    character(len=:), allocatable, intent(out) :: body
    logical, intent(out) :: ok
    integer :: unit, size_bytes, status

    body = ''
    ok = .false.
    inquire (file=path, size=size_bytes)
    if (size_bytes < 0 .or. size_bytes > MAX_ASSET_BYTES) return
    open (newunit=unit, file=path, access='stream', form='unformatted', action='read', status='old', iostat=status)
    if (status /= 0) return
    deallocate (body)
    allocate (character(len=size_bytes) :: body)
    if (size_bytes > 0) read (unit, iostat=status) body
    close (unit)
    ok = status == 0
  end subroutine read_file

  !> Sin `[assets, nuevo]`: gfortran pierde memoria con ese constructor.
  subroutine add(name, content_type, body)
    character(len=*), intent(in) :: name, content_type, body
    type(asset_t), allocatable :: grown(:)
    integer :: i

    allocate (grown(size(assets) + 1))
    do i = 1, size(assets)
      call move_alloc(assets(i)%name, grown(i)%name)
      call move_alloc(assets(i)%content_type, grown(i)%content_type)
      call move_alloc(assets(i)%etag, grown(i)%etag)
      call move_alloc(assets(i)%body, grown(i)%body)
    end do
    associate (item => grown(size(grown)))
      item%name = name
      item%content_type = content_type
      item%etag = '"'//etag_of(body)//'"'
      item%body = body
    end associate
    call move_alloc(grown, assets)
  end subroutine add

  !> FNV-1a de 32 bits en hexadecimal: basta para distinguir versiones de un archivo, no es criptográfico.
  !> Se calcula en 64 bits y se recorta a 32 en cada paso: el producto nunca desborda.
  pure function etag_of(body) result(tag)
    use, intrinsic :: iso_fortran_env, only: int64
    character(len=*), intent(in) :: body
    character(len=8) :: tag
    character(len=*), parameter :: HEX = '0123456789abcdef'
    integer(int64), parameter :: MASK = 4294967295_int64
    integer(int64) :: hash
    integer :: i, nibble
    hash = 2166136261_int64
    do i = 1, len(body)
      hash = iand(ieor(hash, int(ichar(body(i:i)), int64))*16777619_int64, MASK)
    end do
    do i = 8, 1, -1
      nibble = int(iand(hash, 15_int64))
      tag(i:i) = HEX(nibble + 1:nibble + 1)
      hash = ishft(hash, -4)
    end do
  end function etag_of

  subroutine serve(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=:), allocatable :: name
    integer :: i

    name = request%param('file')
    if (is_safe_name(name) .and. allocated(assets)) then
      do i = 1, size(assets)
        if (assets(i)%name /= name .or. len(assets(i)%name) /= len(name)) cycle
        call response%add_header('ETag', assets(i)%etag)
        call response%add_header('Cache-Control', CACHE_CONTROL)
        if (request%header('if-none-match') == assets(i)%etag) then
          response%status = 304
        else
          call response%bytes(assets(i)%content_type, assets(i)%body)
        end if
        return
      end do
    end if
    call response%problem(404, 'El recurso no existe')
  end subroutine serve

end module tendroforge_assets
