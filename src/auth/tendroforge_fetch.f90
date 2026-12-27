!> Peticiones HTTP salientes (hoy, solo hacia proveedores OIDC). Solo https, salvo http hacia esta misma
!> máquina para desarrollo y pruebas.
module tendroforge_fetch
  use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_int, c_long, c_null_char, c_ptr
  use tendroforge_error, only: error_t, fail
  use tendroforge_text, only: from_c_buffer
  implicit none
  private
  public :: fetch, is_allowed_url

  interface
    integer(c_long) function tendroforge_fetch_get(url, body, body_length) bind(C)
      import :: c_char, c_int, c_long, c_ptr
      character(kind=c_char), intent(in) :: url(*)
      type(c_ptr), intent(out) :: body
      integer(c_int), intent(out) :: body_length
    end function tendroforge_fetch_get
    integer(c_long) function tendroforge_http_fetch(url, form, body, body_length) bind(C)
      import :: c_char, c_int, c_long, c_ptr
      character(kind=c_char), intent(in) :: url(*), form(*)
      type(c_ptr), intent(out) :: body
      integer(c_int), intent(out) :: body_length
    end function tendroforge_http_fetch
    subroutine c_free(memory) bind(C, name='free')
      import :: c_ptr
      type(c_ptr), value :: memory
    end subroutine c_free
  end interface

contains

  pure logical function is_allowed_url(url)
    character(len=*), intent(in) :: url
    integer :: host_end
    is_allowed_url = index(url, 'https://') == 1 .and. len(url) > 8
    if (is_allowed_url) return
    ! http solo hacia esta máquina, y que el host no siga con otro nombre (http://localhost.evil.example).
    if (index(url, 'http://localhost') == 1) then
      host_end = 17
    else if (index(url, 'http://127.0.0.1') == 1) then
      host_end = 17
    else
      return
    end if
    is_allowed_url = len(url) < host_end
    if (.not. is_allowed_url) is_allowed_url = url(host_end:host_end) == ':' .or. url(host_end:host_end) == '/'
  end function is_allowed_url

  !> GET, o POST de formulario si `form` viene. `status` 0 significa que no hubo respuesta.
  subroutine fetch(url, status, body, error, form)
    character(len=*), intent(in) :: url
    integer, intent(out) :: status
    character(len=:), allocatable, intent(out) :: body
    type(error_t), allocatable, intent(out) :: error
    character(len=*), intent(in), optional :: form
    type(c_ptr) :: raw
    integer(c_int) :: length

    status = 0
    body = ''
    if (.not. is_allowed_url(url)) then
      call fail(error, 'fetch.insecure_url', 'Solo se admiten URLs https: '//url)
      return
    end if
    if (present(form)) then
      status = int(tendroforge_http_fetch(url//c_null_char, form//c_null_char, raw, length))
    else
      status = int(tendroforge_fetch_get(url//c_null_char, raw, length))
    end if
    if (c_associated(raw)) then
      body = from_c_buffer(raw, int(length))
      call c_free(raw)
    end if
    if (status == 0) call fail(error, 'fetch.failed', 'Sin respuesta de '//url//': '//body)
  end subroutine fetch

end module tendroforge_fetch
