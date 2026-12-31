!> Piezas comunes de las páginas de /admin: el marco con la navegación, avisos, formularios de un botón
!> y lectura de identificadores. HTML puro sin JavaScript; todo texto ajeno pasa por html_escape.
module tendroforge_admin_html
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_auth, only: csrf_token, has_permission
  use tendroforge_http, only: request_t, response_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: html_escape
  implicit none
  private
  public :: admin_page, notice, csrf_field, post_button, parse_id, lease_value, hidden, cell, read_admin_form, chip, &
            choose

  character(len=*), parameter :: SECTIONS(6) = [character(len=7) :: 'users', 'roles', 'clients', 'oidc', 'jobs', 'audit']
  character(len=*), parameter :: LABELS(6) = [character(len=16) :: 'Usuarios', 'Roles', 'Clientes de API', 'OIDC', 'Trabajos', &
                                                                   'Auditoría']

contains

  !> Responde la página completa. La navegación muestra solo las secciones que el usuario puede abrir.
  subroutine admin_page(request, response, title, content, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: title, content
    integer, intent(in), optional :: status
    character(len=:), allocatable :: nav
    integer :: i

    nav = ''
    do i = 1, size(SECTIONS)
      if (has_permission(request, 'admin.'//trim(SECTIONS(i)))) &
        nav = nav//'<a href="/admin/'//trim(SECTIONS(i))//'">'//trim(LABELS(i))//'</a>'
    end do
    call response%html('<!doctype html><html lang="es"><meta charset="utf-8">'// &
      '<meta name="viewport" content="width=device-width,initial-scale=1">'// &
      '<title>'//html_escape(title)//' · Administración</title><meta name="theme-color" content="#0c0a07">'// &
      '<link rel="stylesheet" href="/_tf/assets/tf.css"><body class="doc-page admin">'// &
      '<header class="admin-bar"><p class="kicker"><a href="/admin">TendroForge · administración</a></p>'// &
      '<nav>'//nav//'</nav></header><main class="doc"><h1>'//html_escape(title)//'</h1>'// &
      content//'</main></body></html>', status)
    ! Las páginas muestran datos de cuentas y, una vez, secretos: que no queden en cachés.
    call response%add_header('Cache-Control', 'no-store')
  end subroutine admin_page

  function notice(text, ok) result(html)
    character(len=*), intent(in) :: text
    logical, intent(in) :: ok
    character(len=:), allocatable :: html
    html = ''
    if (len(text) == 0) return
    if (ok) then
      html = '<p class="msg ok" role="status">'//html_escape(text)//'</p>'
    else
      html = '<p class="msg" role="alert">'//html_escape(text)//'</p>'
    end if
  end function notice

  function csrf_field(request) result(html)
    type(request_t), intent(in) :: request
    character(len=:), allocatable :: html
    html = '<input type="hidden" name="_csrf" value="'//html_escape(csrf_token(request))//'">'
  end function csrf_field

  function hidden(name, value) result(html)
    character(len=*), intent(in) :: name, value
    character(len=:), allocatable :: html
    html = '<input type="hidden" name="'//name//'" value="'//html_escape(value)//'">'
  end function hidden

  !> Un formulario de un solo botón: acciones como deshabilitar, quitar o rotar.
  function post_button(request, action, label, fields) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: action, label
    character(len=*), intent(in), optional :: fields  !< campos ocultos ya armados con `hidden`
    character(len=:), allocatable :: html
    html = '<form method="post" action="'//html_escape(action)//'" class="inline">'//csrf_field(request)
    if (present(fields)) html = html//fields
    html = html//'<button class="plain small">'//label//'</button></form>'
  end function post_button

  !> Etiqueta con su botón para quitarla, en un solo bloque.
  function chip(request, label, action, fields) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: label, action, fields
    character(len=:), allocatable :: html
    html = '<span class="chip">'//html_escape(label)//'<form method="post" action="'//html_escape(action)// &
           '" class="inline">'//csrf_field(request)//fields//'<button class="x" aria-label="Quitar '// &
           html_escape(label)//'">×</button></form></span>'
  end function chip

  !> Primera opción de un <select> obligatorio: sin ella, el navegador preseleccionaría la primera de verdad.
  function choose(prompt) result(html)
    character(len=*), intent(in) :: prompt
    character(len=:), allocatable :: html
    html = '<option value="" disabled selected>'//prompt//'</option>'
  end function choose

  function cell(text) result(html)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: html
    html = '<td>'//html_escape(text)//'</td>'
  end function cell

  !> Un identificador positivo de la URL. Cualquier otra cosa no es un id: la página responde 404.
  subroutine parse_id(text, id, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(out) :: id
    logical, intent(out) :: ok
    integer :: status
    id = 0
    ok = len(text) > 0 .and. len(text) <= 18 .and. verify(text, '0123456789') == 0
    if (.not. ok) return
    read (text, *, iostat=status) id
    ok = status == 0 .and. id > 0
  end subroutine parse_id

  !> El vencimiento de un rol desde <input type="datetime-local"> ("2027-01-31T18:00"), en UTC.
  !> Vacío: permanente. Lo demás se pasa tal cual y lo valida PostgreSQL al asignar.
  function lease_value(text) result(value)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: value
    value = trim(text)
    if (len(value) == 16) value = value//':00Z'
  end function lease_value

  logical function read_admin_form(request, response, form)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t), intent(out) :: form
    call request%read_form(form, read_admin_form)
    if (.not. read_admin_form) call response%problem(400, 'El formulario no es válido')
  end function read_admin_form

end module tendroforge_admin_html
