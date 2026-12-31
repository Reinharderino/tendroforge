!> Páginas HTML de cuenta, servidas por el framework: /entrar, /panel y /salir. El tema es el tf.css que
!> sirve el framework en /_tf/assets. Sin JavaScript: formularios
!> clásicos con el token CSRF en un campo oculto. Todo texto ajeno pasa por html_escape.
module accounts_pages
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, change_password, csrf_token, current_user_id, db_query, error_t, has_permission, &
                         html_escape, login, logout, pair_list_t, request_t, response_t, result_t, route_info_t, &
                         served_routes, sql_params_t, AUTHENTICATED
  implicit none
  private
  public :: register_account_pages, section_links

contains

  subroutine register_account_pages(app)
    type(app_t), intent(inout) :: app
    call app%get('/entrar', show_login)
    call app%post('/entrar', submit_login)
    call app%get('/panel', show_panel)
    call app%get('/panel/clave', show_password)
    call app%post('/panel/clave', submit_password)
    call app%post('/salir', submit_logout)
  end subroutine register_account_pages

  function page(title, content) result(html)
    character(len=*), intent(in) :: title, content
    character(len=:), allocatable :: html
    html = '<!doctype html><html lang="es"><meta charset="utf-8">'// &
           '<meta name="viewport" content="width=device-width,initial-scale=1">'// &
           '<title>'//title//' · TendroForge</title><meta name="theme-color" content="#0c0a07">'// &
           '<link rel="stylesheet" href="/_tf/assets/tf.css">'// &
           '<body class="card-page"><main class="card"><p class="kicker"><a href="/">← TendroForge</a> · cuenta</p>'// &
           content//'</main></body></html>'
  end function page

  function message(text, kind) result(html)
    character(len=*), intent(in) :: text, kind
    character(len=:), allocatable :: html
    html = ''
    if (len(text) > 0) html = '<p class="msg '//kind//'" role="alert">'//html_escape(text)//'</p>'
  end function message

  function login_form(email, notice) result(html)
    character(len=*), intent(in) :: email, notice
    character(len=:), allocatable :: html
    html = page('Entrar', '<h1>Entrar a <em>Forge</em></h1>'//message(notice, '')// &
      '<form method="post" action="/entrar">'// &
      '<label for="email">Email</label><input id="email" name="email" type="email" required '// &
      'autocomplete="username" value="'//html_escape(email)//'">'// &
      '<label for="password">Contraseña</label><input id="password" name="password" type="password" '// &
      'required autocomplete="current-password">'// &
      '<button>Entrar</button></form>'// &
      '<p class="note">Contraseña con Argon2id · sesión en cookie __Host- · CSRF en cada formulario</p>')
  end function login_form

  subroutine show_login(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (current_user_id(request) > 0) then
      call response%redirect('/panel')
    else
      call response%html(login_form('', ''))
    end if
  end subroutine show_login

  subroutine submit_login(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    logical :: ok

    call request%read_form(form, ok)
    if (.not. ok) then
      call response%html(login_form('', 'El formulario no es válido'), 400)
      return
    end if
    call login(request, response, form%get('email'), form%get('password'), error)
    if (.not. allocated(error)) then
      call response%redirect('/panel')
      return
    end if
    select case (error%code)
    case ('auth.invalid_credentials'); call response%html(login_form(form%get('email'), error%message), 401)
    case ('auth.throttled'); call response%html(login_form(form%get('email'), error%message), 429)
    case default; call response%html(login_form(form%get('email'), 'No se pudo iniciar sesión'), 503)
    end select
  end subroutine submit_login

  !> Sin sesión, al login: una página no responde 401 como la API, redirige.
  subroutine show_panel(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (current_user_id(request) <= 0) then
      call response%redirect('/entrar')
      return
    end if
    if (request%query%has('clave')) then
      call response%html(panel(request, 'Contraseña cambiada. Tus otras sesiones se cerraron.', 'ok'))
    else
      call response%html(panel(request, '', ''))
    end if
  end subroutine show_panel

  function email_of(request) result(email)
    type(request_t), intent(in) :: request
    character(len=:), allocatable :: email
    type(sql_params_t) :: params
    type(result_t) :: account
    type(error_t), allocatable :: error

    email = ''
    call params%add(current_user_id(request))
    call db_query('SELECT email FROM tf_users WHERE id = $1', params, account, error)
    if (.not. allocated(error)) then
      if (account%rows() == 1) email = account%as_text(1, 'email')
    end if
  end function email_of

  function hidden_csrf(request) result(html)
    type(request_t), intent(in) :: request
    character(len=:), allocatable :: html
    html = '<input type="hidden" name="_csrf" value="'//html_escape(csrf_token(request))//'">'
  end function hidden_csrf

  !> Las secciones que esta sesión puede abrir: cada GET sin parámetros que pide un permiso que la sesión tiene (o solo
  !> sesión), sin las de la cuenta, la API JSON ni lo interno. Una subpágina no se lista si su sección ya está.
  function section_links(request, routes) result(html)
    type(request_t), intent(in) :: request
    type(route_info_t), intent(in) :: routes(:)
    character(len=:), allocatable :: html, shown, label
    integer :: i

    html = ''
    shown = ' '
    do i = 1, size(routes)
      associate (route => routes(i))
        if (route%method /= 'GET' .or. index(route%pattern, '{') > 0) cycle
        if (len(route%permission) == 0) cycle                    ! lo público ya está a la vista
        if (route%permission /= AUTHENTICATED .and. .not. has_permission(request, route%permission)) cycle
        if (is_internal(route%pattern) .or. inside_shown(route%pattern, shown)) cycle
        label = route%summary
        if (len(label) == 0) label = route%pattern
        html = html//'<li><a href="'//html_escape(route%pattern)//'">'//html_escape(route%pattern)//'</a> '// &
               '<span>'//html_escape(label)//'</span></li>'
        shown = shown//route%pattern//' '
      end associate
    end do
    if (len(html) == 0) then
      html = '<p class="muted">Todavía no tienes permisos sobre ninguna sección. Un administrador te los da en '// &
             '<code>/admin</code>, con un rol.</p>'
    else
      html = '<h2>Puedes abrir</h2><ul class="sections">'//html//'</ul>'
    end if
  end function section_links

  !> La cuenta, la API JSON, los archivos del tema, las sondas y los flujos de login no son secciones.
  pure logical function is_internal(pattern)
    character(len=*), intent(in) :: pattern
    is_internal = index(pattern, '/api/') == 1 .or. index(pattern, '/_tf/assets') == 1 .or. index(pattern, '/health/') == 1 &
                  .or. index(pattern, '/auth/') == 1 .or. index(pattern, '/oauth/') == 1 .or. index(pattern, '/panel') == 1
  end function is_internal

  !> ¿Es una subpágina de algo ya listado? `/admin/users` cuando ya está `/admin`.
  pure logical function inside_shown(pattern, shown)
    character(len=*), intent(in) :: pattern, shown
    integer :: start, finish

    inside_shown = .false.
    start = 2
    do while (start < len(shown))
      finish = start + index(shown(start:), ' ') - 2
      if (index(pattern, shown(start:finish)//'/') == 1) then
        inside_shown = .true.
        return
      end if
      start = finish + 2
    end do
  end function inside_shown

  !> Resumen de la cuenta. Cambiar la contraseña es opcional y va en su propia página.
  function panel(request, notice, kind) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: notice, kind
    character(len=:), allocatable :: html
    html = page('Panel', '<h1>Tu <em>cuenta</em></h1><p class="who">'//html_escape(email_of(request))//'</p>'// &
      message(notice, kind)//section_links(request, served_routes())// &
      '<p>Sesión iniciada. Vence tras una hora sin uso, y a las doce horas en cualquier caso.</p>'// &
      '<p><a href="/panel/clave">Cambiar contraseña</a></p>'// &
      '<form method="post" action="/salir">'//hidden_csrf(request)//'<button class="plain">Salir</button></form>')
  end function panel

  subroutine show_password(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (current_user_id(request) <= 0) then
      call response%redirect('/entrar')
      return
    end if
    call response%html(password_form(request, ''))
  end subroutine show_password

  function password_form(request, notice) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: notice
    character(len=:), allocatable :: html, email
    email = email_of(request)
    html = page('Cambiar contraseña', '<h1>Cambiar <em>contraseña</em></h1>'//message(notice, '')// &
      '<p>Al cambiarla se cierran tus otras sesiones.</p>'// &
      '<form method="post" action="/panel/clave">'//hidden_csrf(request)// &
      '<input type="text" name="username" value="'//html_escape(email)// &
      '" autocomplete="username" hidden>'// &
      '<label for="actual">Contraseña actual</label><input id="actual" name="actual" type="password" '// &
      'required autocomplete="current-password">'// &
      '<label for="nueva">Nueva contraseña (12 caracteres o más)</label><input id="nueva" name="nueva" '// &
      'type="password" required minlength="12" autocomplete="new-password">'// &
      '<label for="repetida">Repite la nueva</label><input id="repetida" name="repetida" type="password" '// &
      'required minlength="12" autocomplete="new-password">'// &
      '<button>Cambiar contraseña</button></form>'// &
      '<p><a href="/panel">Volver al panel</a></p>')
  end function password_form

  subroutine submit_password(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    logical :: ok

    if (current_user_id(request) <= 0) then
      call response%redirect('/entrar')
      return
    end if
    call request%read_form(form, ok)
    if (.not. ok) then
      call response%html(password_form(request, 'El formulario no es válido'), 400)
      return
    end if
    if (form%get('nueva') /= form%get('repetida') .or. len(form%get('nueva')) /= len(form%get('repetida'))) then
      call response%html(password_form(request, 'Las contraseñas nuevas no coinciden'), 422)
      return
    end if
    call change_password(request, response, form%get('actual'), form%get('nueva'), error)
    if (.not. allocated(error)) then
      ! La sesión anterior se cerró: el panel se vuelve a pedir con la cookie nueva y su token CSRF.
      call response%redirect('/panel?clave=cambiada')
      return
    end if
    select case (error%code)
    case ('auth.invalid_credentials'); call response%html(password_form(request, error%message), 401)
    case ('auth.weak_password'); call response%html(password_form(request, error%message), 422)
    case ('auth.throttled'); call response%html(password_form(request, error%message), 429)
    case default; call response%html(password_form(request, 'No se pudo cambiar la contraseña'), 503)
    end select
  end subroutine submit_password

  subroutine submit_logout(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call logout(request, response)
    call response%redirect('/entrar')
  end subroutine submit_logout

end module accounts_pages
