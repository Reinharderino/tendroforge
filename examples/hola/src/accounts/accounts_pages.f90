!> Páginas HTML de cuenta, servidas por el framework: /entrar, /panel y /salir. Sin JavaScript: formularios
!> clásicos con el token CSRF en un campo oculto. Todo texto ajeno pasa por html_escape.
module accounts_pages
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, change_password, csrf_token, current_user_id, db_query, error_t, html_escape, &
                         login, logout, pair_list_t, request_t, response_t, result_t, sql_params_t
  implicit none
  private
  public :: register_account_pages

  character(len=*), parameter :: STYLE = &
    '<style>'// &
    ':root{--paper:#f4ead3;--ink:#2b2118;--soft:#6b5a48;--rule:#b8c9a8;--forge:#d9481c}'// &
    '*{box-sizing:border-box}html{background:#e9dcbc}'// &
    'body{margin:0 auto;max-width:56ch;min-height:100vh;padding:2.5em 3ch 4em;color:var(--ink);'// &
    'font:15px/1.6 "IBM Plex Mono",ui-monospace,Menlo,monospace;background:repeating-linear-gradient('// &
    'to bottom,transparent 0 calc(1.6em - 1px),var(--rule) calc(1.6em - 1px) 1.6em),var(--paper);'// &
    'box-shadow:0 0 0 1px #d6c7a2,0 30px 80px -30px rgba(43,33,24,.45)}'// &
    'a{color:var(--ink);text-decoration-color:var(--forge);text-decoration-thickness:2px}'// &
    'h1{font:400 44px/1 "Instrument Serif",Georgia,serif;margin:.6em 0 .2em}h1 em{color:var(--forge)}'// &
    '.c{color:#7f9c6e;font-size:12px;letter-spacing:.06em}form{margin:1.4em 0}'// &
    'label{display:block;margin:.9em 0 .2em;font-size:13px;color:var(--soft)}'// &
    'input{width:100%;font:inherit;padding:.45em .6ch;border:0;border-bottom:2px solid var(--ink);'// &
    'background:#fbf5e6}input:focus{outline:3px solid #ff8a3d;outline-offset:2px}'// &
    'button{margin-top:1.2em;font:600 13px inherit;font-family:inherit;letter-spacing:.08em;'// &
    'text-transform:uppercase;background:var(--forge);color:#fff8ec;border:0;padding:.7em 2ch;'// &
    'cursor:pointer;box-shadow:3px 3px 0 var(--ink)}button.plain{background:none;color:var(--ink);'// &
    'box-shadow:none;border:1px solid var(--ink)}'// &
    '.msg{padding:.6em 1.5ch;border-left:5px solid var(--forge);background:#fbf5e6}'// &
    '.ok{border-color:#3f7d3a}</style>'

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
           '<title>'//title//' · TendroForge</title>'// &
           '<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=IBM+Plex+Mono:wght@400;600'// &
           '&family=Instrument+Serif&display=swap">'//STYLE//'<main>'// &
           '<p class="c">C ──── <a href="/">TendroForge</a> · cuenta</p>'//content//'</main></html>'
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
      '<p class="c">C     contraseña con Argon2id · sesión en cookie __Host- · CSRF en cada formulario</p>')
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

  !> Resumen de la cuenta. Cambiar la contraseña es opcional y va en su propia página.
  function panel(request, notice, kind) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: notice, kind
    character(len=:), allocatable :: html
    html = page('Panel', '<h1>Hola, <em>'//html_escape(email_of(request))//'</em></h1>'//message(notice, kind)// &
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
