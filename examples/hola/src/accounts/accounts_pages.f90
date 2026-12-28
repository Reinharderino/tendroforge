!> Páginas HTML de cuenta, servidas por el framework: /entrar, /panel y /salir. Sin JavaScript: formularios
!> clásicos con el token CSRF en un campo oculto. Todo texto ajeno pasa por html_escape.
module accounts_pages
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t, change_password, csrf_token, current_user_id, db_query, error_t, html_escape, &
                         login, logout, pair_list_t, request_t, response_t, result_t, sql_params_t
  implicit none
  private
  public :: register_account_pages

  !> Mismo tema que la landing: micelio bioluminiscente sobre tierra oscura.
  character(len=*), parameter :: STYLE = &
    '<style>'// &
    ':root{--soil:#0c0a07;--soil2:#15110c;--bone:#efe6d2;--dim:#b5a98f;--faint:#7d715d;--hypha:#c9f59a;'// &
    '--spore:#f2b45a;--rot:#c8553d}*{box-sizing:border-box}html{background:var(--soil)}'// &
    'body{margin:0;min-height:100vh;display:grid;place-items:center;padding:6vh 6vw;color:var(--bone);'// &
    'font:300 16px/1.6 Fraunces,Georgia,serif;font-variation-settings:"SOFT" 100,"WONK" 1;background:'// &
    'radial-gradient(700px 500px at 85% 10%,rgba(242,180,90,.10),transparent 60%),'// &
    'radial-gradient(800px 600px at 0% 100%,rgba(201,245,154,.08),transparent 60%),'// &
    'url("data:image/svg+xml,%3Csvg xmlns=%27http://www.w3.org/2000/svg%27 viewBox=%270 0 600 600%27%3E%3'// &
    'Cg fill=%27none%27 stroke=%27%23c9f59a%27 stroke-width=%271%27 opacity=%27.22%27%3E%3Cpath d=%27M-20'// &
    ' 420C90 380 140 300 230 310S380 410 470 360 590 250 640 270%27/%3E%3Cpath d=%27M60 640C80 520 160 47'// &
    '0 200 400S230 250 300 190 420 120 470 -20%27/%3E%3Cpath d=%27M230 310C260 250 330 240 360 180M200 40'// &
    '0C140 430 90 500 20 520M470 360C500 420 560 450 620 520%27/%3E%3C/g%3E%3Cg fill=%27%23f2b45a%27%3E%3'// &
    'Ccircle cx=%27230%27 cy=%27310%27 r=%273%27/%3E%3Ccircle cx=%27470%27 cy=%27360%27 r=%273%27/%3E%3Cc'// &
    'ircle cx=%27200%27 cy=%27400%27 r=%272.5%27/%3E%3C/g%3E%3C/svg%3E") center/cover no-repeat,var(--soi'// &
    'l)}'// &
    'main{width:100%;max-width:440px;padding:38px 36px 30px;border-radius:24px;background:rgba(21,17,12,.'// &
    '78);'// &
    'border:1px solid rgba(201,245,154,.16);backdrop-filter:blur(8px);'// &
    'box-shadow:0 40px 100px -40px rgba(201,245,154,.25),inset 0 1px 0 rgba(239,230,210,.05)}'// &
    'a{color:var(--hypha);text-underline-offset:4px}a:hover{color:var(--bone)}'// &
    '.k{font:400 10px "Martian Mono",monospace;letter-spacing:.26em;text-transform:uppercase;color:var(--'// &
    'spore);margin:0}'// &
    '.k a{color:var(--spore);text-decoration:none}'// &
    'h1{font-weight:300;font-size:46px;line-height:1;letter-spacing:-.02em;margin:.35em 0 .5em}'// &
    'h1 em{font-style:italic;font-weight:500;color:var(--hypha);text-shadow:0 0 30px rgba(201,245,154,.3)'// &
    '}'// &
    'p{color:var(--dim)}form{margin:1.2em 0}'// &
    'label{display:block;margin:1em 0 .35em;font:400 10px "Martian Mono",monospace;letter-spacing:.18em;'// &
    'text-transform:uppercase;color:var(--faint)}'// &
    'input{width:100%;font:400 15px "Martian Mono",monospace;color:var(--bone);padding:.8em 1.1em;border-'// &
    'radius:14px;'// &
    'border:1px solid rgba(239,230,210,.18);background:var(--soil)}'// &
    'input:focus{outline:none;border-color:var(--hypha);box-shadow:0 0 0 4px rgba(201,245,154,.12)}'// &
    'button{margin-top:1.5em;width:100%;font:600 12px "Martian Mono",monospace;letter-spacing:.16em;'// &
    'text-transform:uppercase;border:0;border-radius:999px;padding:1em;cursor:pointer;color:var(--soil);'// &
    'background:var(--hypha);box-shadow:0 0 30px rgba(201,245,154,.25)}button:hover{background:var(--bone'// &
    ')}'// &
    'button.plain{background:none;color:var(--dim);border:1px solid rgba(239,230,210,.2);box-shadow:none}'// &
    'button.plain:hover{color:var(--bone);border-color:var(--bone)}'// &
    'button:focus-visible,input:focus-visible,a:focus-visible{outline:2px solid var(--spore);outline-offs'// &
    'et:3px}'// &
    '.msg{padding:.8em 1.1em;border-radius:14px;color:var(--bone);background:rgba(200,85,61,.14);'// &
    'border:1px solid rgba(200,85,61,.5)}.ok{background:rgba(201,245,154,.1);border-color:rgba(201,245,15'// &
    '4,.45)}'// &
    '.note{font:400 10px/1.7 "Martian Mono",monospace;color:var(--faint);margin-top:1.6em}'// &
    '.who{font:400 14px "Martian Mono",monospace;color:var(--hypha);overflow-wrap:anywhere;margin:-.4em 0 1em}'// &
    '</style>'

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
           '<meta name="theme-color" content="#0c0a07">'// &
           '<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Fraunces:ital,opsz,wght,SOFT,WONK'// &
           '@0,9..144,300..600,50..100,1;1,9..144,300..600,50..100,1&family=Martian+Mono:wght@400;600&display=swap">'// &
           STYLE//'<main><p class="k"><a href="/">← TendroForge</a> · cuenta</p>'//content//'</main></html>'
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

  !> Resumen de la cuenta. Cambiar la contraseña es opcional y va en su propia página.
  function panel(request, notice, kind) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: notice, kind
    character(len=:), allocatable :: html
    html = page('Panel', '<h1>Tu <em>cuenta</em></h1><p class="who">'//html_escape(email_of(request))//'</p>'// &
      message(notice, kind)// &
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
