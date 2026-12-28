!> /admin/users: buscar y crear cuentas; en la ficha, deshabilitar, cerrar sesiones, asignar roles con
!> vencimiento y desvincular identidades OIDC. Todo con el permiso admin.users y auditado.
module tendroforge_admin_users
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_admin_html, only: admin_page, cell, csrf_field, hidden, lease_value, notice, parse_id, post_button, &
                                    read_admin_form, choose
  use tendroforge_app, only: app_t
  use tendroforge_audit, only: audit
  use tendroforge_auth, only: assign_role, create_user, remove_role, revoke_sessions, MIN_PASSWORD_LENGTH
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t
  use tendroforge_http, only: request_t, response_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: html_escape, json_string, to_text
  implicit none
  private
  public :: register_admin_users

  character(len=*), parameter :: PERMISSION = 'admin.users'
  character(len=*), parameter :: ADMIN_ROLE = 'admin'
  integer, parameter :: PAGE_SIZE = 200

contains

  subroutine register_admin_users(app)
    type(app_t), intent(inout) :: app
    call app%get('/admin/users', show_users, permission=PERMISSION, summary='Cuentas, con búsqueda por email (q).')
    call app%post('/admin/users', submit_user, permission=PERMISSION, summary='Crea una cuenta con contraseña.')
    call app%get('/admin/users/{id}', show_user, permission=PERMISSION, &
                 summary='Ficha: roles con vencimiento, identidades y sesiones.')
    call app%post('/admin/users/{id}/disable', submit_disable, permission=PERMISSION, &
                  summary='Deshabilita la cuenta y cierra sus sesiones.')
    call app%post('/admin/users/{id}/enable', submit_enable, permission=PERMISSION, summary='Rehabilita la cuenta.')
    call app%post('/admin/users/{id}/sessions/revoke', submit_revoke, permission=PERMISSION, &
                  summary='Cierra todas las sesiones de la cuenta.')
    call app%post('/admin/users/{id}/roles', submit_role, permission=PERMISSION, &
                  summary='Asigna un rol; expires_at vacío es permanente.')
    call app%post('/admin/users/{id}/roles/remove', submit_role_removal, permission=PERMISSION, &
                  summary='Quita un rol.')
    call app%post('/admin/users/{id}/identities/remove', submit_identity_removal, permission=PERMISSION, &
                  summary='Desvincula una identidad OIDC.')
  end subroutine register_admin_users

  ! ---- Lista ----

  subroutine show_users(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call render_users(request, response, '', .true.)
  end subroutine show_users

  subroutine render_users(request, response, message, ok, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: message
    logical, intent(in) :: ok
    integer, intent(in), optional :: status
    type(sql_params_t) :: params
    type(result_t) :: users
    type(error_t), allocatable :: error
    character(len=:), allocatable :: html, query
    integer :: i

    query = trim(request%query%get('q'))
    call params%add(query)
    call db_query('SELECT u.id, u.email, u.disabled, to_char(u.created_at AT TIME ZONE ''UTC'', ''YYYY-MM-DD'') '// &
                  'AS created, coalesce(string_agg(r.name, '' '' ORDER BY r.name) FILTER (WHERE ur.expires_at IS '// &
                  'NULL OR ur.expires_at > now()), '''') AS roles FROM tf_users u '// &
                  'LEFT JOIN tf_user_roles ur ON ur.user_id = u.id LEFT JOIN tf_roles r ON r.id = ur.role_id '// &
                  'WHERE position(lower($1) in lower(u.email)) > 0 GROUP BY u.id ORDER BY u.id LIMIT '// &
                  to_text(PAGE_SIZE), params, users, error)
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if

    html = notice(message, ok)//'<form method="get" action="/admin/users" class="row">'// &
           '<input name="q" type="search" placeholder="Buscar por email" value="'//html_escape(query)//'">'// &
           '<button class="plain small">Buscar</button></form>'// &
           '<table><thead><tr><th>Id</th><th>Email</th><th>Roles vigentes</th><th>Estado</th><th>Alta</th></tr>'// &
           '</thead><tbody>'
    do i = 1, users%rows()
      html = html//'<tr><td>'//users%as_text(i, 'id')//'</td><td><a href="/admin/users/'// &
             users%as_text(i, 'id')//'">'//html_escape(users%as_text(i, 'email'))//'</a></td>'// &
             cell(users%as_text(i, 'roles'))//'<td>'//state(users%as_logical(i, 'disabled'))//'</td>'// &
             cell(users%as_text(i, 'created'))//'</tr>'
    end do
    if (users%rows() == 0) html = html//'<tr><td colspan="5">Ninguna cuenta coincide.</td></tr>'
    html = html//'</tbody></table>'
    if (users%rows() == PAGE_SIZE) html = html//'<p class="note">Se muestran las primeras '// &
                                         to_text(PAGE_SIZE)//'; afina la búsqueda.</p>'
    html = html//'<h2>Nueva cuenta</h2><form method="post" action="/admin/users" class="grid">'// &
           csrf_field(request)//'<label>Email<input name="email" type="email" required></label>'// &
           '<label>Contraseña inicial<input name="password" type="password" required minlength="'// &
           to_text(MIN_PASSWORD_LENGTH)//'" autocomplete="new-password"></label>'// &
           '<button>Crear cuenta</button></form>'
    call admin_page(request, response, 'Usuarios', html, status)
  end subroutine render_users

  function state(disabled) result(html)
    logical, intent(in) :: disabled
    character(len=:), allocatable :: html
    if (disabled) then
      html = '<span class="tag off">deshabilitada</span>'
    else
      html = '<span class="tag">activa</span>'
    end if
  end function state

  subroutine submit_user(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    integer(int64) :: user_id

    if (.not. read_admin_form(request, response, form)) return
    call create_user(form%get('email'), form%get('password'), user_id, error)
    if (allocated(error)) then
      call render_users(request, response, error%message, .false., 422)
      return
    end if
    call audit(request, 'admin.user_created', 'user', to_text(int(user_id)), &
               '{"email":'//json_string(trim(form%get('email')))//'}')
    call response%redirect('/admin/users/'//to_text(int(user_id)))
  end subroutine submit_user

  ! ---- Ficha ----

  subroutine show_user(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64) :: user_id
    if (.not. target_user(request, response, user_id)) return
    call render_user(request, response, user_id, '', .true.)
  end subroutine show_user

  subroutine render_user(request, response, user_id, message, ok, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64), intent(in) :: user_id
    character(len=*), intent(in) :: message
    logical, intent(in) :: ok
    integer, intent(in), optional :: status
    type(sql_params_t) :: params
    type(result_t) :: user, roles, identities, sessions, catalog
    type(error_t), allocatable :: error
    character(len=:), allocatable :: html, base, label
    integer :: i

    call params%add(user_id)
    call db_query('SELECT email, disabled, password_hash IS NOT NULL AS has_password, '// &
                  'to_char(created_at AT TIME ZONE ''UTC'', ''YYYY-MM-DD HH24:MI'') AS created '// &
                  'FROM tf_users WHERE id = $1', params, user, error)
    if (.not. allocated(error)) call db_query('SELECT r.name, coalesce(to_char(ur.expires_at AT TIME ZONE ''UTC'', '// &
      '''YYYY-MM-DD HH24:MI''), '''') AS expires, coalesce(ur.expires_at <= now(), false) AS expired, '// &
      'coalesce(g.email, '''') AS granted_by FROM tf_user_roles ur JOIN tf_roles r ON r.id = ur.role_id '// &
      'LEFT JOIN tf_users g ON g.id = ur.granted_by WHERE ur.user_id = $1 ORDER BY r.name', params, roles, error)
    if (.not. allocated(error)) call db_query('SELECT provider, subject, to_char(created_at AT TIME ZONE ''UTC'', '// &
      '''YYYY-MM-DD'') AS created FROM tf_identities WHERE user_id = $1 ORDER BY provider, subject', &
      params, identities, error)
    if (.not. allocated(error)) call db_query('SELECT count(*) AS open, coalesce(to_char(max(last_seen_at) AT TIME '// &
      'ZONE ''UTC'', ''YYYY-MM-DD HH24:MI''), ''nunca'') AS last_seen FROM tf_sessions '// &
      'WHERE user_id = $1 AND expires_at > now()', params, sessions, error)
    if (.not. allocated(error)) call db_query('SELECT name FROM tf_roles ORDER BY name', result=catalog, error=error)
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if
    if (user%rows() /= 1) then
      call response%problem(404, 'La cuenta no existe')
      return
    end if

    base = '/admin/users/'//to_text(int(user_id))
    html = notice(message, ok)//'<p class="who">'//html_escape(user%as_text(1, 'email'))//'</p>'// &
           '<p>'//state(user%as_logical(1, 'disabled'))//' · alta '//user%as_text(1, 'created')//' UTC · '
    if (user%as_logical(1, 'has_password')) then
      html = html//'con contraseña</p><div class="row">'
    else
      html = html//'solo OIDC</p><div class="row">'
    end if
    if (user%as_logical(1, 'disabled')) then
      html = html//post_button(request, base//'/enable', 'Rehabilitar')
    else
      html = html//post_button(request, base//'/disable', 'Deshabilitar')
    end if
    html = html//'</div>'

    html = html//'<h2>Roles</h2><table><thead><tr><th>Rol</th><th>Vence (UTC)</th><th>Asignado por</th><th></th>'// &
           '</tr></thead><tbody>'
    do i = 1, roles%rows()
      label = roles%as_text(i, 'expires')
      if (len(label) == 0) label = 'permanente'
      if (roles%as_logical(i, 'expired')) label = label//' (vencido)'
      html = html//'<tr>'//cell(roles%as_text(i, 'name'))//cell(label)//cell(roles%as_text(i, 'granted_by'))// &
             '<td>'//post_button(request, base//'/roles/remove', 'Quitar', hidden('role', roles%as_text(i, 'name')))// &
             '</td></tr>'
    end do
    if (roles%rows() == 0) html = html//'<tr><td colspan="4">Sin roles.</td></tr>'
    html = html//'</tbody></table><form method="post" action="'//base//'/roles" class="grid">'//csrf_field(request)// &
           '<label>Rol<select name="role" required>'//choose('Elegir rol…')
    do i = 1, catalog%rows()
      html = html//'<option>'//html_escape(catalog%as_text(i, 'name'))//'</option>'
    end do
    html = html//'</select></label><label>Vence (UTC, vacío: permanente)'// &
           '<input name="expires_at" type="datetime-local"></label><button>Asignar rol</button></form>'

    html = html//'<h2>Sesiones</h2><p>'//sessions%as_text(1, 'open')//' abiertas · última actividad '// &
           sessions%as_text(1, 'last_seen')//'</p><div class="row">'// &
           post_button(request, base//'/sessions/revoke', 'Cerrar todas')//'</div>'

    html = html//'<h2>Identidades vinculadas</h2><table><thead><tr><th>Proveedor</th><th>Sujeto</th><th>Desde</th>'// &
           '<th></th></tr></thead><tbody>'
    do i = 1, identities%rows()
      html = html//'<tr>'//cell(identities%as_text(i, 'provider'))//cell(identities%as_text(i, 'subject'))// &
             cell(identities%as_text(i, 'created'))//'<td>'//post_button(request, base//'/identities/remove', &
             'Desvincular', hidden('provider', identities%as_text(i, 'provider'))// &
             hidden('subject', identities%as_text(i, 'subject')))//'</td></tr>'
    end do
    if (identities%rows() == 0) html = html//'<tr><td colspan="4">Ninguna.</td></tr>'
    html = html//'</tbody></table><p><a href="/admin/audit?target_type=user&amp;target_id='// &
           to_text(int(user_id))//'">Auditoría de esta cuenta</a></p>'
    call admin_page(request, response, 'Cuenta '//to_text(int(user_id)), html, status)
  end subroutine render_user

  ! ---- Acciones ----

  subroutine submit_disable(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: user_id

    if (.not. target_user(request, response, user_id)) return
    if (user_id == request%user_id) then
      call render_user(request, response, user_id, 'No puedes deshabilitar tu propia cuenta', .false., 422)
      return
    end if
    call set_disabled(user_id, .true., error)
    if (.not. allocated(error)) call revoke_sessions(user_id, error)
    call finish(request, response, user_id, error, 'admin.user_disabled', 'Cuenta deshabilitada; sus sesiones se cerraron')
  end subroutine submit_disable

  subroutine submit_enable(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: user_id

    if (.not. target_user(request, response, user_id)) return
    call set_disabled(user_id, .false., error)
    call finish(request, response, user_id, error, 'admin.user_enabled', 'Cuenta rehabilitada')
  end subroutine submit_enable

  subroutine submit_revoke(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: user_id

    if (.not. target_user(request, response, user_id)) return
    call revoke_sessions(user_id, error)
    call finish(request, response, user_id, error, 'admin.sessions_revoked', 'Sesiones cerradas')
  end subroutine submit_revoke

  subroutine submit_role(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    character(len=:), allocatable :: role, expires_at
    integer(int64) :: user_id

    if (.not. target_user(request, response, user_id)) return
    if (.not. read_admin_form(request, response, form)) return
    role = form%get('role')
    expires_at = lease_value(form%get('expires_at'))
    call assign_role(user_id, role, error, expires_at=expires_at, granted_by=request%user_id)
    call finish(request, response, user_id, error, 'admin.role_assigned', 'Rol asignado', &
                '{"role":'//json_string(role)//',"expires_at":'//json_string(expires_at)//'}')
  end subroutine submit_role

  subroutine submit_role_removal(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    character(len=:), allocatable :: role
    integer(int64) :: user_id

    if (.not. target_user(request, response, user_id)) return
    if (.not. read_admin_form(request, response, form)) return
    role = form%get('role')
    ! Quitarse el rol admin a uno mismo deja el sistema sin quien lo administre desde aquí.
    if (user_id == request%user_id .and. role == ADMIN_ROLE .and. len(role) == len(ADMIN_ROLE)) then
      call render_user(request, response, user_id, 'No puedes quitarte el rol admin a ti mismo', .false., 422)
      return
    end if
    call remove_role(user_id, role, error)
    call finish(request, response, user_id, error, 'admin.role_removed', 'Rol quitado', '{"role":'//json_string(role)//'}')
  end subroutine submit_role_removal

  subroutine submit_identity_removal(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    type(sql_params_t) :: params
    integer(int64) :: user_id

    if (.not. target_user(request, response, user_id)) return
    if (.not. read_admin_form(request, response, form)) return
    call params%add(user_id)
    call params%add(form%get('provider'))
    call params%add(form%get('subject'))
    call db_execute('DELETE FROM tf_identities WHERE user_id = $1 AND provider = $2 AND subject = $3', params, error)
    call finish(request, response, user_id, error, 'admin.identity_removed', 'Identidad desvinculada', &
                '{"provider":'//json_string(form%get('provider'))//'}')
  end subroutine submit_identity_removal

  subroutine set_disabled(user_id, disabled, error)
    integer(int64), intent(in) :: user_id
    logical, intent(in) :: disabled
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    call params%add(user_id)
    call params%add(disabled)
    call db_execute('UPDATE tf_users SET disabled = $2 WHERE id = $1', params, error)
  end subroutine set_disabled

  !> Cierra una acción: si salió bien, la audita y vuelve a la ficha (303); si no, la muestra con el error.
  subroutine finish(request, response, user_id, error, action, done, details)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64), intent(in) :: user_id
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: action, done
    character(len=*), intent(in), optional :: details

    if (allocated(error)) then
      call render_user(request, response, user_id, error%message, .false., 422)
      return
    end if
    call audit(request, action, 'user', to_text(int(user_id)), details)
    ! Se vuelve a mostrar en vez de redirigir para confirmar qué pasó; recargar no repite el POST
    ! porque el navegador pregunta antes de reenviar.
    call render_user(request, response, user_id, done, .true.)
  end subroutine finish

  logical function target_user(request, response, user_id)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64), intent(out) :: user_id
    call parse_id(request%param('id'), user_id, target_user)
    if (.not. target_user) call response%problem(404, 'La cuenta no existe')
  end function target_user

end module tendroforge_admin_users
