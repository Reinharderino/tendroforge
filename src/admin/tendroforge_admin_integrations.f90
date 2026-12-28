!> /admin/clients (permiso admin.clients) y /admin/oidc (permiso admin.oidc): lo que conecta el sistema
!> con otros. El secreto de un cliente de API se muestra una sola vez, al crearlo o rotarlo; el de un
!> proveedor OIDC nunca vuelve a mostrarse (se guarda cifrado con APP_SECRET_KEY).
module tendroforge_admin_integrations
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_admin_html, only: admin_page, cell, csrf_field, hidden, lease_value, notice, parse_id, post_button, &
                                    read_admin_form, choose, chip
  use tendroforge_api_clients, only: assign_client_role, create_api_client, disable_api_client, remove_client_role, &
                                     rotate_client_secret
  use tendroforge_app, only: app_t
  use tendroforge_audit, only: audit
  use tendroforge_database, only: db_query, result_t
  use tendroforge_error, only: error_t
  use tendroforge_http, only: request_t, response_t
  use tendroforge_oidc, only: delete_oidc_provider, save_oidc_provider
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: html_escape, json_string, to_text
  implicit none
  private
  public :: register_admin_integrations

  character(len=*), parameter :: CLIENTS = 'admin.clients', OIDC = 'admin.oidc'

contains

  subroutine register_admin_integrations(app)
    type(app_t), intent(inout) :: app
    call app%get('/admin/clients', show_clients, permission=CLIENTS, summary='Clientes de API y sus roles.')
    call app%post('/admin/clients', submit_client, permission=CLIENTS, &
                  summary='Crea un cliente; muestra su secreto una sola vez.')
    call app%post('/admin/clients/{id}/rotate', submit_rotate, permission=CLIENTS, &
                  summary='Rota el secreto (lo muestra una vez) y revoca los tokens vigentes.')
    call app%post('/admin/clients/{id}/disable', submit_disable, permission=CLIENTS, &
                  summary='Deshabilita el cliente y revoca sus tokens.')
    call app%post('/admin/clients/{id}/roles', submit_client_role, permission=CLIENTS, &
                  summary='Asigna un rol al cliente; expires_at vacío es permanente.')
    call app%post('/admin/clients/{id}/roles/remove', submit_client_role_removal, permission=CLIENTS, &
                  summary='Quita un rol al cliente.')
    call app%get('/admin/oidc', show_providers, permission=OIDC, summary='Proveedores OIDC guardados en la base.')
    call app%post('/admin/oidc', submit_provider, permission=OIDC, &
                  summary='Crea o actualiza un proveedor; client_secret vacío conserva el anterior.')
    call app%post('/admin/oidc/{name}/delete', submit_provider_removal, permission=OIDC, summary='Borra un proveedor.')
  end subroutine register_admin_integrations

  ! ---- Clientes de API ----

  subroutine show_clients(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call render_clients(request, response, '', .true.)
  end subroutine show_clients

  !> `secret` no vacío: la única vez que se muestra, junto a su client_id.
  subroutine render_clients(request, response, message, ok, status, client_id, secret)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: message
    logical, intent(in) :: ok
    integer, intent(in), optional :: status
    character(len=*), intent(in), optional :: client_id, secret
    type(result_t) :: clients, leases, roles
    type(error_t), allocatable :: error
    character(len=:), allocatable :: html, base, options, label
    integer :: i, j

    call db_query('SELECT id, name, client_id, disabled, to_char(created_at AT TIME ZONE ''UTC'', ''YYYY-MM-DD'') '// &
                  'AS created, coalesce(to_char(last_used_at AT TIME ZONE ''UTC'', ''YYYY-MM-DD HH24:MI''), '// &
                  '''nunca'') AS last_used FROM tf_api_clients ORDER BY disabled, name', result=clients, error=error)
    if (.not. allocated(error)) call db_query('SELECT cr.client_id, r.name, coalesce(to_char(cr.expires_at AT TIME '// &
      'ZONE ''UTC'', ''YYYY-MM-DD HH24:MI''), '''') AS expires, coalesce(cr.expires_at <= now(), false) AS expired '// &
      'FROM tf_api_client_roles cr JOIN tf_roles r ON r.id = cr.role_id ORDER BY r.name', result=leases, error=error)
    if (.not. allocated(error)) call db_query('SELECT name FROM tf_roles ORDER BY name', result=roles, error=error)
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if

    html = notice(message, ok)
    if (present(secret)) then
      if (len(secret) > 0) html = html//'<section class="route secret"><h2>Guarda este secreto ahora</h2>'// &
        '<p>No se vuelve a mostrar. Si se pierde, rota el secreto.</p><h3>client_id</h3><pre>'// &
        html_escape(client_id)//'</pre><h3>client_secret</h3><pre>'//html_escape(secret)//'</pre></section>'
    end if
    options = ''
    do i = 1, roles%rows()
      options = options//'<option>'//html_escape(roles%as_text(i, 'name'))//'</option>'
    end do

    do i = 1, clients%rows()
      base = '/admin/clients/'//clients%as_text(i, 'id')
      html = html//'<section class="route"><h2>'//html_escape(clients%as_text(i, 'name'))//'</h2>'// &
             '<p class="access"><code>'//html_escape(clients%as_text(i, 'client_id'))//'</code> · alta '// &
             clients%as_text(i, 'created')//' · último uso '//clients%as_text(i, 'last_used')//'</p>'
      if (clients%as_logical(i, 'disabled')) then
        html = html//'<p><span class="tag off">deshabilitado</span></p></section>'
        cycle
      end if
      html = html//'<div class="row">'
      do j = 1, leases%rows()
        if (leases%as_text(j, 'client_id') /= clients%as_text(i, 'id') .or. &
            len(leases%as_text(j, 'client_id')) /= len(clients%as_text(i, 'id'))) cycle
        label = leases%as_text(j, 'name')
        if (len(leases%as_text(j, 'expires')) > 0) label = label//' · vence '//leases%as_text(j, 'expires')
        if (leases%as_logical(j, 'expired')) label = label//' (vencido)'
        html = html//chip(request, label, base//'/roles/remove', hidden('role', leases%as_text(j, 'name')))
      end do
      html = html//'</div><form method="post" action="'//base//'/roles" class="row">'//csrf_field(request)// &
             '<select name="role" aria-label="Rol" required>'//choose('Rol…')//options//'</select>'// &
             '<input name="expires_at" type="datetime-local" aria-label="Vence (UTC)">'// &
             '<button class="plain small">Asignar rol</button></form><div class="row">'// &
             post_button(request, base//'/rotate', 'Rotar secreto')//post_button(request, base//'/disable', 'Deshabilitar')// &
             '</div></section>'
    end do
    if (clients%rows() == 0) html = html//'<p>Todavía no hay clientes de API.</p>'
    html = html//'<h2>Nuevo cliente</h2><form method="post" action="/admin/clients" class="grid">'//csrf_field(request)// &
           '<label>Nombre<input name="name" required maxlength="100" placeholder="erp-nocturno"></label>'// &
           '<button>Crear cliente</button></form>'
    call admin_page(request, response, 'Clientes de API', html, status)
  end subroutine render_clients

  subroutine submit_client(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    character(len=:), allocatable :: client_id, secret
    integer(int64) :: record_id

    if (.not. read_admin_form(request, response, form)) return
    call create_api_client(form%get('name'), client_id, secret, record_id, error, created_by=request%user_id)
    if (allocated(error)) then
      call render_clients(request, response, error%message, .false., 422)
      return
    end if
    call audit(request, 'admin.client_created', 'api_client', to_text(int(record_id)), &
               '{"name":'//json_string(trim(form%get('name')))//'}')
    call render_clients(request, response, 'Cliente creado', .true., client_id=client_id, secret=secret)
  end subroutine submit_client

  subroutine submit_rotate(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(result_t) :: found
    character(len=:), allocatable :: secret
    integer(int64) :: record_id

    if (.not. target_client(request, response, record_id)) return
    call rotate_client_secret(record_id, secret, error)
    if (.not. allocated(error)) call db_query('SELECT client_id FROM tf_api_clients WHERE id = '// &
                                              to_text(int(record_id)), result=found, error=error)
    if (allocated(error)) then
      call render_clients(request, response, error%message, .false., 422)
      return
    end if
    call audit(request, 'admin.client_rotated', 'api_client', to_text(int(record_id)))
    call render_clients(request, response, 'Secreto rotado; los tokens anteriores ya no sirven', .true., &
                        client_id=found%as_text(1, 'client_id'), secret=secret)
  end subroutine submit_rotate

  subroutine submit_disable(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    integer(int64) :: record_id

    if (.not. target_client(request, response, record_id)) return
    call disable_api_client(record_id, error)
    call finish_client(request, response, error, 'admin.client_disabled', record_id, 'Cliente deshabilitado')
  end subroutine submit_disable

  subroutine submit_client_role(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    character(len=:), allocatable :: role, expires_at
    integer(int64) :: record_id

    if (.not. target_client(request, response, record_id)) return
    if (.not. read_admin_form(request, response, form)) return
    role = form%get('role')
    expires_at = lease_value(form%get('expires_at'))
    if (len(expires_at) > 0) then
      call assign_client_role(record_id, role, error, expires_at=expires_at)
    else
      call assign_client_role(record_id, role, error)
    end if
    call finish_client(request, response, error, 'admin.client_role_assigned', record_id, 'Rol asignado', &
                       '{"role":'//json_string(role)//',"expires_at":'//json_string(expires_at)//'}')
  end subroutine submit_client_role

  subroutine submit_client_role_removal(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    integer(int64) :: record_id

    if (.not. target_client(request, response, record_id)) return
    if (.not. read_admin_form(request, response, form)) return
    call remove_client_role(record_id, form%get('role'), error)
    call finish_client(request, response, error, 'admin.client_role_removed', record_id, 'Rol quitado', &
                       '{"role":'//json_string(form%get('role'))//'}')
  end subroutine submit_client_role_removal

  subroutine finish_client(request, response, error, action, record_id, done, details)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: action, done
    integer(int64), intent(in) :: record_id
    character(len=*), intent(in), optional :: details

    if (allocated(error)) then
      call render_clients(request, response, error%message, .false., 422)
      return
    end if
    call audit(request, action, 'api_client', to_text(int(record_id)), details)
    call render_clients(request, response, done, .true.)
  end subroutine finish_client

  logical function target_client(request, response, record_id)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64), intent(out) :: record_id
    call parse_id(request%param('id'), record_id, target_client)
    if (.not. target_client) call response%problem(404, 'El cliente no existe')
  end function target_client

  ! ---- Proveedores OIDC ----

  subroutine show_providers(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call render_providers(request, response, '', .true.)
  end subroutine show_providers

  subroutine render_providers(request, response, message, ok, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: message
    logical, intent(in) :: ok
    integer, intent(in), optional :: status
    type(result_t) :: providers
    type(error_t), allocatable :: error
    character(len=:), allocatable :: html, name
    integer :: i

    call db_query('SELECT name, issuer, client_id, enabled, to_char(updated_at AT TIME ZONE ''UTC'', '// &
                  '''YYYY-MM-DD HH24:MI'') AS updated FROM tf_oidc_providers ORDER BY name', result=providers, error=error)
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if
    html = notice(message, ok)//'<p>Los proveedores definidos en OIDC_PROVIDERS no aparecen aquí: se administran '// &
           'en el entorno. La URL de vuelta de cada uno es <code>PUBLIC_URL/auth/oidc/&lt;nombre&gt;/callback</code>.</p>'
    do i = 1, providers%rows()
      name = providers%as_text(i, 'name')
      html = html//'<section class="route"><h2>'//html_escape(name)//'</h2><p class="access">'
      if (providers%as_logical(i, 'enabled')) then
        html = html//'habilitado'
      else
        html = html//'deshabilitado'
      end if
      html = html//' · actualizado '//providers%as_text(i, 'updated')//' UTC</p>'// &
             provider_form(request, name, providers%as_text(i, 'issuer'), providers%as_text(i, 'client_id'), &
                           providers%as_logical(i, 'enabled'))// &
             '<div class="row">'//post_button(request, '/admin/oidc/'//name//'/delete', 'Borrar proveedor')//'</div></section>'
    end do
    html = html//'<h2>Nuevo proveedor</h2>'//provider_form(request, '', '', '', .true.)
    call admin_page(request, response, 'Proveedores OIDC', html, status)
  end subroutine render_providers

  !> name vacío: alta (el nombre se escribe); si no, edición (el nombre va oculto y el secreto puede quedar vacío).
  function provider_form(request, name, issuer, client_id, enabled) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name, issuer, client_id
    logical, intent(in) :: enabled
    character(len=:), allocatable :: html

    html = '<form method="post" action="/admin/oidc" class="grid">'//csrf_field(request)
    if (len(name) == 0) then
      html = html//'<label>Nombre<input name="name" required maxlength="40" pattern="[a-z0-9_]+" '// &
             'placeholder="google"></label>'
    else
      html = html//hidden('name', name)
    end if
    html = html//'<label>Issuer<input name="issuer" type="url" required value="'//html_escape(issuer)//'" '// &
           'placeholder="https://accounts.google.com"></label>'// &
           '<label>Client id<input name="client_id" required value="'//html_escape(client_id)//'"></label>'// &
           '<label>Client secret<input name="client_secret" type="password" autocomplete="off"'
    if (len(name) == 0) then
      html = html//' required></label>'
    else
      html = html//' placeholder="vacío: se conserva el actual"></label>'
    end if
    html = html//'<label class="check"><input name="enabled" type="checkbox" value="1"'
    if (enabled) html = html//' checked'
    html = html//'> Habilitado</label><button>Guardar proveedor</button></form>'
  end function provider_form

  subroutine submit_provider(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    character(len=:), allocatable :: name

    if (.not. read_admin_form(request, response, form)) return
    name = trim(form%get('name'))
    call save_oidc_provider(name, trim(form%get('issuer')), form%get('client_id'), form%get('client_secret'), &
                            form%has('enabled'), error)
    if (allocated(error)) then
      call render_providers(request, response, error%message, .false., 422)
      return
    end if
    ! Nunca el secreto: solo si cambió.
    call audit(request, 'admin.oidc_saved', 'oidc_provider', name, '{"issuer":'//json_string(trim(form%get('issuer')))// &
               ',"enabled":'//trim(merge('true ', 'false', form%has('enabled')))//',"secret_changed":'// &
               trim(merge('true ', 'false', len(form%get('client_secret')) > 0))//'}')
    call render_providers(request, response, 'Proveedor guardado', .true.)
  end subroutine submit_provider

  subroutine submit_provider_removal(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: name

    name = request%param('name')
    call delete_oidc_provider(name, error)
    if (allocated(error)) then
      call render_providers(request, response, error%message, .false., 422)
      return
    end if
    call audit(request, 'admin.oidc_deleted', 'oidc_provider', name)
    call render_providers(request, response, 'Proveedor borrado', .true.)
  end subroutine submit_provider_removal

end module tendroforge_admin_integrations
