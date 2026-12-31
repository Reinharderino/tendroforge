!> Panel de administración en /admin: HTML puro, sin JavaScript, con el tema del framework.
!>
!>     call use_admin_panel(app, config)   ! antes de use_api_docs y use_admin
!>
!> Cada sección tiene su permiso admin.* (admin.users, admin.roles, admin.clients, admin.oidc,
!> admin.audit; admin.panel para el índice). use_admin se los da todos al rol admin. Los formularios
!> llevan el token CSRF de la sesión y cada cambio queda en la auditoría. Sin base de datos no se
!> registra nada.
module tendroforge_admin_panel
  use tendroforge_admin_audit, only: register_admin_audit
  use tendroforge_admin_html, only: admin_page
  use tendroforge_admin_integrations, only: register_admin_integrations
  use tendroforge_admin_jobs, only: register_admin_jobs
  use tendroforge_admin_roles, only: register_admin_roles
  use tendroforge_admin_users, only: register_admin_users
  use tendroforge_app, only: app_t
  use tendroforge_auth, only: has_permission
  use tendroforge_config, only: config_t
  use tendroforge_database, only: db_query, result_t
  use tendroforge_error, only: error_t
  use tendroforge_http, only: request_t, response_t
  implicit none
  private
  public :: use_admin_panel

contains

  subroutine use_admin_panel(app, config)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    if (.not. allocated(config%database_url)) return
    if (len(config%database_url) == 0) return
    call app%get('/admin', show_index, permission='admin.panel', summary='Índice del panel de administración.')
    call register_admin_users(app)
    call register_admin_roles(app)
    call register_admin_integrations(app)
    call register_admin_jobs(app)
    call register_admin_audit(app)
  end subroutine use_admin_panel

  subroutine show_index(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(result_t) :: counts
    type(error_t), allocatable :: error
    character(len=:), allocatable :: html

    call db_query('SELECT (SELECT count(*) FROM tf_users) AS users, '// &
                  '(SELECT count(*) FROM tf_users WHERE disabled) AS disabled, '// &
                  '(SELECT count(*) FROM tf_roles) AS roles, '// &
                  '(SELECT count(*) FROM tf_api_clients WHERE NOT disabled) AS clients, '// &
                  '(SELECT count(*) FROM tf_oidc_providers WHERE enabled) AS providers, '// &
                  '(SELECT count(*) FROM tf_jobs WHERE status = ''dead'') AS dead_jobs, '// &
                  '(SELECT count(*) FROM tf_jobs WHERE status IN (''pending'', ''running'')) AS open_jobs, '// &
                  '(SELECT count(*) FROM tf_audit_log WHERE at > now() - interval ''1 day'') AS events', &
                  result=counts, error=error)
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if
    html = '<div class="tiles">'
    html = html//tile(request, 'users', 'Usuarios', counts%as_text(1, 'users')//' cuentas · '// &
                      counts%as_text(1, 'disabled')//' deshabilitadas')
    html = html//tile(request, 'roles', 'Roles', counts%as_text(1, 'roles')//' roles y sus permisos')
    html = html//tile(request, 'clients', 'Clientes de API', counts%as_text(1, 'clients')//' activos')
    html = html//tile(request, 'oidc', 'OIDC', counts%as_text(1, 'providers')//' proveedores habilitados')
    html = html//tile(request, 'jobs', 'Trabajos', counts%as_text(1, 'open_jobs')//' en la cola · '// &
                      counts%as_text(1, 'dead_jobs')//' dead')
    html = html//tile(request, 'audit', 'Auditoría', counts%as_text(1, 'events')//' eventos en 24 h')
    html = html//'</div>'
    call admin_page(request, response, 'Administración', html)
  end subroutine show_index

  function tile(request, section, title, detail) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: section, title, detail
    character(len=:), allocatable :: html
    html = ''
    if (has_permission(request, 'admin.'//section)) &
      html = '<a class="tile" href="/admin/'//section//'"><strong>'//title//'</strong><span>'//detail//'</span></a>'
  end function tile

end module tendroforge_admin_panel
