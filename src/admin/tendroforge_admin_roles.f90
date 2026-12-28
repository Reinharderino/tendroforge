!> /admin/roles: roles con sus permisos y el catálogo de permisos. Crear y borrar roles, conceder y
!> quitar permisos. El rol admin no se borra y conserva sus admin.*: use_admin los repone al arrancar.
module tendroforge_admin_roles
  use tendroforge_admin_html, only: admin_page, cell, choose, chip, csrf_field, hidden, notice, post_button, &
                                    read_admin_form
  use tendroforge_app, only: app_t
  use tendroforge_audit, only: audit
  use tendroforge_auth, only: define_role, grant_permission
  use tendroforge_database, only: db_execute, db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: request_t, response_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: html_escape, json_string
  use tendroforge_url, only: percent_encode
  implicit none
  private
  public :: register_admin_roles

  character(len=*), parameter :: PERMISSION = 'admin.roles'
  character(len=*), parameter :: ADMIN_ROLE = 'admin'

contains

  subroutine register_admin_roles(app)
    type(app_t), intent(inout) :: app
    call app%get('/admin/roles', show_roles, permission=PERMISSION, summary='Roles, sus permisos y el catálogo.')
    call app%post('/admin/roles', submit_role, permission=PERMISSION, summary='Crea un rol o cambia su descripción.')
    call app%post('/admin/roles/{role}/delete', submit_delete, permission=PERMISSION, &
                  summary='Borra un rol y sus asignaciones (no el rol admin).')
    call app%post('/admin/roles/{role}/permissions', submit_grant, permission=PERMISSION, &
                  summary='Concede un permiso del catálogo al rol.')
    call app%post('/admin/roles/{role}/permissions/remove', submit_revoke, permission=PERMISSION, &
                  summary='Quita un permiso al rol.')
  end subroutine register_admin_roles

  subroutine show_roles(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call render_roles(request, response, '', .true.)
  end subroutine show_roles

  subroutine render_roles(request, response, message, ok, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: message
    logical, intent(in) :: ok
    integer, intent(in), optional :: status
    type(result_t) :: roles, grants, catalog
    type(error_t), allocatable :: error
    character(len=:), allocatable :: html, name, base, options
    integer :: i, j

    call db_query('SELECT r.name, r.description, (SELECT count(*) FROM tf_user_roles ur WHERE ur.role_id = r.id) '// &
                  'AS users FROM tf_roles r ORDER BY r.name', result=roles, error=error)
    if (.not. allocated(error)) call db_query('SELECT r.name AS role, rp.permission FROM tf_role_permissions rp '// &
      'JOIN tf_roles r ON r.id = rp.role_id ORDER BY r.name, rp.permission', result=grants, error=error)
    if (.not. allocated(error)) call db_query('SELECT name, description, declared FROM tf_permissions ORDER BY name', &
                                              result=catalog, error=error)
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if

    options = ''
    do i = 1, catalog%rows()
      options = options//'<option>'//html_escape(catalog%as_text(i, 'name'))//'</option>'
    end do

    html = notice(message, ok)
    do i = 1, roles%rows()
      name = roles%as_text(i, 'name')
      base = '/admin/roles/'//percent_encode(name)
      html = html//'<section class="route"><h2>'//html_escape(name)//'</h2><p class="access">'// &
             roles%as_text(i, 'users')//' asignaciones</p>'
      if (len(roles%as_text(i, 'description')) > 0) html = html//'<p>'//html_escape(roles%as_text(i, 'description'))//'</p>'
      html = html//'<div class="row">'
      do j = 1, grants%rows()
        if (grants%as_text(j, 'role') /= name .or. len(grants%as_text(j, 'role')) /= len(name)) cycle
        html = html//chip(request, grants%as_text(j, 'permission'), base//'/permissions/remove', &
                          hidden('permission', grants%as_text(j, 'permission')))
      end do
      html = html//'</div><form method="post" action="'//html_escape(base)//'/permissions" class="row">'//csrf_field(request)// &
             '<select name="permission" aria-label="Permiso" required>'//choose('Permiso…')//options//'</select>'// &
             '<button class="plain small">Conceder</button></form>'
      if (.not. is_admin_role(name)) html = html//'<div class="row">'//post_button(request, base//'/delete', 'Borrar rol')//'</div>'
      html = html//'</section>'
    end do

    html = html//'<h2>Nuevo rol</h2><form method="post" action="/admin/roles" class="grid">'//csrf_field(request)// &
           '<label>Nombre<input name="name" required maxlength="100" pattern="[a-z0-9._:\-]+" '// &
           'placeholder="editor"></label><label>Descripción<input name="description" maxlength="200"></label>'// &
           '<button>Guardar rol</button></form>'

    html = html//'<h2>Catálogo de permisos</h2><table><thead><tr><th>Permiso</th><th>Origen</th><th>Descripción</th>'// &
           '</tr></thead><tbody>'
    do i = 1, catalog%rows()
      html = html//'<tr>'//cell(catalog%as_text(i, 'name'))
      if (catalog%as_logical(i, 'declared')) then
        html = html//'<td>declarado en una ruta</td>'
      else
        html = html//'<td><span class="tag off">sin ruta</span></td>'
      end if
      html = html//cell(catalog%as_text(i, 'description'))//'</tr>'
    end do
    html = html//'</tbody></table>'
    call admin_page(request, response, 'Roles y permisos', html, status)
  end subroutine render_roles

  pure logical function is_admin_role(name)
    character(len=*), intent(in) :: name
    is_admin_role = len(name) == len(ADMIN_ROLE)
    if (is_admin_role) is_admin_role = name == ADMIN_ROLE
  end function is_admin_role

  subroutine submit_role(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    type(sql_params_t) :: params
    character(len=:), allocatable :: name

    if (.not. read_admin_form(request, response, form)) return
    name = trim(form%get('name'))
    call define_role(name, error)
    if (.not. allocated(error)) then
      call params%add(name)
      call params%add(trim(form%get('description')))
      call db_execute('UPDATE tf_roles SET description = $2 WHERE name = $1', params, error)
    end if
    call finish(request, response, error, 'admin.role_saved', name, 'Rol guardado')
  end subroutine submit_role

  subroutine submit_delete(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    type(sql_params_t) :: params
    character(len=:), allocatable :: name
    integer :: affected

    name = request%param('role')
    if (is_admin_role(name)) then
      call fail(error, 'admin.protected_role', 'El rol admin no se puede borrar')
    else
      call params%add(name)
      call db_execute('DELETE FROM tf_roles WHERE name = $1', params, error, affected)
      if (.not. allocated(error) .and. affected == 0) call fail(error, 'auth.unknown_role', 'El rol no existe')
    end if
    call finish(request, response, error, 'admin.role_deleted', name, 'Rol borrado')
  end subroutine submit_delete

  subroutine submit_grant(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    type(sql_params_t) :: params
    type(result_t) :: known
    character(len=:), allocatable :: role, permission

    if (.not. read_admin_form(request, response, form)) return
    role = request%param('role')
    permission = form%get('permission')
    ! Solo permisos del catálogo: grant_permission crearía uno nuevo con cualquier nombre mal escrito.
    call params%add(permission)
    call db_query('SELECT 1 FROM tf_permissions WHERE name = $1', params, known, error)
    if (.not. allocated(error)) then
      if (known%rows() == 0) then
        call fail(error, 'admin.unknown_permission', 'Ese permiso no está en el catálogo')
      else
        call grant_permission(role, permission, error)
      end if
    end if
    call finish(request, response, error, 'admin.permission_granted', role, 'Permiso concedido', &
                '{"permission":'//json_string(permission)//'}')
  end subroutine submit_grant

  subroutine submit_revoke(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    type(sql_params_t) :: params
    character(len=:), allocatable :: role, permission

    if (.not. read_admin_form(request, response, form)) return
    role = request%param('role')
    permission = form%get('permission')
    if (is_admin_role(role) .and. index(permission, 'admin.') == 1) then
      call fail(error, 'admin.protected_role', 'El rol admin conserva los permisos admin.*: se reponen al arrancar')
    else
      call params%add(role)
      call params%add(permission)
      call db_execute('DELETE FROM tf_role_permissions WHERE permission = $2 AND role_id = '// &
                      '(SELECT id FROM tf_roles WHERE name = $1)', params, error)
    end if
    call finish(request, response, error, 'admin.permission_revoked', role, 'Permiso quitado', &
                '{"permission":'//json_string(permission)//'}')
  end subroutine submit_revoke

  subroutine finish(request, response, error, action, role, done, details)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: action, role, done
    character(len=*), intent(in), optional :: details

    if (allocated(error)) then
      call render_roles(request, response, error%message, .false., 422)
      return
    end if
    call audit(request, action, 'role', role, details)
    call render_roles(request, response, done, .true.)
  end subroutine finish

end module tendroforge_admin_roles
