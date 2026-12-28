!> /admin/audit (permiso admin.audit): el registro de auditoría, del más nuevo al más antiguo, con filtros
!> por prefijo de acción, objetivo y actor. Pagina por id (`before`), que no se desordena con filas nuevas.
module tendroforge_admin_audit
  use tendroforge_admin_html, only: admin_page, cell
  use tendroforge_app, only: app_t
  use tendroforge_database, only: db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t
  use tendroforge_http, only: request_t, response_t
  use tendroforge_text, only: html_escape, to_text
  use tendroforge_url, only: percent_encode
  implicit none
  private
  public :: register_admin_audit

  integer, parameter :: PAGE_SIZE = 50

contains

  subroutine register_admin_audit(app)
    type(app_t), intent(inout) :: app
    call app%get('/admin/audit', show_audit, permission='admin.audit', &
                 summary='Auditoría. Filtros: action (prefijo), target_type, target_id, actor (email o cliente), before (id).')
  end subroutine register_admin_audit

  subroutine show_audit(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(sql_params_t) :: params
    type(result_t) :: entries
    type(error_t), allocatable :: error
    character(len=:), allocatable :: action, target_type, target_id, actor, before, html, filters
    integer :: i, shown

    action = trim(request%query%get('action'))
    target_type = trim(request%query%get('target_type'))
    target_id = trim(request%query%get('target_id'))
    actor = trim(request%query%get('actor'))
    before = trim(request%query%get('before'))
    if (len(before) > 18 .or. verify(before, '0123456789') /= 0) before = ''
    call params%add(action)
    call params%add(target_type)
    call params%add(target_id)
    call params%add(actor)
    call params%add(before)
    call db_query('SELECT a.id, to_char(a.at AT TIME ZONE ''UTC'', ''YYYY-MM-DD HH24:MI:SS'') AS at, '// &
                  'coalesce(u.email, c.name, ''sistema'') AS actor, a.action, a.target_type, a.target_id, '// &
                  'a.details::text AS details, a.ip FROM tf_audit_log a '// &
                  'LEFT JOIN tf_users u ON u.id = a.actor_user_id LEFT JOIN tf_api_clients c ON c.id = a.actor_client_id '// &
                  'WHERE left(a.action, length($1)) = $1 AND ($2 = '''' OR a.target_type = $2) '// &
                  'AND ($3 = '''' OR a.target_id = $3) '// &
                  'AND ($4 = '''' OR position(lower($4) in lower(coalesce(u.email, c.name, ''''))) > 0) '// &
                  'AND a.id < coalesce(nullif($5, '''')::bigint, 9223372036854775807) '// &
                  'ORDER BY a.id DESC LIMIT '//to_text(PAGE_SIZE + 1), params, entries, error)
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if

    html = '<form method="get" action="/admin/audit" class="grid filters">'// &
           field('action', 'Acción (prefijo)', action, 'admin.')//field('target_type', 'Tipo de objetivo', target_type, 'user')// &
           field('target_id', 'Id de objetivo', target_id, '')//field('actor', 'Actor', actor, 'email o cliente')// &
           '<button class="plain">Filtrar</button></form>'// &
           '<table><thead><tr><th>#</th><th>Cuándo (UTC)</th><th>Actor</th><th>Acción</th><th>Objetivo</th>'// &
           '<th>Detalles</th><th>IP</th></tr></thead><tbody>'
    shown = min(entries%rows(), PAGE_SIZE)
    do i = 1, shown
      html = html//'<tr>'//cell(entries%as_text(i, 'id'))//cell(entries%as_text(i, 'at'))// &
             cell(entries%as_text(i, 'actor'))//'<td><code>'//html_escape(entries%as_text(i, 'action'))//'</code></td>'// &
             cell(trim(entries%as_text(i, 'target_type')//' '//entries%as_text(i, 'target_id')))// &
             '<td><code>'//html_escape(entries%as_text(i, 'details'))//'</code></td>'//cell(entries%as_text(i, 'ip'))//'</tr>'
    end do
    if (shown == 0) html = html//'<tr><td colspan="7">Ningún evento coincide.</td></tr>'
    html = html//'</tbody></table>'
    if (entries%rows() > PAGE_SIZE) then
      filters = 'action='//percent_encode(action)//'&amp;target_type='//percent_encode(target_type)// &
                '&amp;target_id='//percent_encode(target_id)//'&amp;actor='//percent_encode(actor)
      html = html//'<p><a href="/admin/audit?'//filters//'&amp;before='//entries%as_text(shown, 'id')// &
             '">Más antiguos →</a></p>'
    end if
    call admin_page(request, response, 'Auditoría', html)
  end subroutine show_audit

  function field(name, label, value, placeholder) result(html)
    character(len=*), intent(in) :: name, label, value, placeholder
    character(len=:), allocatable :: html
    html = '<label>'//label//'<input name="'//name//'" value="'//html_escape(value)//'" placeholder="'// &
           placeholder//'"></label>'
  end function field

end module tendroforge_admin_audit
