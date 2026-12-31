!> /admin/jobs (permiso admin.jobs): la cola de trabajos en segundo plano. Cuántos hay por estado, los últimos con su error, y
!> reintentar (un `dead` o un `done` vuelve a la cola con los intentos en cero) o borrar (menos uno en curso).
module tendroforge_admin_jobs
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_admin_html, only: admin_page, cell, hidden, notice, parse_id, post_button
  use tendroforge_app, only: app_t
  use tendroforge_audit, only: audit
  use tendroforge_database, only: db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t
  use tendroforge_http, only: request_t, response_t
  use tendroforge_jobs, only: delete_job, retry_job
  use tendroforge_text, only: html_escape, to_text
  implicit none
  private
  public :: register_admin_jobs

  character(len=*), parameter :: PERMISSION = 'admin.jobs'
  integer, parameter :: PAGE_SIZE = 100, ERROR_CHARS = 160

contains

  subroutine register_admin_jobs(app)
    type(app_t), intent(inout) :: app
    call app%get('/admin/jobs', show_jobs, permission=PERMISSION, &
                 summary='Cola de trabajos en segundo plano. Filtros: status (pending, running, done, dead), kind (prefijo).')
    call app%post('/admin/jobs/{id}/retry', submit_retry, permission=PERMISSION, &
                  summary='Devuelve un trabajo dead o done a la cola, con los intentos en cero.')
    call app%post('/admin/jobs/{id}/delete', submit_delete, permission=PERMISSION, &
                  summary='Borra un trabajo que no esté en curso.')
  end subroutine register_admin_jobs

  subroutine show_jobs(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call render_jobs(request, response, '', .true.)
  end subroutine show_jobs

  subroutine submit_retry(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64) :: id
    logical :: ok, found
    type(error_t), allocatable :: error

    call parse_id(request%param('id'), id, ok)
    if (.not. ok) then
      call response%problem(404, 'El recurso no existe')
      return
    end if
    call retry_job(id, found, error)
    call finish(request, response, error, found, 'admin.job_retried', id, 'Trabajo devuelto a la cola', &
                'Solo se reintenta un trabajo dead o done que exista')
  end subroutine submit_retry

  subroutine submit_delete(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    integer(int64) :: id
    logical :: ok, found
    type(error_t), allocatable :: error

    call parse_id(request%param('id'), id, ok)
    if (.not. ok) then
      call response%problem(404, 'El recurso no existe')
      return
    end if
    call delete_job(id, found, error)
    call finish(request, response, error, found, 'admin.job_deleted', id, 'Trabajo borrado', &
                'El trabajo no existe o está en curso')
  end subroutine submit_delete

  subroutine finish(request, response, error, found, action, id, done, missing)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable, intent(in) :: error
    logical, intent(in) :: found
    character(len=*), intent(in) :: action, done, missing
    integer(int64), intent(in) :: id
    character(len=24) :: text

    if (allocated(error)) then
      call render_jobs(request, response, error%message, .false., 422)
    else if (.not. found) then
      call render_jobs(request, response, missing, .false., 422)
    else
      write (text, '(i0)') id
      call audit(request, action, 'job', trim(text))
      call render_jobs(request, response, done, .true.)
    end if
  end subroutine finish

  subroutine render_jobs(request, response, message, ok, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: message
    logical, intent(in) :: ok
    integer, intent(in), optional :: status
    type(sql_params_t) :: params
    type(result_t) :: counts, jobs
    type(error_t), allocatable :: error
    character(len=:), allocatable :: state, kind, html, id, row_status
    integer :: i

    state = trim(request%query%get('status'))
    if (index(' pending running done dead ', ' '//state//' ') == 0) state = ''
    kind = trim(request%query%get('kind'))
    call db_query('SELECT status, count(*)::int AS n FROM tf_jobs GROUP BY status', result=counts, error=error)
    if (.not. allocated(error)) then
      call params%add(state)
      call params%add(kind)
      call db_query('SELECT id, kind, status, attempts, max_attempts, '// &
                    'to_char(run_at AT TIME ZONE ''UTC'', ''YYYY-MM-DD HH24:MI:SS'') AS run_at, '// &
                    'left(last_error, '//to_text(ERROR_CHARS)//') AS last_error, coalesce(locked_by, '''') AS locked_by '// &
                    'FROM tf_jobs WHERE ($1 = '''' OR status = $1) AND left(kind, length($2)) = $2 '// &
                    'ORDER BY id DESC LIMIT '//to_text(PAGE_SIZE), params, jobs, error)
    end if
    if (allocated(error)) then
      call response%problem(503, 'La base de datos no está disponible')
      return
    end if

    html = ''
    if (len(message) > 0) html = notice(message, ok)
    html = html//'<p>'//summary(counts)//'</p>'// &
           '<form method="get" action="/admin/jobs" class="grid filters"><label>Estado<select name="status">'// &
           option('', 'todos', state)//option('pending', 'pendientes', state)//option('running', 'en curso', state)// &
           option('done', 'terminados', state)//option('dead', 'dead', state)//'</select></label>'// &
           '<label>Tipo (prefijo)<input name="kind" value="'//html_escape(kind)//'"></label>'// &
           '<button class="plain">Filtrar</button></form>'// &
           '<table><thead><tr><th>#</th><th>Tipo</th><th>Estado</th><th>Intentos</th><th>Próximo intento (UTC)</th>'// &
           '<th>Último error</th><th></th></tr></thead><tbody>'
    do i = 1, jobs%rows()
      id = jobs%as_text(i, 'id')
      row_status = jobs%as_text(i, 'status')
      html = html//'<tr>'//cell(id)//'<td><code>'//html_escape(jobs%as_text(i, 'kind'))//'</code></td>'//cell(row_status)// &
             cell(jobs%as_text(i, 'attempts')//' / '//jobs%as_text(i, 'max_attempts'))//cell(jobs%as_text(i, 'run_at'))// &
             '<td><code>'//html_escape(jobs%as_text(i, 'last_error'))//'</code></td><td>'
      if (row_status == 'dead' .or. row_status == 'done') then
        html = html//post_button(request, '/admin/jobs/'//id//'/retry', 'Reintentar')
      end if
      if (row_status /= 'running') html = html//post_button(request, '/admin/jobs/'//id//'/delete', 'Borrar')
      html = html//'</td></tr>'
    end do
    if (jobs%rows() == 0) html = html//'<tr><td colspan="7">Ningún trabajo coincide.</td></tr>'
    html = html//'</tbody></table>'
    call admin_page(request, response, 'Trabajos', html, status)
  end subroutine render_jobs

  !> "3 pendientes · 1 en curso · 120 terminados · 2 dead", solo con lo que existe.
  function summary(counts) result(text)
    type(result_t), intent(in) :: counts
    character(len=:), allocatable :: text
    character(len=*), parameter :: STATES(4) = [character(len=7) :: 'pending', 'running', 'done', 'dead']
    character(len=*), parameter :: NAMES(4) = [character(len=11) :: 'pendientes', 'en curso', 'terminados', 'dead']
    integer :: i, row

    text = ''
    do i = 1, size(STATES)
      do row = 1, counts%rows()
        if (counts%as_text(row, 'status') /= trim(STATES(i))) cycle
        if (len(text) > 0) text = text//' · '
        text = text//counts%as_text(row, 'n')//' '//trim(NAMES(i))
      end do
    end do
    if (len(text) == 0) text = 'La cola está vacía.'
  end function summary

  function option(value, label, selected) result(html)
    character(len=*), intent(in) :: value, label, selected
    character(len=:), allocatable :: html
    html = '<option value="'//value//'"'
    if (value == selected) html = html//' selected'
    html = html//'>'//label//'</option>'
  end function option

end module tendroforge_admin_jobs
