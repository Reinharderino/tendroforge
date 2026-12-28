!> /_tf/api: página generada desde el registro de rutas, protegida con admin.api. Sin base de datos: la
!> sesión se simula llenando user_id y permissions, como lo haría use_sessions.
program test_api_docs
  use checks, only: check, finish
  use tendroforge_api_docs, only: use_api_docs, API_DOCS_PATH, API_DOCS_PERMISSION
  use tendroforge_app, only: app_t, route_info_t, AUTHENTICATED
  use tendroforge_http, only: new_request, request_t, response_t
  implicit none

  type(app_t) :: app
  type(route_info_t), allocatable :: routes(:)
  type(response_t) :: response

  call app%get('/publico', show)
  call app%post('/api/cosas', show, permission='cosas.crear', summary='Crea <una> cosa & listo.', &
                request_example='{"nombre": "<b>"}', response_example='{"id": 1}')
  call app%get('/api/cosas/{id}', show, permission=AUTHENTICATED)
  call use_api_docs(app)

  routes = app%routes_info()
  call check('routes_info en orden de registro, con la propia página al final', size(routes) == 4)
  if (size(routes) == 4) then
    call check('guarda el patrón tal como se declaró', routes(3)%pattern == '/api/cosas/{id}' .and. &
               routes(4)%pattern == API_DOCS_PATH)
    call check('sin declarar, la documentación queda vacía', len(routes(1)%summary) == 0 .and. &
               len(routes(1)%request_example) == 0 .and. len(routes(1)%response_example) == 0)
    call check('guarda los ejemplos', routes(2)%request_example == '{"nombre": "<b>"}')
  end if
  call check('el permiso de la página se declara para sincronizarlo', &
             index(app%declared_permissions(), ' '//API_DOCS_PERMISSION//' ') > 0)

  call get(0, '', response)
  call check('sin sesión es 401', response%status == 401)
  call get(1, ' cosas.crear ', response)
  call check('sin admin.api es 403', response%status == 403)

  call get(1, ' '//API_DOCS_PERMISSION//' ', response)
  call check('con admin.api es 200 HTML', response%status == 200 .and. &
             index(response%content_type, 'text/html') == 1)
  call check('lista método y camino', has('<span class="verb">POST</span> <code>/api/cosas</code>') .and. &
             has('<code>/api/cosas/{id}</code>'))
  call check('dice quién puede llamarla', has('Pública') .and. has('Con sesión') .and. &
             has('Permiso <code>cosas.crear</code>'))
  call check('escapa descripción y ejemplos', has('Crea &lt;una&gt; cosa &amp; listo.') .and. &
             has('&lt;b&gt;') .and. .not. has('<b>'))
  call check('usa el tema del framework', has('/_tf/assets/tf.css'))
  deallocate (routes)  ! gfortran no libera los allocatable del programa principal
  call finish()

contains

  subroutine show(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%text('ok')
  end subroutine show

  subroutine get(user_id, permissions, response)
    integer, intent(in) :: user_id
    character(len=*), intent(in) :: permissions
    type(response_t), intent(out) :: response
    type(request_t) :: request

    request = new_request('GET', API_DOCS_PATH, '')
    request%user_id = user_id
    request%permissions = permissions
    call app%handle(request, response)
  end subroutine get

  logical function has(text)
    character(len=*), intent(in) :: text
    has = index(response%body, text) > 0
  end function has

end program test_api_docs
