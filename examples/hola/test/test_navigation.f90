!> El panel lista solo las secciones que la sesión puede abrir.
program test_navigation
  use accounts_pages, only: section_links
  use tendroforge, only: request_t, route_info_t, AUTHENTICATED
  use tendroforge_http, only: new_request
  implicit none

  call run()
  print '(a)', 'navegacion: correcto'

contains

  subroutine run()
    type(route_info_t), allocatable :: routes(:)
    type(request_t) :: request
    character(len=:), allocatable :: html

    allocate (routes(10))
    call route(routes(1), 'GET', '/admin', 'admin.panel', 'Índice del panel de administración.')
    call route(routes(2), 'GET', '/admin/users', 'admin.users', 'Usuarios.')
    call route(routes(3), 'GET', '/productos', 'catalogo.ver', '')
    call route(routes(4), 'GET', '/productos/{id}', 'catalogo.ver', '')
    call route(routes(5), 'GET', '/api/productos', 'catalogo.ver', 'Lista JSON.')
    call route(routes(6), 'POST', '/productos', 'catalogo.editar', '')
    call route(routes(7), 'GET', '/_tf/api', 'admin.api', 'Documentación de la API.')
    call route(routes(8), 'GET', '/', '', 'Portada.')
    call route(routes(9), 'GET', '/panel/clave', AUTHENTICATED, '')
    call route(routes(10), 'GET', '/mis-pedidos', AUTHENTICATED, 'Tus pedidos.')

    request = new_request('GET', '/panel')
    request%user_id = 1
    request%permissions = ' admin.panel admin.users admin.api '
    html = section_links(request, routes)
    if (index(html, 'href="/admin"') == 0) error stop 'el admin ve /admin'
    if (index(html, 'href="/admin/users"') /= 0) error stop 'una subpagina de algo listado no se repite'
    if (index(html, 'href="/_tf/api"') == 0) error stop 'el admin ve la documentacion'
    if (index(html, 'href="/productos"') /= 0) error stop 'sin catalogo.ver no ve productos'
    if (index(html, 'href="/mis-pedidos"') == 0) error stop 'lo que solo pide sesion se ve'
    if (index(html, 'href="/"') /= 0) error stop 'lo publico no se lista'
    if (index(html, 'href="/panel/clave"') /= 0) error stop 'la cuenta no se lista'
    if (index(html, 'Tus pedidos.') == 0) error stop 'la descripcion acompana al enlace'

    request%permissions = ' catalogo.ver '
    html = section_links(request, routes)
    if (index(html, 'href="/productos"') == 0) error stop 'con catalogo.ver ve productos'
    if (index(html, 'href="/productos/{id}"') /= 0) error stop 'una ruta con parametros no se lista'
    if (index(html, 'href="/api/productos"') /= 0) error stop 'la API JSON no es una seccion'
    if (index(html, 'href="/admin"') /= 0) error stop 'sin admin.panel no ve /admin'

    request%permissions = ' '
    deallocate (routes)
    allocate (routes(0))
    html = section_links(request, routes)
    if (index(html, 'Todavía no tienes permisos') == 0) error stop 'sin nada que abrir, explica como conseguirlo'
  end subroutine run

  subroutine route(item, method, pattern, permission, summary)
    type(route_info_t), intent(out) :: item
    character(len=*), intent(in) :: method, pattern, permission, summary
    item%method = method
    item%pattern = pattern
    item%permission = permission
    item%summary = summary
    item%request_example = ''
    item%response_example = ''
  end subroutine route

end program test_navigation
