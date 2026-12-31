!> Documentación de la API en /_tf/api, generada desde el registro de rutas: método, camino, permiso,
!> descripción y ejemplos declarados junto a la ruta (app%get(..., summary=, request_example=,
!> response_example=)). Sin OpenAPI ni herramientas externas.
!>
!> use_api_docs va al final de main, con todas las rutas registradas y antes de use_admin (que sincroniza
!> el permiso admin.api al rol admin). La página se arma una vez, en el maestro antes del fork.
module tendroforge_api_docs
  use tendroforge_app, only: app_t, route_info_t, AUTHENTICATED
  use tendroforge_http, only: request_t, response_t
  use tendroforge_text, only: html_escape, to_text
  implicit none
  private
  public :: use_api_docs, API_DOCS_PATH, API_DOCS_PERMISSION

  character(len=*), parameter :: API_DOCS_PATH = '/_tf/api'
  character(len=*), parameter :: API_DOCS_PERMISSION = 'admin.api'

  character(len=:), allocatable, save :: page

contains

  subroutine use_api_docs(app)
    type(app_t), intent(inout) :: app
    ! Primero se registra: la página también se documenta a sí misma.
    call app%get(API_DOCS_PATH, serve, permission=API_DOCS_PERMISSION, &
                 summary='Esta página: las rutas registradas, en orden de registro.')
    page = render(app%routes_info())
  end subroutine use_api_docs

  subroutine serve(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (len(request%method) > 0) call response%html(page)
  end subroutine serve

  function render(routes) result(html)
    type(route_info_t), intent(in) :: routes(:)
    character(len=:), allocatable :: html
    integer :: i

    html = '<!doctype html><html lang="es"><meta charset="utf-8">'// &
           '<meta name="viewport" content="width=device-width,initial-scale=1">'// &
           '<title>API · TendroForge</title><meta name="theme-color" content="#0c0a07">'// &
           '<link rel="stylesheet" href="/_tf/assets/tf.css">'// &
           '<body class="doc-page"><main class="doc"><p class="kicker"><a href="/">← TendroForge</a> · API</p>'// &
           '<h1>Rutas de la <em>API</em></h1><p>'//to_text(size(routes))// &
           ' rutas, en orden de registro. Generado desde el código al arrancar.</p>'
    do i = 1, size(routes)
      html = html//route_html(routes(i))
    end do
    html = html//'</main></body></html>'
  end function render

  function route_html(route) result(html)
    type(route_info_t), intent(in) :: route
    character(len=:), allocatable :: html

    html = '<section class="route"><h2><span class="verb">'//route%method//'</span> <code>'// &
           html_escape(route%pattern)//'</code></h2><p class="access">'//who_may_call(route%permission)//'</p>'
    if (len(route%summary) > 0) html = html//'<p>'//html_escape(route%summary)//'</p>'
    if (len(route%request_example) > 0) html = html//'<h3>Petición</h3><pre>'// &
                                               html_escape(route%request_example)//'</pre>'
    if (len(route%response_example) > 0) html = html//'<h3>Respuesta</h3><pre>'// &
                                                html_escape(route%response_example)//'</pre>'
    html = html//'</section>'
  end function route_html

  function who_may_call(permission) result(html)
    character(len=*), intent(in) :: permission
    character(len=:), allocatable :: html
    if (len(permission) == 0) then
      html = 'Pública'
    else if (permission == AUTHENTICATED) then
      html = 'Con sesión'
    else
      html = 'Permiso <code>'//html_escape(permission)//'</code>'
    end if
  end function who_may_call

end module tendroforge_api_docs
