!> La portada: la red de hifas es estable, la página no deja marcadores sin llenar, escapa lo que viene del usuario y
!> no lleva JavaScript.
program test_landing
  use landing_http, only: network_svg, register_landing, render_page
  use tendroforge, only: app_t, request_t, response_t
  use tendroforge_http, only: new_request
  implicit none

  call run()
  print '(a)', 'landing: correcto'

contains

  subroutine run()
    type(app_t) :: app
    type(request_t) :: request
    type(response_t) :: response
    character(len=:), allocatable :: first, second, page

    first = network_svg()
    second = network_svg()
    if (first /= second) error stop 'la red debe ser la misma en cada arranque'
    if (index(first, '<svg class="net"') /= 1) error stop 'la red empieza con el svg'
    if (index(first, '</svg>') /= len(first) - 5) error stop 'la red termina con el svg'
    if (index(first, 'class="link"') == 0) error stop 'faltan los enlaces entre modulos'
    if (len(first) < 5000 .or. len(first) > 60000) error stop 'el tamano de la red es razonable'

    call register_landing(app)
    page = render_page('Ana', '200 · Hola, Ana')
    if (index(page, '{{') /= 0) error stop 'quedo un marcador sin llenar'
    if (index(page, '<svg class="net"') == 0) error stop 'la portada lleva la red'
    if (index(page, 'value="Ana"') == 0) error stop 'el formulario conserva el nombre'
    if (index(page, 'Hola, Ana') == 0) error stop 'el resultado aparece'
    if (index(page, '<script') /= 0) error stop 'sin JavaScript'
    page = render_page('<b>"x"</b>', '')
    if (index(page, '<b>') /= 0) error stop 'el nombre se escapa'
    if (index(page, '&lt;b&gt;') == 0) error stop 'el nombre escapado'

    request = new_request('GET', '/')
    call app%handle(request, response)
    if (response%status /= 200) error stop 'GET / responde 200'
    if (index(response%body, 'servidor Fortran en línea') == 0) error stop 'el estado sin base de datos es en linea'
    request = new_request('POST', '/', 'name=%3Cscript%3E')
    call request%add_header('Content-Type', 'application/x-www-form-urlencoded')
    call app%handle(request, response)
    if (response%status /= 200) error stop 'un nombre cualquiera es valido'
    if (index(response%body, '&lt;script&gt;') == 0 .or. index(response%body, '<script') /= 0) error stop 'el POST escapa'
    request = new_request('POST', '/', 'name=')
    call request%add_header('Content-Type', 'application/x-www-form-urlencoded')
    call app%handle(request, response)
    if (response%status /= 422) error stop 'un nombre vacio es 422'
  end subroutine run

end program test_landing
