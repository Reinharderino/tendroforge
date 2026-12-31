!> La portada de la demo, servida por el binario: HTML y CSS sin JavaScript.
!>
!> - La red de hifas es un SVG que se escribe una vez, al arrancar (`register_landing` corre en el maestro, antes del fork),
!>   con una caminata aleatoria de semilla fija: la misma red en cada arranque. Crece con una animación CSS.
!> - El indicador de estado se calcula en cada petición con las mismas comprobaciones que `/health/ready`.
!> - La demo es un formulario normal: `POST /` lee el formulario, aplica la regla de dominio y responde la portada con el
!>   resultado (200, o 422 con el motivo).
module landing_http
  use, intrinsic :: iso_fortran_env, only: int64
  use greetings_domain, only: greet
  use landing_text, only: page_template
  use tendroforge, only: app_t, error_t, html_escape, pair_list_t, request_t, response_t, service_ready
  implicit none
  private
  public :: register_landing, network_svg, render_page

  integer, parameter :: WIDTH = 1400, HEIGHT = 900, NODE_COUNT = 7, LINK_COUNT = 9
  integer, parameter :: MAX_PATHS = 150, QUEUE_SIZE = 400, MAX_GENERATION = 2
  real, parameter :: TWO_PI = 6.2831853
  character(len=*), parameter :: NODE_NAMES(NODE_COUNT) = [character(len=8) :: 'http', 'postgres', 'auth', 'json', 'oidc', &
                                                           'admin', 'forge']
  real, parameter :: NODE_X(NODE_COUNT) = [.62, .86, .74, .48, .93, .84, .34]
  real, parameter :: NODE_Y(NODE_COUNT) = [.22, .36, .55, .38, .66, .88, .18]
  integer, parameter :: LINKS(2, LINK_COUNT) = reshape([1, 2, 1, 4, 2, 3, 3, 5, 3, 6, 4, 6, 1, 7, 4, 7, 2, 5], [2, LINK_COUNT])

  !> La portada con la red ya escrita; faltan solo {{status}}, {{name}} y {{result}}.
  character(len=:), allocatable, save :: base_page
  integer(int64), save :: seed = 7_int64

contains

  subroutine register_landing(app)
    type(app_t), intent(inout) :: app

    base_page = replace(page_template(), '{{network}}', network_svg())
    call app%get('/', show_landing, summary='La portada, con el estado del servidor.')
    call app%post('/', submit_demo, summary='La demo: un formulario con name; responde la portada con el saludo o el motivo.')
  end subroutine register_landing

  subroutine show_landing(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%html(render_page('Ana', ''))
  end subroutine show_landing

  subroutine submit_demo(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    character(len=:), allocatable :: greeting, name
    logical :: ok

    call request%read_form(form, ok)
    if (.not. ok) then
      call response%problem(415, 'Se esperaba un formulario válido')
      return
    end if
    name = form%get('name')
    call greet(name, greeting, error)
    if (allocated(error)) then
      call response%html(render_page(name, 'POST / name='//html_escape(name(:min(len(name), 100)))//achar(10)// &
                                     '422 · '//html_escape(error%message)), 422)
    else
      call response%html(render_page(name, 'POST / name='//html_escape(name(:min(len(name), 100)))//achar(10)// &
                                     '200 · '//html_escape(greeting)))
    end if
  end subroutine submit_demo

  !> La portada con el estado de ahora, el nombre del formulario y, si lo hay, el resultado (ya escapado).
  function render_page(name, result) result(page)
    character(len=*), intent(in) :: name, result
    character(len=:), allocatable :: page, status

    if (service_ready()) then
      status = '<span class="status" data-state="ok" role="status"><i></i><span>servidor Fortran en línea</span></span>'
    else
      status = '<span class="status" data-state="down" role="status"><i></i><span>una dependencia no responde</span></span>'
    end if
    page = replace(base_page, '{{status}}', status)
    page = replace(page, '{{name}}', html_escape(name(:min(len(name), 100))))
    page = replace(page, '{{result}}', result)
  end function render_page

  ! ---- la red de hifas ----

  !> Un SVG con las hifas de cada módulo y los enlaces entre ellos. Determinista: la semilla es fija.
  function network_svg() result(svg)
    character(len=:), allocatable :: svg, paths
    real :: qx(QUEUE_SIZE), qy(QUEUE_SIZE), qa(QUEUE_SIZE)
    integer :: qs(QUEUE_SIZE), qg(QUEUE_SIZE)
    integer :: head, tail, count, node, tip, link
    real :: x, y, angle, wander
    integer :: step, steps, generation
    character(len=:), allocatable :: points

    seed = 7_int64
    paths = ''
    head = 1
    tail = 1
    count = 0
    do node = 1, NODE_COUNT
      do tip = 1, 8
        qx(tail) = NODE_X(node)*WIDTH
        qy(tail) = NODE_Y(node)*HEIGHT
        qa(tail) = random()*TWO_PI
        qs(tail) = 16 + int(random()*16)
        qg(tail) = 0
        tail = tail + 1
      end do
    end do

    do while (head < tail .and. count < MAX_PATHS)
      x = qx(head)
      y = qy(head)
      angle = qa(head)
      steps = qs(head)
      generation = qg(head)
      head = head + 1
      points = 'M'//coordinate(x)//coordinate(y)
      do step = 1, steps
        wander = (random() - .5)*.7
        angle = angle + wander
        x = x + cos(angle)*11.
        y = y + sin(angle)*11.
        points = points//' L'//coordinate(x)//coordinate(y)
        if (generation < MAX_GENERATION .and. tail <= QUEUE_SIZE .and. random() < .09) then
          qx(tail) = x
          qy(tail) = y
          qa(tail) = angle + merge(-1., 1., random() < .5)*(.4 + random()*.6)
          qs(tail) = max(6, (steps - step)*7/10)
          qg(tail) = generation + 1
          tail = tail + 1
        end if
      end do
      count = count + 1
      paths = paths//'<path d="'//points//'" pathLength="1" style="--d:'//delay(generation*1.4 + random()*2.)//'s"/>'//achar(10)
    end do

    do link = 1, LINK_COUNT
      paths = paths//link_path(LINKS(1, link), LINKS(2, link), link)
    end do

    svg = '<svg class="net" viewBox="0 0 1400 900" preserveAspectRatio="xMidYMid slice" aria-hidden="true" focusable="false">'// &
          achar(10)//'<defs><radialGradient id="halo"><stop offset="0" stop-color="#f2b45a" stop-opacity=".55"/>'// &
          '<stop offset="1" stop-color="#f2b45a" stop-opacity="0"/></radialGradient></defs>'//achar(10)//paths
    do node = 1, NODE_COUNT
      svg = svg//node_markup(node)
    end do
    svg = svg//'</svg>'
  end function network_svg

  !> Una curva suave entre dos módulos, con una pequeña desviación para que no parezca una regla.
  function link_path(from, to, index) result(markup)
    integer, intent(in) :: from, to, index
    character(len=:), allocatable :: markup
    real :: ax, ay, bx, by, dx, dy, length, offset

    ax = NODE_X(from)*WIDTH
    ay = NODE_Y(from)*HEIGHT
    bx = NODE_X(to)*WIDTH
    by = NODE_Y(to)*HEIGHT
    dx = bx - ax
    dy = by - ay
    length = max(sqrt(dx*dx + dy*dy), 1.)
    offset = (random() - .5)*140.
    markup = '<path class="link" d="M'//coordinate(ax)//coordinate(ay)//' Q'// &
             coordinate((ax + bx)/2 - dy/length*offset)//coordinate((ay + by)/2 + dx/length*offset)// &
             coordinate(bx)//coordinate(by)//'" pathLength="1" style="--d:'//delay(.4 + index*.25)//'s"/>'//achar(10)
  end function link_path

  function node_markup(node) result(markup)
    integer, intent(in) :: node
    character(len=:), allocatable :: markup, label
    integer :: x, y

    x = nint(NODE_X(node)*WIDTH)
    y = nint(NODE_Y(node)*HEIGHT)
    label = trim(NODE_NAMES(node))
    markup = '<circle class="halo" cx="'//integer_text(x)//'" cy="'//integer_text(y)//'" r="26"/>'// &
             '<circle class="core" cx="'//integer_text(x)//'" cy="'//integer_text(y)//'" r="3.5"/>'// &
             '<rect x="'//integer_text(x + 8)//'" y="'//integer_text(y - 22)//'" width="'// &
             integer_text(nint(len(label)*6.8) + 14)//'" height="18" rx="9"/>'// &
             '<text x="'//integer_text(x + 15)//'" y="'//integer_text(y - 9)//'">'//label//'</text>'//achar(10)
  end function node_markup

  ! ---- piezas ----

  !> Un número pseudoaleatorio en [0, 1): el generador de Lehmer, sin desbordes con enteros de 64 bits.
  real function random()
    seed = mod(seed*16807_int64, 2147483647_int64)
    random = real(seed - 1)/2147483646.
  end function random

  !> " 123" : un entero con un espacio delante, para separar coordenadas.
  function coordinate(value) result(text)
    real, intent(in) :: value
    character(len=:), allocatable :: text
    text = ' '//integer_text(nint(value))
  end function coordinate

  function delay(seconds) result(text)
    real, intent(in) :: seconds
    character(len=:), allocatable :: text
    character(len=12) :: buffer
    write (buffer, '(f0.1)') seconds
    text = trim(buffer)
  end function delay

  function integer_text(number) result(text)
    integer, intent(in) :: number
    character(len=:), allocatable :: text
    character(len=12) :: buffer
    write (buffer, '(i0)') number
    text = trim(buffer)
  end function integer_text

  !> `text` con cada `marker` reemplazado por `value`.
  function replace(text, marker, value) result(replaced)
    character(len=*), intent(in) :: text, marker, value
    character(len=:), allocatable :: replaced
    integer :: start, at

    replaced = ''
    start = 1
    do
      at = index(text(start:), marker)
      if (at == 0) exit
      replaced = replaced//text(start:start + at - 2)//value
      start = start + at - 1 + len(marker)
    end do
    replaced = replaced//text(start:)
  end function replace

end module landing_http
