program test_app
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t, next_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_pairs, only: pair_list_t
  implicit none

  type(app_t) :: app

  call app%get('/', show_home)
  call app%get('/items/{id}', show_item)
  call app%get('/items/new', show_new)
  call app%post('/items', create_item)
  call app%delete('/items/{id}', show_item)
  call app%get('/users/{user}/posts/{post}', show_post)
  call app%use(outer)
  call app%use(inner)

  call expect('GET', '/', 200, 'home')
  call expect('GET', '/items/42', 200, 'item 42')
  call expect('GET', '/items/new', 200, 'new')
  call expect('GET', '/items/a%2Fb', 200, 'item a/b')
  call expect('GET', '/items/%6Eew', 200, 'new')
  call expect('GET', '/users/ana/posts/7', 200, 'ana/7')
  call expect('POST', '/items', 201, 'created')
  call expect('HEAD', '/items/42', 200, 'item 42')
  call expect_status('GET', '/nada', 404)
  call expect_status('GET', '/items/42/', 404)
  call expect_status('GET', '/items/', 404)
  call expect_status('PUT', '/items/42', 405)
  call expect_status('GET', '/items/%zz', 400)
  call expect_status('GET', '/items/1?q=%', 400)
  call expect_status('GET', '*', 400)
  call test_allow_header()
  call test_options()
  call test_problem_body()
  call test_query()
  call test_request_id()
  call test_middleware_order()
  call test_middleware_short_circuit()
  call test_headers_and_form()
  call finish()

contains

  subroutine show_home(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%query%has('q')) then
      call response%text('q='//request%query%get('q'))
    else
      call response%text('home')
    end if
  end subroutine show_home

  subroutine show_item(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call response%text('item '//request%param('id'))
  end subroutine show_item

  subroutine show_new(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%params%count() == 0) call response%text('new')
  end subroutine show_new

  subroutine create_item(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method == 'POST') call response%text('created', 201)
  end subroutine create_item

  subroutine show_post(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call response%text(request%param('user')//'/'//request%param('post'))
  end subroutine show_post

  recursive subroutine outer(request, response, next)
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    class(next_t), intent(in) :: next
    if (request%header('x-block') == 'yes') then
      call response%problem(403, 'bloqueado')
      return
    end if
    call response%add_header('X-Trace', 'outer-in')
    call next%run(request, response)
    call response%add_header('X-Trace', 'outer-out')
  end subroutine outer

  recursive subroutine inner(request, response, next)
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    class(next_t), intent(in) :: next
    call response%add_header('X-Trace', 'inner')
    call next%run(request, response)
  end subroutine inner

  subroutine send(method, target, response)
    character(len=*), intent(in) :: method, target
    type(response_t), intent(out) :: response
    type(request_t) :: request
    request = new_request(method, target)
    call app%handle(request, response)
  end subroutine send

  subroutine expect_status(method, target, status)
    character(len=*), intent(in) :: method, target
    integer, intent(in) :: status
    type(response_t) :: response
    call send(method, target, response)
    call check(method//' '//target//' estado', response%status == status)
  end subroutine expect_status

  subroutine expect(method, target, status, body)
    character(len=*), intent(in) :: method, target, body
    integer, intent(in) :: status
    type(response_t) :: response
    call expect_status(method, target, status)
    call send(method, target, response)
    call check_text(method//' '//target, response%body, body)
  end subroutine expect

  subroutine test_allow_header()
    type(response_t) :: response
    call send('PUT', '/items/42', response)
    call check_text('405 informa metodos', response%headers%get('Allow'), 'GET, HEAD, DELETE, OPTIONS')
  end subroutine test_allow_header

  subroutine test_options()
    type(response_t) :: response
    call send('OPTIONS', '/items/42', response)
    call check('OPTIONS responde 204', response%status == 204)
    call check_text('OPTIONS sin cuerpo', response%body, '')
    call check_text('OPTIONS informa metodos', response%headers%get('Allow'), 'GET, HEAD, DELETE, OPTIONS')
    call check('OPTIONS pasa por el middleware', response%headers%has('X-Trace'))
    call send('OPTIONS', '/items', response)
    call check_text('OPTIONS de otra ruta', response%headers%get('Allow'), 'POST, OPTIONS')
    call send('OPTIONS', '/nada', response)
    call check('OPTIONS de ruta inexistente es 404', response%status == 404)
    call send('OPTIONS', '*', response)
    call check('OPTIONS * responde 204', response%status == 204)
    call check_text('OPTIONS * informa todos los metodos', response%headers%get('Allow'), &
                    'GET, HEAD, POST, PUT, PATCH, DELETE, OPTIONS')
  end subroutine test_options

  subroutine test_problem_body()
    type(response_t) :: response
    call send('GET', '/nada', response)
    call check_text('404 es problem+json', response%content_type, 'application/problem+json')
    call check('404 lleva estado', index(response%body, '"status":404') > 0)
  end subroutine test_problem_body

  subroutine test_query()
    call expect('GET', '/?q=a+b%26c', 200, 'q=a b&c')
  end subroutine test_query

  subroutine test_request_id()
    type(request_t) :: request
    type(response_t) :: response
    request = new_request('GET', '/')
    request%id = 'abc-123'
    call app%handle(request, response)
    call check_text('devuelve el id', response%headers%get('X-Request-Id'), 'abc-123')
    call check_text('nosniff siempre', response%headers%get('X-Content-Type-Options'), 'nosniff')
  end subroutine test_request_id

  subroutine test_middleware_order()
    type(response_t) :: response
    character(len=:), allocatable :: trace
    integer :: i
    call send('GET', '/', response)
    trace = ''
    do i = 1, response%headers%count()
      if (response%headers%name_at(i) == 'X-Trace') trace = trace//response%headers%value_at(i)//';'
    end do
    call check_text('orden de middleware', trace, 'outer-in;inner;outer-out;')
  end subroutine test_middleware_order

  subroutine test_middleware_short_circuit()
    type(request_t) :: request
    type(response_t) :: response
    request = new_request('GET', '/')
    call request%add_header('X-Block', 'yes')
    call app%handle(request, response)
    call check('middleware puede cortar', response%status == 403)
  end subroutine test_middleware_short_circuit

  subroutine test_headers_and_form()
    type(request_t) :: request
    type(pair_list_t) :: form
    logical :: ok
    request = new_request('POST', '/items', 'name=Ana')
    call request%read_form(form, ok)
    call check('formulario exige content-type', .not. ok)
    call request%add_header('Content-Type', 'Application/X-WWW-Form-Urlencoded; charset=utf-8')
    call check('cabecera sin distinguir mayusculas', len(request%header('CONTENT-type')) > 0)
    call request%read_form(form, ok)
    call check('lee formulario', ok)
    call check_text('campo de formulario', form%get('name'), 'Ana')
  end subroutine test_headers_and_form

end program test_app
