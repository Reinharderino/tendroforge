!> Entrada HTTP del módulo: traduce peticiones al dominio y sus resultados a respuestas.
module greetings_http
  use tendroforge, only: app_t, error_t, html_escape, json_string, json_t, pair_list_t, request_t, response_t
  use greetings_domain, only: greet
  implicit none
  private
  public :: register_greetings

  character(len=*), parameter :: PAGE_START = &
    '<!doctype html><html lang="es"><meta charset="utf-8">'// &
    '<meta name="viewport" content="width=device-width"><title>TendroForge</title><main>'
  character(len=*), parameter :: PAGE_END = '</main></html>'

contains

  subroutine register_greetings(app)
    type(app_t), intent(inout) :: app
    call app%get('/', show_form)
    call app%post('/', submit_form)
    call app%get('/api/hello/{name}', show_greeting, summary='Saluda a quien venga en el camino.', &
                 response_example='{"message": "Hola, Ana"}')
    call app%post('/api/hello', create_greeting, summary='Saluda a partir de un JSON.', &
                  request_example='{"name": "Ana"}', response_example='{"message": "Hola, Ana"}')
  end subroutine register_greetings

  subroutine show_form(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%html(PAGE_START//'<h1>Hola desde Fortran</h1>'// &
      '<form method="post"><label>Tu nombre <input name="name" required maxlength="80"></label> '// &
      '<button>Saludar</button></form>'//PAGE_END)
  end subroutine show_form

  subroutine submit_form(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(pair_list_t) :: form
    type(error_t), allocatable :: error
    character(len=:), allocatable :: greeting
    logical :: ok

    call request%read_form(form, ok)
    if (.not. ok) then
      call response%problem(415, 'Se esperaba un formulario válido')
      return
    end if
    call greet(form%get('name'), greeting, error)
    if (allocated(error)) then
      call response%html(PAGE_START//'<p role="alert">'//html_escape(error%message)//'</p>'//PAGE_END, 422)
    else
      call response%html(PAGE_START//'<h1>'//html_escape(greeting)//'</h1>'//PAGE_END)
    end if
  end subroutine submit_form

  subroutine show_greeting(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: greeting

    call greet(request%param('name'), greeting, error)
    if (allocated(error)) then
      call response%problem(422, error%message)
    else
      call response%json('{"message":'//json_string(greeting)//'}')
    end if
  end subroutine show_greeting

  !> {"name": "Ana"} -> {"message": "Hola, Ana"}
  subroutine create_greeting(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    type(json_t) :: body
    type(error_t), allocatable :: error
    character(len=:), allocatable :: name, greeting

    call request%read_json(body, error)
    if (.not. allocated(error)) call body%get_text('/name', name, error)
    if (.not. allocated(error)) call greet(name, greeting, error)
    if (.not. allocated(error)) then
      call response%json('{"message":'//json_string(greeting)//'}')
      return
    end if
    select case (error%code)
    case ('json.content_type'); call response%problem(415, error%message)
    case ('json.invalid', 'json.too_deep'); call response%problem(400, error%message)
    case default; call response%problem(422, error%message)  ! falta el campo, otro tipo o regla de dominio
    end select
  end subroutine create_greeting

end module greetings_http
