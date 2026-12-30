! GENERADO por forge build desde greetings_http.f90f. No editar: cambia el .f90f.
# 1 "greetings_http.f90f"
!> Entrada HTTP del módulo: traduce peticiones al dominio y sus resultados a respuestas.
module greetings_http
# 6 "greetings_http.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, to_text
# 3 "greetings_http.f90f"
  use tendroforge, only: app_t, error_t, html_escape, pair_list_t
  use greetings_domain, only: greet
  implicit none
  private
  public :: register_greetings

# 15 "greetings_http.f90"
  type, extends(json_object_t) :: name_t
    character(len=:), allocatable :: name
  contains
    procedure :: from_json => name_t_from_json
    procedure :: write_json => name_t_write_json
  end type name_t
# 12 "greetings_http.f90f"

# 24 "greetings_http.f90"
  type, extends(json_object_t) :: message_t
    character(len=:), allocatable :: message
  contains
    procedure :: from_json => message_t_from_json
    procedure :: write_json => message_t_write_json
  end type message_t
# 16 "greetings_http.f90f"

  character(len=*), parameter :: PAGE_START = &
    '<!doctype html><html lang="es"><meta charset="utf-8">'// &
    '<meta name="viewport" content="width=device-width"><title>TendroForge</title><main>'
  character(len=*), parameter :: PAGE_END = '</main></html>'

contains
# 39 "greetings_http.f90"
  recursive subroutine name_t_from_json(self, json, node, path, error)
    class(name_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_text(node, path, 'name', self%name, error, .true.)
  end subroutine name_t_from_json

  recursive subroutine name_t_write_json(self, out)
    class(name_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('name', self%name)
    call out%raw('}')
  end subroutine name_t_write_json

  recursive subroutine message_t_from_json(self, json, node, path, error)
    class(message_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_text(node, path, 'message', self%message, error, .true.)
  end subroutine message_t_from_json

  recursive subroutine message_t_write_json(self, out)
    class(message_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('message', self%message)
    call out%raw('}')
  end subroutine message_t_write_json

# 23 "greetings_http.f90f"

  subroutine register_greetings(app)
    type(app_t), intent(inout) :: app
    call app%get('/', show_form)
    call app%post('/', submit_form)
    call app%get('/api/hello/{name}', show_greeting, summary='Saluda a quien venga en el camino.', &
                 response_example='{"message": "Hola, Ana"}')
    call app%post('/api/hello', create_greeting, summary='Saluda a partir de un JSON.', &
                  request_example='{"name": "Ana"}', response_example='{"message": "Hola, Ana"}')
  end subroutine register_greetings

# 92 "greetings_http.f90"
  subroutine show_form(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 35 "greetings_http.f90f"
    call response%html(PAGE_START//'<h1>Hola desde Fortran</h1>'// &
      '<form method="post"><label>Tu nombre <input name="name" required maxlength="80"></label> '// &
      '<button>Saludar</button></form>'//PAGE_END)
# 101 "greetings_http.f90"
    if (len(request%path) < 0) return
  end subroutine show_form
# 39 "greetings_http.f90f"

  !> Sin try: el error se muestra en la misma página y no como JSON.
# 107 "greetings_http.f90"
  subroutine submit_form(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 42 "greetings_http.f90f"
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
# 129 "greetings_http.f90"
  end subroutine submit_form
# 59 "greetings_http.f90f"

# 133 "greetings_http.f90"
  subroutine show_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 61 "greetings_http.f90f"
    type(message_t) :: reply

    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 63 "greetings_http.f90f"
      call greet(request%param('name'), reply%message, error=tf_error)
      if (allocated(tf_error)) then
# 63 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 64 "greetings_http.f90f"
    call response%json(reply)
# 154 "greetings_http.f90"
  end subroutine show_greeting
# 66 "greetings_http.f90f"

  !> {"name": "Ana"} -> {"message": "Hola, Ana"}
# 159 "greetings_http.f90"
  subroutine create_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 69 "greetings_http.f90f"
    type(name_t) :: person
    type(message_t) :: reply

    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 72 "greetings_http.f90f"
      call request%read_json(person, error=tf_error)
      if (allocated(tf_error)) then
# 72 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 73 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 73 "greetings_http.f90f"
      call greet(person%name, reply%message, error=tf_error)
      if (allocated(tf_error)) then
# 73 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 74 "greetings_http.f90f"
    call response%json(reply)
# 193 "greetings_http.f90"
  end subroutine create_greeting
# 76 "greetings_http.f90f"

end module greetings_http
