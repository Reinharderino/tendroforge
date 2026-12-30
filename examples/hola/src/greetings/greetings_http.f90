! GENERADO por forge build desde greetings_http.f90f. No editar: cambia el .f90f.
# 1 "greetings_http.f90f"
!> Entrada HTTP del módulo: traduce peticiones al dominio y sus resultados a respuestas.
module greetings_http
# 6 "greetings_http.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, fields_t, to_text
  use tendroforge, only: json_member, json_new
# 3 "greetings_http.f90f"
  use tendroforge, only: app_t, error_t, html_escape, pair_list_t
  use greetings_domain, only: greet
  implicit none
  private
  public :: register_greetings

# 16 "greetings_http.f90"
  type, extends(json_object_t) :: name_t
    character(len=:), allocatable :: name
  contains
    procedure :: from_json => name_t_from_json
    procedure :: from_fields => name_t_from_fields
    procedure :: write_json => name_t_write_json
  end type name_t
# 12 "greetings_http.f90f"

  character(len=*), parameter :: PAGE_START = &
    '<!doctype html><html lang="es"><meta charset="utf-8">'// &
    '<meta name="viewport" content="width=device-width"><title>TendroForge</title><main>'
  character(len=*), parameter :: PAGE_END = '</main></html>'

contains
# 32 "greetings_http.f90"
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

  subroutine name_t_from_fields(self, fields, error)
    class(name_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_text('name', self%name, error, .true.)
  end subroutine name_t_from_fields

  recursive subroutine name_t_write_json(self, out)
    class(name_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('name', self%name)
    call out%raw('}')
  end subroutine name_t_write_json

# 19 "greetings_http.f90f"

  subroutine register_greetings(app)
    type(app_t), intent(inout) :: app
    call app%get('/', show_form)
    call app%post('/', submit_form)
    call app%get('/api/hello/{name}', show_greeting, summary='Saluda a quien venga en el camino.', &
                 response_example='{"message": "Hola, Ana"}')
    call app%post('/api/hello', create_greeting, summary='Saluda a partir de un JSON.', &
                  request_example='{"name": "Ana"}', response_example='{"message": "Hola, Ana"}')
  end subroutine register_greetings

# 72 "greetings_http.f90"
  subroutine show_form(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 31 "greetings_http.f90f"
    call response%html(PAGE_START//'<h1>Hola desde Fortran</h1>'// &
      '<form method="post"><label>Tu nombre <input name="name" required maxlength="80"></label> '// &
      '<button>Saludar</button></form>'//PAGE_END)
# 81 "greetings_http.f90"
    if (len(request%path) < 0) return
  end subroutine show_form
# 35 "greetings_http.f90f"

  !> Sin try: el error se muestra en la misma página y no como JSON.
# 87 "greetings_http.f90"
  subroutine submit_form(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 38 "greetings_http.f90f"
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
# 109 "greetings_http.f90"
  end subroutine submit_form
# 55 "greetings_http.f90f"

# 113 "greetings_http.f90"
  subroutine show_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 57 "greetings_http.f90f"
    character(len=:), allocatable :: greeting

# 59 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 59 "greetings_http.f90f"
      call greet(request%param('name'), greeting, error=tf_error)
      if (allocated(tf_error)) then
# 59 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 60 "greetings_http.f90f"
# 60 "greetings_http.f90f"
    call response%json(json_new(json_member('message', greeting)))
# 61 "greetings_http.f90f"
# 137 "greetings_http.f90"
  end subroutine show_greeting
# 62 "greetings_http.f90f"

  !> {"name": "Ana"} -> {"message": "Hola, Ana"}
# 142 "greetings_http.f90"
  subroutine create_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 65 "greetings_http.f90f"
    type(name_t) :: person
    character(len=:), allocatable :: greeting

# 68 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 68 "greetings_http.f90f"
      call request%read_json(person, error=tf_error)
      if (allocated(tf_error)) then
# 68 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 69 "greetings_http.f90f"
# 69 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 69 "greetings_http.f90f"
      call greet(person%name, greeting, error=tf_error)
      if (allocated(tf_error)) then
# 69 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 70 "greetings_http.f90f"
# 70 "greetings_http.f90f"
    call response%json(json_new(json_member('message', greeting)))
# 71 "greetings_http.f90f"
# 180 "greetings_http.f90"
  end subroutine create_greeting
# 72 "greetings_http.f90f"

end module greetings_http
