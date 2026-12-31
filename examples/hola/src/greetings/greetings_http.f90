! GENERADO por forge build desde greetings_http.f90f. No editar: cambia el .f90f.
# 1 "greetings_http.f90f"
!> Entrada HTTP del módulo: traduce peticiones al dominio y sus resultados a respuestas. La portada con el formulario
!> de saludo está en landing_http.
module greetings_http
# 7 "greetings_http.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, fields_t, to_text
  use tendroforge, only: json_member, json_new
# 4 "greetings_http.f90f"
  use tendroforge, only: app_t
  use greetings_domain, only: greet
  implicit none
  private
  public :: register_greetings

# 17 "greetings_http.f90"
  type, extends(json_object_t) :: name_t
    character(len=:), allocatable :: name
  contains
    procedure :: from_json => name_t_from_json
    procedure :: from_fields => name_t_from_fields
    procedure :: write_json => name_t_write_json
  end type name_t
# 13 "greetings_http.f90f"

contains
# 28 "greetings_http.f90"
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

# 15 "greetings_http.f90f"

  subroutine register_greetings(app)
    type(app_t), intent(inout) :: app
    call app%get('/api/hello/{name}', show_greeting, summary='Saluda a quien venga en el camino.', &
                 response_example='{"message": "Hola, Ana"}')
    call app%post('/api/hello', create_greeting, summary='Saluda a partir de un JSON.', &
                  request_example='{"name": "Ana"}', response_example='{"message": "Hola, Ana"}')
  end subroutine register_greetings

# 66 "greetings_http.f90"
  subroutine show_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 25 "greetings_http.f90f"
    character(len=:), allocatable :: greeting

# 27 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 27 "greetings_http.f90f"
      call greet(request%param('name'), greeting, error=tf_error)
      if (allocated(tf_error)) then
# 27 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 28 "greetings_http.f90f"
# 28 "greetings_http.f90f"
    call response%json(json_new(json_member('message', greeting)))
# 29 "greetings_http.f90f"
# 90 "greetings_http.f90"
  end subroutine show_greeting
# 30 "greetings_http.f90f"

  !> {"name": "Ana"} -> {"message": "Hola, Ana"}
# 95 "greetings_http.f90"
  subroutine create_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 33 "greetings_http.f90f"
    type(name_t) :: person
    character(len=:), allocatable :: greeting

# 36 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 36 "greetings_http.f90f"
      call request%read_json(person, error=tf_error)
      if (allocated(tf_error)) then
# 36 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 37 "greetings_http.f90f"
# 37 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 37 "greetings_http.f90f"
      call greet(person%name, greeting, error=tf_error)
      if (allocated(tf_error)) then
# 37 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 38 "greetings_http.f90f"
# 38 "greetings_http.f90f"
    call response%json(json_new(json_member('message', greeting)))
# 39 "greetings_http.f90f"
# 133 "greetings_http.f90"
  end subroutine create_greeting
# 40 "greetings_http.f90f"

end module greetings_http
