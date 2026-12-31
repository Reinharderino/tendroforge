! GENERADO por forge build desde greetings_http.f90f. No editar: cambia el .f90f.
# 1 "greetings_http.f90f"
!> Entrada HTTP del módulo: traduce peticiones al dominio y sus resultados a respuestas. La portada con el formulario
!> de saludo está en landing_http.
module greetings_http
# 7 "greetings_http.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, fields_t, to_text
  use tendroforge, only: json_member, json_new
# 4 "greetings_http.f90f"
  use tendroforge, only: app_t, error_t, job_t, json_parse, log_info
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
    ! Un trabajo en segundo plano, como ejemplo: `enqueue_job('greetings.record', '{"name": "Ana"}', error)` lo encola y
    ! lo ejecuta el worker de trabajos, no el que atiende HTTP. Hace falta DATABASE_URL.
    call app%job('greetings.record', record_greeting)
  end subroutine register_greetings

  !> El payload es JSON: un `type, json` lo lee igual que a una petición. Devolver un error reintenta con espera.
  subroutine record_greeting(job, error)
    type(job_t), intent(in) :: job
    type(error_t), allocatable, intent(out) :: error
    type(name_t) :: person
    character(len=:), allocatable :: greeting

    call json_parse(job%payload, person, error)
    if (allocated(error)) return
    call greet(person%name, greeting, error)
    if (allocated(error)) return
    call log_info('greeting recorded: '//greeting)
  end subroutine record_greeting

# 83 "greetings_http.f90"
  subroutine show_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 42 "greetings_http.f90f"
    character(len=:), allocatable :: greeting

# 44 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 44 "greetings_http.f90f"
      call greet(request%param('name'), greeting, error=tf_error)
      if (allocated(tf_error)) then
# 44 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 45 "greetings_http.f90f"
# 45 "greetings_http.f90f"
    call response%json(json_new(json_member('message', greeting)))
# 46 "greetings_http.f90f"
# 107 "greetings_http.f90"
  end subroutine show_greeting
# 47 "greetings_http.f90f"

  !> {"name": "Ana"} -> {"message": "Hola, Ana"}
# 112 "greetings_http.f90"
  subroutine create_greeting(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 50 "greetings_http.f90f"
    type(name_t) :: person
    character(len=:), allocatable :: greeting

# 53 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 53 "greetings_http.f90f"
      call request%read_json(person, error=tf_error)
      if (allocated(tf_error)) then
# 53 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 54 "greetings_http.f90f"
# 54 "greetings_http.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 54 "greetings_http.f90f"
      call greet(person%name, greeting, error=tf_error)
      if (allocated(tf_error)) then
# 54 "greetings_http.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 55 "greetings_http.f90f"
# 55 "greetings_http.f90f"
    call response%json(json_new(json_member('message', greeting)))
# 56 "greetings_http.f90f"
# 150 "greetings_http.f90"
  end subroutine create_greeting
# 57 "greetings_http.f90f"

end module greetings_http
