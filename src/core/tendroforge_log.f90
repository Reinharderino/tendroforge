!> Logs estructurados: una línea JSON por evento en stdout, donde los recogen Kubernetes y ECS.
!> Maestro y workers comparten stdout; cada línea sale en una sola escritura y lleva el pid.
module tendroforge_log
  use, intrinsic :: iso_c_binding, only: c_char, c_int
  use, intrinsic :: iso_fortran_env, only: output_unit
  use tendroforge_text, only: json_string, to_text
  implicit none
  private
  public :: log_info, log_error, log_request

  integer, parameter :: TIMESTAMP_LENGTH = 24

  interface
    subroutine tendroforge_utc_now(text) bind(C)
      import :: c_char
      character(kind=c_char), intent(out) :: text(*)
    end subroutine tendroforge_utc_now
    integer(c_int) function tendroforge_process_id() bind(C)
      import :: c_int
    end function tendroforge_process_id
  end interface

contains

  subroutine log_info(message)
    character(len=*), intent(in) :: message
    call write_event('info', message, '')
  end subroutine log_info

  subroutine log_error(message)
    character(len=*), intent(in) :: message
    call write_event('error', message, '')
  end subroutine log_error

  !> `path` va sin query string: ahí suelen viajar tokens y datos personales.
  subroutine log_request(method, path, status, duration_ms, request_id)
    character(len=*), intent(in) :: method, path, request_id
    integer, intent(in) :: status, duration_ms
    call write_event('info', 'request', ',"method":'//json_string(method)// &
                     ',"path":'//json_string(path)//',"status":'//to_text(status)// &
                     ',"duration_ms":'//to_text(duration_ms)//',"request_id":'//json_string(request_id))
  end subroutine log_request

  subroutine write_event(level, message, fields)
    character(len=*), intent(in) :: level, message, fields
    character(kind=c_char) :: buffer(TIMESTAMP_LENGTH + 1)
    character(len=TIMESTAMP_LENGTH) :: timestamp

    call tendroforge_utc_now(buffer)
    timestamp = transfer(buffer(:TIMESTAMP_LENGTH), timestamp)
    write (output_unit, '(a)') '{"time":"'//timestamp//'","level":"'//level//'","pid":'// &
      to_text(int(tendroforge_process_id()))//',"message":'//json_string(message)//fields//'}'
    flush (output_unit)
  end subroutine write_event

end module tendroforge_log
