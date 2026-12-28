!> Auditoría: quién hizo qué, sobre qué, cuándo y desde dónde. Solo agrega filas a tf_audit_log.
!>
!>     call audit(request, 'admin.role_assigned', 'user', to_text(user_id), '{"role":"editor"}')
!>
!> `details` es JSON (usa json_string para los textos). Si la auditoría falla, queda en el log de errores
!> pero no interrumpe la operación auditada: perder un registro es menos grave que bloquear un login.
module tendroforge_audit
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_database, only: db_execute, sql_params_t
  use tendroforge_error, only: error_t
  use tendroforge_http, only: request_t
  use tendroforge_log, only: log_error
  implicit none
  private
  public :: audit, audit_system

contains

  subroutine audit(request, action, target_type, target_id, details)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: action
    character(len=*), intent(in), optional :: target_type, target_id, details
    type(sql_params_t) :: params

    if (request%user_id > 0) then
      call params%add(request%user_id)
    else
      call params%add_null()
    end if
    if (request%client_id > 0) then
      call params%add(request%client_id)
    else
      call params%add_null()
    end if
    call add_fields(params, action, target_type, target_id, details)
    call params%add(request%client_ip)
    call params%add(request%id)
    call write_entry(params, action)
  end subroutine audit

  !> Lo que hace el propio sistema, sin petición: el arranque, por ejemplo.
  subroutine audit_system(action, target_type, target_id, details)
    character(len=*), intent(in) :: action
    character(len=*), intent(in), optional :: target_type, target_id, details
    type(sql_params_t) :: params

    call params%add_null()
    call params%add_null()
    call add_fields(params, action, target_type, target_id, details)
    call params%add('')
    call params%add('')
    call write_entry(params, action)
  end subroutine audit_system

  subroutine add_fields(params, action, target_type, target_id, details)
    type(sql_params_t), intent(inout) :: params
    character(len=*), intent(in) :: action
    character(len=*), intent(in), optional :: target_type, target_id, details
    call params%add(action)
    if (present(target_type)) then
      call params%add(target_type)
    else
      call params%add('')
    end if
    if (present(target_id)) then
      call params%add(target_id)
    else
      call params%add('')
    end if
    if (present(details)) then
      call params%add(details)
    else
      call params%add('{}')
    end if
  end subroutine add_fields

  subroutine write_entry(params, action)
    type(sql_params_t), intent(in) :: params
    character(len=*), intent(in) :: action
    type(error_t), allocatable :: error
    call db_execute('INSERT INTO tf_audit_log (actor_user_id, actor_client_id, action, target_type, target_id, '// &
                    'details, ip, request_id) VALUES ($1, $2, $3, $4, $5, $6::jsonb, $7, $8)', params, error)
    if (allocated(error)) call log_error('could not audit '//action//': '//error%code//' '//error%message)
  end subroutine write_entry

end module tendroforge_audit
