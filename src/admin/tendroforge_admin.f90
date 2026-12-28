!> Administración del sistema base. use_admin va al final de main, cuando todas las rutas están
!> registradas:
!> - sincroniza el catálogo tf_permissions con los permisos que declaran las rutas;
!> - mantiene el rol "admin" con todos los permisos admin.*;
!> - si ADMIN_EMAIL está definida y esa cuenta existe, le asigna el rol admin (queda auditado).
!> Corre en el maestro antes del fork y cierra su conexión al terminar. Con DATABASE_MIGRATE=false no hace nada.
module tendroforge_admin
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge_app, only: app_t
  use tendroforge_audit, only: audit_system
  use tendroforge_auth, only: assign_role, define_role
  use tendroforge_config, only: config_t
  use tendroforge_database, only: db_disconnect, db_execute, db_query, result_t, sql_params_t
  use tendroforge_error, only: error_t
  use tendroforge_log, only: log_info
  use tendroforge_text, only: to_text
  implicit none
  private
  public :: use_admin, ADMIN_ROLE

  character(len=*), parameter :: ADMIN_ROLE = 'admin'

contains

  subroutine use_admin(app, config, error)
    type(app_t), intent(inout) :: app
    type(config_t), intent(in) :: config
    type(error_t), allocatable, intent(out) :: error

    if (.not. allocated(config%database_url)) return
    if (len(config%database_url) == 0) return
    ! Como las migraciones: DATABASE_MIGRATE=false significa no tocar la base al arrancar.
    if (.not. config%database_migrate) return
    call sync_permissions(app%declared_permissions(), error)
    if (.not. allocated(error)) call sync_admin_role(error)
    if (.not. allocated(error) .and. allocated(config%admin_email)) then
      if (len(config%admin_email) > 0) call bootstrap_admin(config%admin_email, error)
    end if
    call db_disconnect()
  end subroutine use_admin

  !> Marca como declarados los permisos de las rutas (creándolos si faltan) y desmarca los que el código
  !> ya no usa. Estos últimos no se borran: pueden seguir asignados y la decisión es de un administrador.
  subroutine sync_permissions(declared, error)
    character(len=*), intent(in) :: declared
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params

    call params%add(trim(adjustl(declared)))
    call db_execute('INSERT INTO tf_permissions (name, declared) SELECT p, true FROM '// &
                    'unnest(string_to_array(nullif($1, ''''), '' '')) AS p '// &
                    'ON CONFLICT (name) DO UPDATE SET declared = true', params, error)
    if (allocated(error)) return
    call db_execute('UPDATE tf_permissions SET declared = false WHERE declared AND '// &
                    'NOT (name = ANY (coalesce(string_to_array(nullif($1, ''''), '' ''), ''{}'')))', params, error)
  end subroutine sync_permissions

  subroutine sync_admin_role(error)
    type(error_t), allocatable, intent(out) :: error
    call define_role(ADMIN_ROLE, error)
    if (allocated(error)) return
    call db_execute('INSERT INTO tf_role_permissions (role_id, permission) SELECT r.id, p.name '// &
                    'FROM tf_roles r CROSS JOIN tf_permissions p WHERE r.name = '''//ADMIN_ROLE//''' '// &
                    'AND p.name LIKE ''admin.%'' ON CONFLICT DO NOTHING', error=error)
  end subroutine sync_admin_role

  subroutine bootstrap_admin(email, error)
    character(len=*), intent(in) :: email
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    type(result_t) :: found
    integer(int64) :: user_id

    call params%add(trim(email))
    call db_query('SELECT u.id, EXISTS (SELECT 1 FROM tf_user_roles ur JOIN tf_roles r ON r.id = ur.role_id '// &
                  'WHERE ur.user_id = u.id AND r.name = '''//ADMIN_ROLE//''' AND ur.expires_at IS NULL) AS has_role '// &
                  'FROM tf_users u WHERE lower(u.email) = lower($1)', params, found, error)
    if (allocated(error)) return
    if (found%rows() /= 1) then
      call log_info('ADMIN_EMAIL does not match any account yet; no admin was assigned')
      return
    end if
    if (found%as_logical(1, 'has_role')) return
    user_id = found%as_int64(1, 'id')
    call assign_role(user_id, ADMIN_ROLE, error)
    if (allocated(error)) return
    call audit_system('admin.bootstrap', 'user', to_text(int(user_id)), '{"role":"'//ADMIN_ROLE//'"}')
    call log_info('ADMIN_EMAIL: user '//to_text(int(user_id))//' received the admin role')
  end subroutine bootstrap_admin

end module tendroforge_admin
