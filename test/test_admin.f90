!> Núcleo de administración: catálogo de permisos, rol admin, primer administrador, roles con
!> vencimiento y auditoría. Contra PostgreSQL (DATABASE_URL), en un esquema propio.
program test_admin
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, finish
  use tendroforge_admin, only: use_admin
  use tendroforge_app, only: app_t
  use tendroforge_auth, only: assign_role, create_user, define_role, grant_permission, login, logout, use_sessions, &
                              SESSION_COOKIE
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_text, only: to_text
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_admin_test', PASSWORD = 'una contraseña larga de verdad'
  type(app_t) :: app, smaller
  type(config_t) :: config
  type(error_t), allocatable :: error
  integer(int64) :: boss, reader

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_admin necesita DATABASE_URL'
  if (index(config%database_url, '?') > 0) then
    config%database_url = config%database_url//'&options=-csearch_path%3D'//SCHEMA
  else
    config%database_url = config%database_url//'?options=-csearch_path%3D'//SCHEMA
  end if
  config%migrations_dir = '/no/existe'
  config%database_migrate = .false.
  call use_database(app, config, error)
  call db_execute('drop schema if exists '//SCHEMA//' cascade', error=error)
  call db_execute('create schema '//SCHEMA, error=error)
  config%database_migrate = .true.
  call use_database(app, config, error)
  if (allocated(error)) error stop 'migraciones'
  call use_sessions(app, config)
  call app%get('/admin/usuarios', show, permission='admin.usuarios')
  call app%get('/productos', show, permission='productos.ver')
  call create_user('jefa@example.com', PASSWORD, boss, error)
  call create_user('lector@example.com', PASSWORD, reader, error)

  call test_catalog_and_bootstrap()
  call test_role_leases()
  call test_audit_trail()
  call finish()

contains

  subroutine show(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%text('ok')
  end subroutine show

  integer function count_of(sql)
    character(len=*), intent(in) :: sql
    type(result_t) :: result
    type(error_t), allocatable :: error
    call db_query(sql, result=result, error=error)
    count_of = -1
    if (.not. allocated(error)) count_of = result%as_int(1, 'n')
  end function count_of

  function sign_in(email) result(token)
    character(len=*), intent(in) :: email
    character(len=:), allocatable :: token, header
    type(request_t) :: request
    type(response_t) :: response
    type(error_t), allocatable :: error
    integer :: i
    request = new_request('POST', '/login')
    request%client_ip = '192.0.2.10'
    call login(request, response, email, PASSWORD, error)
    token = ''
    do i = 1, response%headers%count()
      header = response%headers%value_at(i)
      if (index(header, SESSION_COOKIE//'=') == 1) token = header(len(SESSION_COOKIE) + 2:index(header, ';') - 1)
    end do
  end function sign_in

  integer function status_of(path, token)
    character(len=*), intent(in) :: path, token
    type(request_t) :: request
    type(response_t) :: response
    request = new_request('GET', path)
    call request%add_header('Cookie', SESSION_COOKIE//'='//token)
    call app%handle(request, response)
    status_of = response%status
  end function status_of

  subroutine test_catalog_and_bootstrap()
    type(error_t), allocatable :: error

    config%admin_email = 'JEFA@example.com'
    call use_admin(app, config, error)
    call check('use_admin funciona', .not. allocated(error))
    call check('registra los permisos de las rutas', count_of("select count(*) as n from tf_permissions "// &
               "where declared and name in ('admin.usuarios', 'productos.ver')") == 2)
    call check('el rol admin recibe los permisos admin.*', count_of("select count(*) as n from tf_role_permissions rp "// &
               "join tf_roles r on r.id = rp.role_id where r.name = 'admin' and rp.permission = 'admin.usuarios'") == 1)
    call check('pero no los de la app', count_of("select count(*) as n from tf_role_permissions rp "// &
               "join tf_roles r on r.id = rp.role_id where r.name = 'admin' and rp.permission = 'productos.ver'") == 0)
    call check('ADMIN_EMAIL recibe el rol admin', count_of("select count(*) as n from tf_user_roles ur join tf_roles r "// &
               "on r.id = ur.role_id where r.name = 'admin' and ur.user_id = "//to_text(int(boss))) == 1)
    call check('y queda auditado', count_of("select count(*) as n from tf_audit_log where action = 'admin.bootstrap' "// &
               "and target_id = '"//to_text(int(boss))//"' and actor_user_id is null") == 1)
    call use_admin(app, config, error)
    call check('es idempotente', count_of("select count(*) as n from tf_audit_log where action = 'admin.bootstrap'") == 1)
    call check('la admin entra a la administracion', status_of('/admin/usuarios', sign_in('jefa@example.com')) == 200)

    call smaller%get('/admin/usuarios', show, permission='admin.usuarios')
    call use_admin(smaller, config, error)
    call check('un permiso que el codigo ya no usa queda sin declarar, no se borra', &
               count_of("select count(*) as n from tf_permissions where name = 'productos.ver' and not declared") == 1)
    call grant_permission('admin', 'reportes.exportar', error)
    call check('conceder crea el permiso en el catalogo', &
               count_of("select count(*) as n from tf_permissions where name = 'reportes.exportar'") == 1)
  end subroutine test_catalog_and_bootstrap

  subroutine test_role_leases()
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token

    call define_role('lector', error)
    call grant_permission('lector', 'productos.ver', error)
    token = sign_in('lector@example.com')
    call check('sin el rol, 403', status_of('/productos', token) == 403)
    call assign_role(reader, 'lector', error, expires_at='2100-01-01T00:00:00Z', granted_by=boss)
    call check('con un rol que vence en el futuro, entra', status_of('/productos', token) == 200)
    call check('registra quien lo concedio', count_of("select count(*) as n from tf_user_roles where user_id = "// &
               to_text(int(reader))//" and granted_by = "//to_text(int(boss))) == 1)
    call assign_role(reader, 'lector', error, expires_at='2000-01-01T00:00:00Z')
    call check('al vencer, el permiso desaparece solo', status_of('/productos', token) == 403)
    call assign_role(reader, 'lector', error)
    call check('reasignarlo sin fecha lo vuelve permanente', status_of('/productos', token) == 200)
    call assign_role(reader, 'lector', error, expires_at='mañana')
    call check('fecha invalida', allocated(error))
    if (allocated(error)) call check('con un codigo propio', error%code == 'auth.invalid_date')
  end subroutine test_role_leases

  subroutine test_audit_trail()
    type(request_t) :: request
    type(response_t) :: response
    type(error_t), allocatable :: error
    character(len=:), allocatable :: token

    request = new_request('POST', '/login')
    request%client_ip = '192.0.2.99'
    request%id = 'pedido-123'
    call login(request, response, 'lector@example.com', 'equivocada pero bien larga', error)
    call check('un login fallido queda auditado con IP y request id', count_of("select count(*) as n from "// &
               "tf_audit_log where action = 'auth.login_failed' and target_id = 'lector@example.com' and "// &
               "ip = '192.0.2.99' and request_id = 'pedido-123'") == 1)
    token = sign_in('lector@example.com')
    call check('un login correcto queda auditado', count_of("select count(*) as n from tf_audit_log where "// &
               "action = 'auth.login' and target_id = '"//to_text(int(reader))//"'") >= 1)
    request = new_request('POST', '/salir')
    request%user_id = reader
    call request%add_header('Cookie', SESSION_COOKIE//'='//token)
    call logout(request, response)
    call check('el logout queda auditado con su actor', count_of("select count(*) as n from tf_audit_log where "// &
               "action = 'auth.logout' and actor_user_id = "//to_text(int(reader))) == 1)
  end subroutine test_audit_trail

end program test_admin
