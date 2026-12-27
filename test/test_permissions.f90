!> Permisos declarados en las rutas y roles, contra PostgreSQL (DATABASE_URL), en un esquema propio.
program test_permissions
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, finish
  use tendroforge_app, only: app_t, AUTHENTICATED
  use tendroforge_auth, only: assign_role, create_user, define_role, grant_permission, has_permission, login, &
                              remove_role, use_sessions, SESSION_COOKIE
  use tendroforge_config, only: config_t, load_config
  use tendroforge_crypto, only: sha256_hex
  use tendroforge_database, only: db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_permisos_test', PASSWORD = 'una contraseña larga de verdad'
  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error
  integer(int64) :: editor, viewer
  character(len=:), allocatable :: editor_token, viewer_token

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_permissions necesita DATABASE_URL'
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

  call app%get('/publico', show)
  call app%get('/perfil', show, permission=AUTHENTICATED)
  call app%get('/productos', show, permission='productos.ver')
  call app%delete('/productos/{id}', show, permission='productos.borrar')

  call test_roles()
  call test_routes()
  deallocate (editor_token, viewer_token)
  call finish()

contains

  subroutine show(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%text('ok')
  end subroutine show

  logical function failed_with(error, code)
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: code
    failed_with = allocated(error)
    if (failed_with) failed_with = error%code == code
  end function failed_with

  function sign_in(email) result(token)
    character(len=*), intent(in) :: email
    character(len=:), allocatable :: token, header
    type(request_t) :: request
    type(response_t) :: response
    type(error_t), allocatable :: error
    integer :: i

    request = new_request('POST', '/login')
    call login(request, response, email, PASSWORD, error)
    if (allocated(error)) error stop 'login'
    token = ''
    do i = 1, response%headers%count()
      header = response%headers%value_at(i)
      if (index(header, SESSION_COOKIE//'=') == 1) token = header(len(SESSION_COOKIE) + 2:index(header, ';') - 1)
    end do
  end function sign_in

  integer function status_of(method, path, token)
    character(len=*), intent(in) :: method, path, token
    type(request_t) :: request
    type(response_t) :: response
    request = new_request(method, path)
    if (len(token) > 0) call request%add_header('Cookie', SESSION_COOKIE//'='//token)
    if (method == 'DELETE' .and. len(token) > 0) call request%add_header('X-CSRF-Token', csrf_of(token))
    call app%handle(request, response)
    status_of = response%status
  end function status_of

  !> El token CSRF real de la sesión: así un 403 solo puede venir del permiso.
  function csrf_of(token) result(csrf)
    character(len=*), intent(in) :: token
    character(len=:), allocatable :: csrf
    type(result_t) :: result
    type(error_t), allocatable :: error
    call db_query("select csrf_token from tf_sessions where token_hash = '"//sha256_hex(token)//"'", &
                  result=result, error=error)
    if (allocated(error)) error stop 'csrf'
    csrf = result%as_text(1, 'csrf_token')
  end function csrf_of

  subroutine test_roles()
    type(error_t), allocatable :: error

    call create_user('editora@example.com', PASSWORD, editor, error)
    call create_user('lector@example.com', PASSWORD, viewer, error)
    call define_role('editor', error)
    call check('define un rol', .not. allocated(error))
    call define_role('editor', error)
    call check('definirlo otra vez no falla', .not. allocated(error))
    call grant_permission('editor', 'productos.ver', error)
    call grant_permission('editor', 'productos.borrar', error)
    call grant_permission('editor', 'productos.ver', error)
    call check('conceder dos veces no falla', .not. allocated(error))
    call define_role('lector', error)
    call grant_permission('lector', 'productos.ver', error)
    call assign_role(editor, 'editor', error)
    call check('asigna un rol', .not. allocated(error))
    call assign_role(viewer, 'lector', error)
    call assign_role(viewer, 'no-existe', error)
    call check('rol inexistente', failed_with(error, 'auth.unknown_role'))
    call grant_permission('editor', 'Con Espacios', error)
    call check('nombre de permiso invalido', failed_with(error, 'auth.invalid_name'))
    call define_role('', error)
    call check('nombre de rol vacio', failed_with(error, 'auth.invalid_name'))
  end subroutine test_roles

  subroutine test_routes()
    type(error_t), allocatable :: error
    type(request_t) :: request
    type(response_t) :: response

    editor_token = sign_in('editora@example.com')
    viewer_token = sign_in('lector@example.com')

    call check('ruta publica sin sesion', status_of('GET', '/publico', '') == 200)
    call check('AUTHENTICATED sin sesion es 401', status_of('GET', '/perfil', '') == 401)
    call check('AUTHENTICATED con sesion', status_of('GET', '/perfil', viewer_token) == 200)
    call check('permiso sin sesion es 401', status_of('GET', '/productos', '') == 401)
    call check('permiso concedido por rol', status_of('GET', '/productos', viewer_token) == 200)
    call check('HEAD respeta el permiso', status_of('HEAD', '/productos', '') == 401)
    call check('sin el permiso es 403', status_of('DELETE', '/productos/7', viewer_token) == 403)
    call check('con el permiso llega al handler', status_of('DELETE', '/productos/7', editor_token) == 200)
    call check('404 no revela permisos', status_of('GET', '/nada', '') == 404)
    call check('OPTIONS no exige permiso', status_of('OPTIONS', '/productos', '') == 204)

    request = new_request('GET', '/productos')
    call request%add_header('Cookie', SESSION_COOKIE//'='//viewer_token)
    call app%handle(request, response)
    call remove_role(viewer, 'lector', error)
    call check('quitar el rol corta el acceso en la siguiente peticion', &
               status_of('GET', '/productos', viewer_token) == 403)
    call check('has_permission sin sesion es falso', .not. has_permission(new_request('GET', '/'), 'productos.ver'))
  end subroutine test_routes

end program test_permissions
