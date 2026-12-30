!> El catálogo generado desde src/catalog/*.f90f con sus reglas propias, contra PostgreSQL.
program test_catalog
  use, intrinsic :: iso_fortran_env, only: int64
  use categorias_entity, only: register_categorias
  use productos_entity, only: register_productos
  use tendroforge, only: app_t, config_t, create_user, db_execute, error_t, load_config, request_t, response_t, use_database
  use tendroforge_http, only: new_request
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_catalog_test'
  character(len=*), parameter :: SEE = ' catalogo.ver ', EDIT = ' catalogo.ver catalogo.editar '
  type(app_t) :: app
  integer(int64) :: user = 0
  integer :: failed = 0

  call prepare()
  call expect('anonimo', 'GET', '/api/productos', 401, '', '', '')
  call expect('sin permiso de editar', 'POST', '/api/categorias', 403, SEE, '{"nombre":"Pan"}', '')
  call expect('crea categoria', 'POST', '/api/categorias', 201, EDIT, '{"nombre":"Pan"}', '"id":1')
  call expect('categoria repetida', 'POST', '/api/categorias', 409, EDIT, '{"nombre":"Pan"}', 'Ya existe')
  call expect('crea producto y guarda al autor', 'POST', '/api/productos', 201, EDIT, &
              '{"nombre":"Marraqueta","precio":"1990.00","categoria_id":1}', &
              '"stock":0,"activo":true,"categoria_id":1,"creado_por":1')
  call expect('el costo no sale', 'POST', '/api/productos', 422, EDIT, '{"nombre":"x","precio":"1","costo":"1"}', 'admiten')
  call expect('nombre en blanco', 'POST', '/api/productos', 422, EDIT, '{"nombre":"  ","precio":"1"}', 'vac')
  call expect('stock negativo', 'PATCH', '/api/productos/1', 422, EDIT, '{"stock":-1}', 'negativo')
  call expect('precio negativo: lo impide la base', 'PATCH', '/api/productos/1', 422, EDIT, '{"precio":"-1"}', 'válido')
  call expect('filtra y busca', 'GET', '/api/productos?categoria_id=1&q=marra', 200, SEE, '', 'Marraqueta')
  call expect('categoria en uso', 'DELETE', '/api/categorias/1', 409, EDIT, '', 'uso')
  call expect('borra producto', 'DELETE', '/api/productos/1', 204, EDIT, '', '')
  if (failed > 0) error stop 1
  print '(a)', 'catalogo: correcto'

contains

  subroutine prepare()
    type(config_t) :: config
    type(error_t), allocatable :: error
    call load_config(config, error)
    if (allocated(error)) error stop 'config'
    if (len(config%database_url) == 0) error stop 'test_catalog necesita DATABASE_URL'
    if (index(config%database_url, '?') > 0) then
      config%database_url = config%database_url//'&options=-csearch_path%3D'//SCHEMA
    else
      config%database_url = config%database_url//'?options=-csearch_path%3D'//SCHEMA
    end if
    config%database_migrate = .false.
    call use_database(app, config, error)
    call db_execute('drop schema if exists '//SCHEMA//' cascade', error=error)
    call db_execute('create schema '//SCHEMA, error=error)
    config%database_migrate = .true.
    call use_database(app, config, error)
    if (allocated(error)) error stop 'migraciones'
    call create_user('prueba@example.com', 'una contraseña larga de verdad', user, error)
    if (allocated(error)) error stop 'usuario'
    call register_categorias(app)
    call register_productos(app)
  end subroutine prepare

  !> Con `permissions` vacío, la petición es anónima.
  subroutine expect(name, method, target, status, permissions, body, fragment)
    character(len=*), intent(in) :: name, method, target, permissions, body, fragment
    integer, intent(in) :: status
    type(request_t) :: request
    type(response_t) :: response

    request = new_request(method, target, body)
    call request%add_header('Content-Type', 'application/json')
    if (len(permissions) > 0) then
      request%user_id = user
      request%permissions = permissions
    end if
    call app%handle(request, response)
    if (response%status == status .and. index(response%body, fragment) > 0) return
    failed = failed + 1
    print '(a,i0,2a)', 'FALLA  '//name//' | ', response%status, ' ', response%body
  end subroutine expect

end program test_catalog
