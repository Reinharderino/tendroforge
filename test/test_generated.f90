!> El código que genera `forge build`, contra PostgreSQL (DATABASE_URL) y por HTTP, sin sockets.
program test_generated
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, check_text, finish
  use gadgets_entity, only: register_gadgets
  use piezas_entity, only: register_piezas
  use tendroforge_app, only: app_t
  use tendroforge_auth, only: create_user
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_json, only: json_parse, json_t
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_generated_test'
  type(app_t) :: app
  integer(int64) :: user = 0

  call prepare()
  call test_create_and_show()
  call test_rejections()
  call test_update()
  call test_list()
  call test_delete()
  call finish()

contains

  subroutine prepare()
    type(config_t) :: config
    type(error_t), allocatable :: error
    call load_config(config, error)
    if (allocated(error)) error stop 'config'
    if (len(config%database_url) == 0) error stop 'test_generated necesita DATABASE_URL'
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
    config%migrations_dir = 'test/migrations'
    call use_database(app, config, error)
    if (allocated(error)) error stop 'migraciones'
    call create_user('prueba@example.com', 'una contraseña larga de verdad', user, error)
    if (allocated(error)) error stop 'usuario'
    call register_gadgets(app)
    call register_piezas(app)
  end subroutine prepare

  subroutine send(method, target, response, body, header, permissions)
    character(len=*), intent(in) :: method, target
    type(response_t), intent(out) :: response
    character(len=*), intent(in), optional :: body, header, permissions
    type(request_t) :: request

    if (present(body)) then
      request = new_request(method, target, body)
      call request%add_header('Content-Type', 'application/json')
    else
      request = new_request(method, target)
    end if
    if (present(header)) call request%add_header(header(:index(header, '=') - 1), header(index(header, '=') + 1:))
    request%id = 'prueba'
    if (present(permissions)) then
      request%user_id = user
      request%permissions = permissions
    end if
    call app%handle(request, response)
  end subroutine send

  subroutine expect(name, method, target, status, body, header, permissions, fragment)
    character(len=*), intent(in) :: name, method, target
    integer, intent(in) :: status
    character(len=*), intent(in), optional :: body, header, permissions, fragment
    type(response_t) :: response
    character(len=4) :: got
    call send(method, target, response, body, header, permissions)
    write (got, '(i0)') response%status
    call check(name//' | '//got//' '//response%body, response%status == status)
    if (present(fragment)) call check(name//' dice ['//fragment//'] | '//response%body, index(response%body, fragment) > 0)
  end subroutine expect

  !> Crea un gadget y devuelve su id.
  function created(body, header) result(id)
    character(len=*), intent(in) :: body
    character(len=*), intent(in), optional :: header
    character(len=:), allocatable :: id
    type(response_t) :: response
    type(json_t) :: json
    type(error_t), allocatable :: error
    call send('POST', '/gadgets', response, body, header)
    call check('crea '//body//' | '//response%body, response%status == 201)
    call json_parse(response%body, json, error)
    call json%get_text('/id', id, error)
  end function created

  subroutine test_create_and_show()
    character(len=:), allocatable :: id
    type(response_t) :: response
    type(json_t) :: json
    type(error_t), allocatable :: error
    character(len=:), allocatable :: text
    double precision :: number
    integer :: whole
    logical :: truth

    call send('POST', '/gadgets', response, '{"name":"ñandú \"1\"","init":21,"column":"ñññ","peso":0.1,"alto":1.5,'// &
              '"nivel":3,"fecha":"2026-12-30","hecho_en":"2026-12-30T13:09:00","activo":false,'// &
              '"grande":9007199254740993,"precio":"10.50","a":null}')
    call check('crea con todos los tipos | '//response%body, response%status == 201)
    call json_parse(response%body, json, error)
    call check('responde JSON valido', .not. allocated(error))
    if (allocated(error)) return
    call json%get_text('/id', id, error)
    call check_text('Location', response%headers%get('Location'), '/gadgets/'//id)
    call json%get_text('/name', text, error)
    call check_text('columna name', text, 'ñandú "1"')
    call json%get_int('/init', whole, error)
    call check('columna init', whole == 21)
    call json%get_text('/column', text, error)
    call check_text('columna column: 3 caracteres, no bytes', text, 'ñññ')
    call json%get_real('/peso', number, error)
    call check('un real vuelve igual', abs(number - 0.1d0) < tiny(number))
    call json%get_text('/fecha', text, error)
    call check_text('fecha', text, '2026-12-30')
    call json%get_text('/hecho_en', text, error)
    call check_text('timestamp en formato ISO', text, '2026-12-30T13:09:00')
    call json%get_logical('/activo', truth, error)
    call check('booleano falso', .not. truth .and. .not. allocated(error))
    call check('bigint sin perder cifras', index(response%body, '"grande":9007199254740993') > 0)
    call json%get_text('/precio', text, error)
    call check_text('numeric como texto exacto', text, '10.50')
    call json%get_int('/revision', whole, error)
    call check('before_create asigna un campo de solo lectura', whole == 1)
    call json%get_int('/duplicado', whole, error)
    call check('devuelve lo que calcula la base', whole == 42)
    call check('null se conserva', json%is_null('/a'))
    call check('lo oculto no aparece', .not. json%has('/datos'))

    call expect('show exige sesion', 'GET', '/gadgets/'//id, 401)
    call expect('show con sesion', 'GET', '/gadgets/'//id, 200, permissions=' ', fragment=id)
    call expect('uuid inexistente', 'GET', '/gadgets/00000000-0000-0000-0000-000000000000', 404, permissions=' ')
    call expect('uuid mal formado', 'GET', '/gadgets/1', 404, permissions=' ')
    call expect('uuid de forma imposible', 'GET', '/gadgets/------------------------------------', 404, permissions=' ')
    call expect('before_create ve la peticion', 'POST', '/gadgets', 201, '{"name":"con nivel"}', 'x-nivel=alto', &
                fragment='"nivel":9')
    call expect('entero de 32 bits como clave', 'GET', '/piezas/99999999999', 404)
    call expect('clave que no es numero', 'GET', '/piezas/1%20or%201', 404)
    call expect('hijo creado', 'POST', '/piezas', 201, '{"gadget_id":"'//id//'"}', fragment='"id":1')
    call expect('referencia inexistente', 'POST', '/piezas', 409, &
                '{"gadget_id":"00000000-0000-0000-0000-000000000000"}')
  end subroutine test_create_and_show

  subroutine test_rejections()
    call expect('falta un obligatorio', 'POST', '/gadgets', 422, '{"init":1}', fragment='name')
    call expect('null en un obligatorio', 'POST', '/gadgets', 422, '{"name":null}', fragment='name')
    call expect('tipo equivocado', 'POST', '/gadgets', 422, '{"name":"x","init":"1"}', fragment='init')
    call expect('demasiado largo', 'POST', '/gadgets', 422, '{"name":"x","column":"abcd"}', fragment='3')
    call expect('campo de solo lectura', 'POST', '/gadgets', 422, '{"name":"x","revision":7}', fragment='admiten')
    call expect('campo oculto', 'POST', '/gadgets', 422, '{"name":"x","datos":{}}')
    call expect('no revela el campo oculto', 'POST', '/gadgets', 422, '{"name":"x","otro":1}', fragment='admiten')
    call expect('la clave no se escribe', 'POST', '/gadgets', 422, '{"name":"x","id":"a"}')
    call expect('un arreglo no es un objeto', 'POST', '/gadgets', 422, '[1]')
    call expect('JSON roto', 'POST', '/gadgets', 400, '{')
    call expect('sin content-type', 'POST', '/gadgets', 415)
    call expect('fecha imposible', 'POST', '/gadgets', 422, '{"name":"x","fecha":"2026-02-31"}')
    call expect('fuera de rango en la base', 'POST', '/gadgets', 422, '{"name":"x","nivel":70000}')
    call expect('numeric que no es numero', 'POST', '/gadgets', 422, '{"name":"x","precio":"mucho"}')
    call expect('regla propia', 'POST', '/gadgets', 422, '{"name":"prohibido"}', fragment='no se permite')
    call expect('tras un rechazo la conexion sigue util', 'GET', '/gadgets', 200)
    call expect('update no declarado', 'PATCH', '/piezas/1', 405, '{}')
    call expect('list no declarado', 'GET', '/piezas', 405)
  end subroutine test_rejections

  subroutine test_update()
    character(len=:), allocatable :: id
    id = created('{"name":"original","init":5,"a":"queda"}')
    call expect('cambia solo lo enviado', 'PATCH', '/gadgets/'//id, 200, '{"init":6}', fragment='"a":"queda"')
    call expect('before_update cuenta revisiones', 'PATCH', '/gadgets/'//id, 200, '{"init":7}', fragment='"revision":3')
    call expect('null borra el valor', 'PATCH', '/gadgets/'//id, 200, '{"init":null}', fragment='"init":null')
    call expect('null en obligatorio', 'PATCH', '/gadgets/'//id, 422, '{"name":null}')
    call expect('la regla ve la fila completa', 'PATCH', '/gadgets/'//id, 422, '{"name":"prohibido"}')
    call expect('un gancho puede prohibir', 'PATCH', '/gadgets/'//id, 403, '{"init":1}', 'x-bloquear=si')
    call expect('lo rechazado no se guardo', 'GET', '/gadgets/'//id, 200, permissions=' ', fragment='"name":"original"')
    call expect('no existe', 'PATCH', '/gadgets/00000000-0000-0000-0000-000000000000', 404, '{"init":1}')
  end subroutine test_update

  subroutine test_list()
    type(error_t), allocatable :: error
    character(len=:), allocatable :: id
    call db_execute('delete from piezas', error=error)
    call db_execute('delete from gadgets', error=error)
    id = created('{"name":"beta","nivel":1,"activo":true,"peso":2.5}')
    id = created('{"name":"alfa","nivel":1,"activo":true}')
    id = created('{"name":"100%","nivel":5,"activo":false,"column":"zz"}')
    id = created('{"name":"gama_1","init":3,"nivel":0}')
    call expect('ordena y pagina', 'GET', '/gadgets', 200, fragment='"limit":2,"offset":0,"has_more":true')
    call check_order('/gadgets', '100% alfa ')
    call check_order('/gadgets?offset=2', 'beta gama_1 ')
    call expect('ultima pagina', 'GET', '/gadgets?limit=2&offset=2', 200, fragment='"has_more":false')
    call check_order('/gadgets?activo=true&limit=3', 'alfa beta ')
    call check_order('/gadgets?init=3', 'gama_1 ')
    call check_order('/gadgets?peso=2.5', 'beta ')
    call check_order('/gadgets?name=beta', 'beta ')
    call check_order('/gadgets?q=ALF', 'alfa ')
    call check_order('/gadgets?q=ZZ', '100% ')
    call check_order('/gadgets?q=%25', '100% ')
    call check_order('/gadgets?q=_', 'gama_1 ')
    call check_order("/gadgets?q=%27%20or%20%271%27=%271", '')
    call check_order('/gadgets?activo=true&q=a&limit=1', 'alfa ')
    call expect('limite excesivo', 'GET', '/gadgets?limit=4', 400, fragment='entre 1 y 3')
    call expect('limite cero', 'GET', '/gadgets?limit=0', 400)
    call expect('offset negativo', 'GET', '/gadgets?offset=-1', 400)
    call expect('filtro mal escrito', 'GET', '/gadgets?init=3x', 400, fragment='init')
    call expect('booleano mal escrito', 'GET', '/gadgets?activo=si', 400)
    call expect('real mal escrito', 'GET', '/gadgets?peso=2*3', 400)
    call expect('entero fuera de rango', 'GET', '/gadgets?init=99999999999', 400)
  end subroutine test_list

  !> Compara los nombres devueltos, en orden.
  subroutine check_order(target, expected)
    character(len=*), intent(in) :: target, expected
    type(response_t) :: response
    type(json_t) :: json
    type(error_t), allocatable :: error
    character(len=:), allocatable :: names, name
    integer :: i
    call send('GET', target, response)
    call json_parse(response%body, json, error)
    names = ''
    if (allocated(error)) names = 'JSON inválido'
    do i = 0, json%count('/items') - 1
      call json%get_text('/items/'//achar(48 + i)//'/name', name, error)
      names = names//name//' '
    end do
    call check_text(target, names, expected)
  end subroutine check_order

  subroutine test_delete()
    character(len=:), allocatable :: id, other
    type(result_t) :: result
    type(error_t), allocatable :: error
    character(len=*), parameter :: ALLOWED = ' gadgets.borrar '

    id = created('{"name":"borrable"}')
    other = created('{"name":"intocable"}')
    call expect('sin permiso', 'DELETE', '/gadgets/'//id, 403, permissions=' otro ')
    call expect('pieza que lo usa', 'POST', '/piezas', 201, '{"gadget_id":"'//id//'"}')
    call expect('en uso', 'DELETE', '/gadgets/'//id, 409, permissions=ALLOWED)
    call db_execute('delete from piezas', error=error)
    call expect('borra', 'DELETE', '/gadgets/'//id, 204, permissions=ALLOWED)
    call expect('ya no esta', 'DELETE', '/gadgets/'//id, 404, permissions=ALLOWED)
    call expect('before_delete protege', 'DELETE', '/gadgets/'//other, 422, permissions=ALLOWED)
    call db_query("select count(*) as n from tf_audit_log where action = 'gadgets.borrado' and target_id = '"//id//"'", &
                  result=result, error=error)
    call check('audita una sola vez, solo lo que ocurrio', .not. allocated(error))
    if (.not. allocated(error)) call check('una fila de auditoria', result%as_int(1, 'n') == 1)
  end subroutine test_delete

end program test_generated
