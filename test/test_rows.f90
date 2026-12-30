!> db%query, db%one, db%value, db%run, request%form() y request%int(...), ejecutados contra PostgreSQL.
program test_rows
  use checks, only: check, check_text, finish
  use shop, only: register_shop
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_rows_test'
  character(len=*), parameter :: FIRST = '{"id":1,"nombre":"pan","precioTotal":990.5,"activo":true,"stock":'
  character(len=*), parameter :: SECOND = '{"id":2,"nombre":"queso ñ","precioTotal":8000,"activo":'
  type(app_t) :: app

  call prepare()
  call test_queries()
  call test_failures()
  call test_forms()
  call test_parameters()
  call test_transaction()
  call finish()

contains

  subroutine prepare()
    type(config_t) :: config
    type(error_t), allocatable :: error
    call load_config(config, error)
    if (allocated(error)) error stop 'config'
    if (len(config%database_url) == 0) error stop 'test_rows necesita DATABASE_URL'
    if (index(config%database_url, '?') > 0) then
      config%database_url = config%database_url//'&options=-csearch_path%3D'//SCHEMA//'%20-ctimezone%3DUTC'
    else
      config%database_url = config%database_url//'?options=-csearch_path%3D'//SCHEMA//'%20-ctimezone%3DUTC'
    end if
    config%database_migrate = .false.
    call use_database(app, config, error)
    call db_execute('drop schema if exists '//SCHEMA//' cascade', error=error)
    call db_execute('create schema '//SCHEMA, error=error)
    call db_execute('create table articulos (id bigint primary key, nombre text not null, precio_total numeric not null, '// &
                    'activo boolean not null default true, stock integer, creado_en timestamptz)', error=error)
    call db_execute("insert into articulos values (1, 'pan', 990.50, true, 7, '2026-12-30 13:09:00Z'), "// &
                    "(2, 'queso ñ', 8000, false, null, null)", error=error)
    if (allocated(error)) error stop 'tabla'
    call register_shop(app)
  end subroutine prepare

  subroutine expect(name, method, target, status, body, exact, content_type)
    character(len=*), intent(in) :: name, method, target, body
    integer, intent(in) :: status
    character(len=*), intent(in), optional :: exact, content_type
    type(request_t) :: request
    type(response_t) :: response
    character(len=4) :: got

    request = new_request(method, target, body)
    if (present(content_type)) then
      call request%add_header('Content-Type', content_type)
    else
      call request%add_header('Content-Type', 'application/x-www-form-urlencoded')
    end if
    request%id = 'prueba'
    call app%handle(request, response)
    write (got, '(i0)') response%status
    call check(name//' | '//got//response%body, response%status == status)
    if (.not. present(exact)) return
    if (status < 300) then
      call check_text(name, response%body, exact)
    else
      call check(name//' dice ['//exact//'] | '//response%body, index(response%body, exact) > 0)
    end if
  end subroutine expect

  subroutine test_queries()
    character(len=*), parameter :: NOTHING = '"creado":null,"noExiste":null}'
    call expect('lista de objetos, y NULL como parametro', 'GET', '/articulos', 200, '', &
                '['//FIRST//'7,"creado":"2026-12-30T13:09:00+00:00","noExiste":null},'//SECOND//'false,"stock":null,'//NOTHING//']')
    call expect('uno, y el valor por defecto si no viene la columna', 'GET', '/articulos/2', 200, '', &
                SECOND//'true,"stock":null,'//NOTHING)
    call expect('uno que no existe', 'GET', '/articulos/99', 404, '', 'no existe')
    call expect('id con otra forma', 'GET', '/articulos/abc', 404, '')
    call expect('consulta en la misma linea', 'GET', '/baratos?max=9000&limite=1', 200, '', &
                '{"articulos":['//SECOND//'false,"stock":null,'//NOTHING//'],"total":1}')
    call expect('valores por defecto', 'GET', '/baratos', 200, '', &
                '{"articulos":['//FIRST//'7,'//NOTHING//'],"total":1}')
    call expect('lista vacia', 'GET', '/baratos?max=1', 200, '', '{"articulos":[],"total":0}')
    call expect('un query_t', 'GET', '/baratos-query', 200, '', '['//FIRST//'7,'//NOTHING//']')
    call expect('valores sueltos', 'GET', '/resumen', 200, '', '{"total":2,"largo":9007199254740993,"promedio":4495.25,'// &
                '"activo":true,"primero":"pan","nada":null}')
    call expect('en un bucle', 'GET', '/pedido', 200, '', '{"id":3,"articulos":['//FIRST//'null,'//NOTHING//','//SECOND// &
                'true,"stock":null,'//NOTHING//'],"destacado":null,"codigos":null}')
  end subroutine test_queries

  !> Los errores de la consulta son del programador: 500, y el detalle solo en el log.
  subroutine test_failures()
    call expect('falta una columna obligatoria', 'GET', '/malas/sin-columna', 500, '', 'Error interno')
    call expect('NULL en un campo obligatorio', 'GET', '/malas/nulo', 500, '', 'Error interno')
    call expect('otro tipo', 'GET', '/malas/tipo', 500, '', 'Error interno')
    call expect('valor NULL', 'GET', '/malas/valor-nulo', 500, '', 'Error interno')
    call expect('SQL con error', 'GET', '/malas/sql', 500, '', 'Error interno')
    call expect('valor sin filas', 'GET', '/malas/vacio', 404, '')
    call expect('un tipo solo con listas', 'GET', '/malas/listas', 200, '', '{"numero":0}')
  end subroutine test_failures

  subroutine test_forms()
    call expect('formulario', 'POST', '/formulario', 200, 'nombre=Ana+Mar%C3%ADa&edad=30&peso=70.5&acepta=on&nota=&hijos=2', &
                '{"nombre":"Ana María","edad":30,"peso":70.5,"acepta":true,"nota":null,"hijos":2}')
    call expect('valores por defecto', 'POST', '/formulario', 200, 'nombre=a&edad=1&peso=', &
                '{"nombre":"a","edad":1,"peso":1.5,"acepta":false,"nota":null,"hijos":null}')
    call expect('falta uno', 'POST', '/formulario', 422, 'nombre=a', 'Falta completar \"edad\"')
    call expect('obligatorio en blanco', 'POST', '/formulario', 422, 'nombre=&edad=1', 'nombre')
    call expect('otro tipo', 'POST', '/formulario', 422, 'nombre=a&edad=x', '\"edad\" debe ser un entero')
    call expect('opcional de otro tipo', 'POST', '/formulario', 422, 'nombre=a&edad=1&hijos=1.5', 'hijos')
    call expect('mal codificado', 'POST', '/formulario', 400, 'nombre=%zz')
    call expect('no es un formulario', 'POST', '/formulario', 415, '{}', content_type='application/json')
  end subroutine test_forms

  subroutine test_parameters()
    call expect('de la ruta y la query', 'GET', '/parametros/5?q=a%20b&activo=false', 200, '', '{"id":5,"activo":false,"q":"a b"}')
    call expect('la ruta manda', 'GET', '/parametros/5?id=9&q=x', 200, '', '{"id":5,"activo":true,"q":"x"}')
    call expect('falta uno', 'GET', '/parametros/5', 400, '', 'Falta el parámetro')
    call expect('otro tipo en la query', 'GET', '/parametros/5?q=a&activo=quizas', 400, '', 'activo')
    call expect('otro tipo en la ruta', 'GET', '/parametros/5x?q=a', 404, '')
    call expect('fuera de rango en la ruta', 'GET', '/parametros/99999999999?q=a', 404, '')
  end subroutine test_parameters

  !> El segundo paso falla: el primero se revierte aunque el handler no lo pida.
  subroutine test_transaction()
    type(result_t) :: result
    type(error_t), allocatable :: error
    call expect('propaga hasta el handler', 'POST', '/ajuste', 409, '', 'Ya existe')
    call db_query('select precio_total from articulos where id = 1', result=result, error=error)
    call check('la conexion sigue util', .not. allocated(error))
    if (allocated(error)) return
    call check_text('nada quedo a medias', result%as_text(1, 'precio_total'), '990.50')
  end subroutine test_transaction

end program test_rows
