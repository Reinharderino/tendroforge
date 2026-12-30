!> El bloque `entity`: qué acepta, qué genera y, sobre todo, qué rechaza y con qué línea.
program test_entity
  use forge_schema, only: parse_schema, schema_t
  use forge_transpile, only: transpile_text
  implicit none

  character(len=*), parameter :: NL = achar(10)
  character(len=*), parameter :: SNAPSHOT = '# comentario'//NL//'version 1'//NL// &
    'table productos'//NL// &
    '  column id bigint not_null generated primary_key'//NL// &
    '  column nombre varchar(80) not_null'//NL// &
    '  column precio double not_null'//NL// &
    '  column activo boolean not_null default'//NL// &
    '  column categoria_id integer references(categorias.id)'//NL// &
    '  column costo numeric(12,2)'//NL// &
    '  column creado_en timestamptz not_null default'//NL// &
    '  column datos jsonb'//NL// &
    'table categorias'//NL// &
    '  column id integer not_null generated primary_key'//NL//'  column nombre text not_null'//NL// &
    '  column orden integer'//NL// &
    'table sin_clave'//NL//'  column a text'//NL// &
    'table clave_manual'//NL//'  column codigo text not_null primary_key'//NL// &
    'table request'//NL//'  column id bigint not_null generated primary_key'//NL
  character(len=*), parameter :: BASE = 'entity productos'//NL//"  path('/api/productos')"//NL//'  hidden(datos)'//NL
  character(len=*), parameter :: FINISH = 'end entity productos'//NL
  character(len=*), parameter :: PAGES = '  list public'//NL//"  pages('/productos')"//NL
  integer :: passed = 0, failed = 0
  type(schema_t) :: schema

  call run()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine run()
    character(len=:), allocatable :: error, output
    call parse_schema(SNAPSHOT, schema, error)
    call record('lee el snapshot', len(error) == 0 .and. size(schema%tables) == 5, error)
    if (len(error) > 0) return
    call record('conserva los atributos', schema%tables(1)%columns(2)%max_length == 80 .and. &
                schema%tables(1)%columns(1)%generated .and. schema%tables(1)%columns(4)%has_default, '')
    call expect_schema_error('version 2'//NL, 'schema.snapshot:1: ')
    call expect_schema_error('version 1'//NL//'column a text'//NL, 'schema.snapshot:2: ')
    call expect_schema_error('version 1'//NL//'table t'//NL//'column a text raro'//NL, 'raro')
    call expect_schema_error('', 'vac')

    call expect_generated('modulo y registro', "  list public"//NL, 'module productos_entity')
    call expect_generated('ruta con permiso', "  list permission('productos.ver')"//NL, "permission='productos.ver'")
    call expect_generated('authenticated', '  show authenticated'//NL, 'permission=AUTHENTICATED')
    call expect_generated('pagina', '  list public page(5, 50)'//NL, 'read_page(request, 5, 50,')
    call expect_generated('filtro', '  list public'//NL//'  filter(activo)'//NL, 'productos%activo == by_activo')
    call expect_generated('orden', '  list public'//NL//'  order_by(precio, descending)'//NL, &
                          'order_by(productos%precio, descending=.true.)')
    call expect_generated('desempate por clave', '  list public'//NL//'  order_by(precio)'//NL, &
                          'order_by(productos%id)')
    call expect_generated('sin distinguir mayusculas', '  LIST Public'//NL, 'list_rows')
    call expect_generated('continuacion y comentario', '  list & ! lista'//NL//'    public'//NL, 'list_rows')
    call expect_generated('limite de varchar', '  create public'//NL, 'max_length=80')
    call expect_absent('lo no declarado no existe', '  list public'//NL, 'delete_row')
    call expect_absent('lo oculto no sale en JSON', '  show public'//NL//'  hidden(costo)'//NL, "json_add(json, 'costo'")
    call expect_absent('lo de solo lectura no se lee', '  create public'//NL//'  readonly(creado_en)'//NL, &
                       "read_field(body, 'creado_en'")

    call expect_generated('paginas: ruta de lista', PAGES, "call app%get('/productos', list_page")
    call expect_generated('paginas: heredan el acceso', "  list permission('p.ver')"//NL//"  pages('/productos')"//NL, &
                          "list_page, permission='p.ver'")
    call expect_absent('paginas: sin create no hay alta', PAGES, 'new_page')
    call expect_absent('sin pages no hay HTML', '  list public'//NL, 'list_page')
    call expect_generated('titulo', PAGES//"  title('Mis cosas')"//NL, "'Mis cosas'")
    call expect_generated('titulo por defecto', PAGES, "'Productos'")
    call expect_generated('etiqueta', PAGES//"  label(precio, 'Precio de venta')"//NL, '<th>Precio de venta</th>')
    call expect_generated('etiqueta por defecto', PAGES, '<th>Creado en</th>')
    call expect_absent('columns limita la tabla', PAGES//'  columns(nombre)'//NL, 'cell(row%precio)')
    call expect_generated('selector', PAGES//'  create public'//NL//'  reference(categoria_id, nombre)'//NL, &
                          "load_options('categorias', 'id', 'nombre'")
    call expect_absent('lo oculto no llega al HTML', PAGES//'  create public'//NL//'  hidden(costo)'//NL, 'cell(row%costo)')

    call expect_error('pages sin list', BASE//'  show public'//NL//"  pages('/p')"//NL//FINISH, ':1: ', 'list')
    call expect_error('pages igual a path', BASE//'  list public'//NL//"  pages('/api/productos')"//NL//FINISH, ':1: ', &
                      'distinta')
    call expect_error('title sin pages', BASE//'  list public'//NL//"  title('X')"//NL//FINISH, ':1: ', 'pages')
    call expect_error('columns de columna oculta', BASE//PAGES//'  hidden(costo)'//NL//'  columns(costo)'//NL//FINISH, &
                      ':1: ', 'oculta')
    call expect_error('label sin texto', BASE//PAGES//'  label(precio)'//NL//FINISH, ':6: ', 'label')
    call expect_error('reference sin clave foranea', BASE//PAGES//'  reference(precio, nombre)'//NL//FINISH, ':6: ', &
                      'foránea')
    call expect_error('reference a columna inexistente', BASE//PAGES//'  reference(categoria_id, color)'//NL//FINISH, &
                      ':6: ', 'color')
    call expect_error('reference a columna que no es texto', BASE//PAGES//'  reference(categoria_id, orden)'//NL//FINISH, &
                      ':6: ', 'texto')

    call expect_error('tabla inexistente', 'entity nada'//NL//'end entity'//NL, 'ejemplo.f90f:1: ', 'productos, ')
    call expect_error('nombre de cierre', BASE//'  list public'//NL//'end entity otra'//NL, ':5: ', 'productos')
    call expect_error('sin cerrar', BASE//'  list public'//NL, ':1: ', 'end entity')
    call expect_error('palabra desconocida', BASE//'  liste public'//NL//FINISH, ':4: ', 'liste')
    call expect_error('operacion sin acceso', BASE//'  list'//NL//FINISH, ':4: ', 'permission')
    call expect_error('dos accesos', BASE//"  list public permission('a')"//NL//FINISH, ':4: ', 'un solo')
    call expect_error('operacion repetida', BASE//'  list public'//NL//'  list public'//NL//FINISH, ':5: ', 'repet')
    call expect_error('page fuera de list', BASE//'  show public page(1, 2)'//NL//FINISH, ':4: ', 'page')
    call expect_error('page al reves', BASE//'  list public page(50, 5)'//NL//FINISH, ':4: ', 'page')
    call expect_error('columna inexistente', BASE//'  list public'//NL//'  filter(color)'//NL//FINISH, ':5: ', 'color')
    call expect_error('filtro oculto', BASE//'  list public'//NL//'  hidden(costo)'//NL//'  filter(costo)'//NL//FINISH, &
                      ':1: ', 'oculta')
    call expect_error('filtro sin list', BASE//'  show public'//NL//'  filter(activo)'//NL//FINISH, ':5: ', 'list')
    call expect_error('busqueda en numero', BASE//'  list public'//NL//'  search(precio)'//NL//FINISH, ':5: ', 'texto')
    call expect_error('gancho desconocido', BASE//'  list public'//NL//'  hook(despues)'//NL//FINISH, ':5: ', 'despues')
    call expect_error('ruta sin barra', "entity productos"//NL//"  path('api')"//NL//FINISH, ':2: ', '/')
    call expect_error('ruta sin comillas', "entity productos"//NL//"  path(/api)"//NL//FINISH, ':2: ', 'comillas')
    call expect_error('sin path', 'entity productos'//NL//'  list public'//NL//'  hidden(datos)'//NL//FINISH, ':1: ', 'path')
    call expect_error('sin operaciones', BASE//FINISH, ':1: ', 'ninguna')
    call expect_error('tipo sin soporte visible', "entity productos"//NL//"  path('/p')"//NL//'  list public'//NL//FINISH, &
                      ':1: ', 'jsonb')
    call expect_error('create imposible', BASE//'  create public'//NL//'  readonly(nombre)'//NL//FINISH, ':1: ', 'nombre')
    call expect_error('gancho sin operacion', BASE//'  list public'//NL//'  hook(before_create)'//NL//FINISH, ':1: ', 'create')
    call expect_error('clave oculta', BASE//'  list public'//NL//'  hidden(id)'//NL//FINISH, ':5: ', 'clave')
    call expect_error('tabla sin clave', "entity sin_clave"//NL//"  path('/s')"//NL//'  list public'//NL//'end entity'//NL, &
                      ':1: ', 'clave primaria')
    call expect_error('clave que no genera la base', "entity clave_manual"//NL//"  path('/c')"//NL//'  list public'//NL// &
                      'end entity'//NL, ':1: ', 'clave primaria')
    call expect_error('tabla con nombre reservado', 'entity request'//NL//'end entity'//NL, ':1: ', 'reservad')
    call expect_error('basura al final', BASE//'  list public,'//NL//FINISH, ':4: ', ',')
    call transpile_text('ejemplo.f90f', BASE//'  list public'//NL//FINISH, output, error)
    call record('sin snapshot lo explica', index(error, 'forge schema') > 0, error)

    call transpile_text('ejemplo.f90f', 'integer :: entity'//NL//'entity = 3'//NL, output, error)
    call record('entity sigue siendo un nombre valido', index(output, 'entity = 3') > 0, error)
    call test_markers()
  end subroutine run

  subroutine test_markers()
    character(len=:), allocatable :: output, error
    call transpile_text('x.f90f', 'a = 1'//NL//'q = from(t) &'//NL//'  %take(1)'//NL//'b = 2'//NL, output, error, &
                        markers=.true.)
    call record('tras una consulta vuelve a la linea original', index(output, '# 4 "x.f90f"'//NL//'b = 2') > 0, output)
    call record('la primera linea es la 1', index(output, '# 1 "x.f90f"'//NL//'a = 1') > 0, output)
    call transpile_text('x.f90f', BASE//'  list public'//NL//FINISH//'! fin'//NL, output, error, schema=schema, &
                        markers=.true.)
    call record('el modulo generado se señala en el .f90', index(output, '# 4 "x.f90"'//NL//'module') > 0, output(:200))
    call record('tras la entidad vuelve al .f90f', index(output, '# 6 "x.f90f"'//NL//'! fin') > 0, error)
  end subroutine test_markers

  subroutine record(name, ok, detail)
    character(len=*), intent(in) :: name, detail
    logical, intent(in) :: ok
    if (ok) then
      passed = passed + 1
    else
      failed = failed + 1
      write (*, '(a)') 'FALLA  '//name//' | '//detail
    end if
  end subroutine record

  subroutine expect_schema_error(text, fragment)
    character(len=*), intent(in) :: text, fragment
    type(schema_t) :: broken
    character(len=:), allocatable :: error
    call parse_schema(text, broken, error)
    call record('snapshot invalido', index(error, fragment) > 0, error)
  end subroutine expect_schema_error

  subroutine expect_generated(name, body, fragment)
    character(len=*), intent(in) :: name, body, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', BASE//body//FINISH, output, error, schema=schema)
    call record(name, len(error) == 0 .and. index(output, fragment) > 0, error//' falta: '//fragment)
  end subroutine expect_generated

  subroutine expect_absent(name, body, fragment)
    character(len=*), intent(in) :: name, body, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', BASE//body//FINISH, output, error, schema=schema)
    call record(name, len(error) == 0 .and. index(output, fragment) == 0, error//' sobra: '//fragment)
  end subroutine expect_absent

  subroutine expect_error(name, input, where_at, fragment)
    character(len=*), intent(in) :: name, input, where_at, fragment
    character(len=:), allocatable :: output, error
    call transpile_text('ejemplo.f90f', input, output, error, schema=schema)
    call record(name, index(error, where_at) > 0 .and. index(error, fragment) > 0, 'error: ['//error//']')
  end subroutine expect_error

end program test_entity
