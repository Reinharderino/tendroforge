!> Panel /admin contra PostgreSQL (DATABASE_URL), en un esquema propio. La sesión se simula llenando
!> user_id y permissions (el CSRF lo prueba test_sessions); aquí importa qué hace cada página.
program test_admin_panel
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, finish
  use tendroforge_admin_panel, only: use_admin_panel
  use tendroforge_app, only: app_t
  use tendroforge_auth, only: assign_role, create_user, define_role
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_http, only: new_request, request_t, response_t
  use tendroforge_oidc, only: use_oidc
  use tendroforge_text, only: to_text
  implicit none

  character(len=*), parameter :: SCHEMA = 'tf_admin_panel_test', PASSWORD = 'una contraseña larga de verdad'
  character(len=*), parameter :: ALL = ' admin.panel admin.users admin.roles admin.clients admin.oidc admin.jobs admin.audit '
  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error
  type(response_t) :: response
  integer(int64) :: boss

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_admin_panel necesita DATABASE_URL'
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
  config%app_secret_key = repeat('k', 32)
  call use_oidc(app, config)
  call use_admin_panel(app, config)
  call create_user('jefa@example.com', PASSWORD, boss, error)
  call define_role('admin', error)
  call assign_role(boss, 'admin', error)
  call define_role('editor', error)

  call test_access()
  call test_users()
  call test_roles()
  call test_clients()
  call test_oidc()
  call test_jobs()
  call test_audit()
  call finish()

contains

  subroutine send(method, path, body, permissions)
    character(len=*), intent(in) :: method, path
    character(len=*), intent(in), optional :: body, permissions
    type(request_t) :: request

    if (present(body)) then
      request = new_request(method, path, body)
      call request%add_header('content-type', 'application/x-www-form-urlencoded')
    else
      request = new_request(method, path, '')
    end if
    request%user_id = boss
    request%permissions = ALL
    if (present(permissions)) request%permissions = permissions
    call app%handle(request, response)
  end subroutine send

  logical function has(text)
    character(len=*), intent(in) :: text
    has = index(response%body, text) > 0
  end function has

  function header(name) result(value)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    integer :: i
    value = ''
    do i = 1, response%headers%count()
      if (response%headers%name_at(i) == name) value = response%headers%value_at(i)
    end do
  end function header

  function scalar(sql) result(value)
    character(len=*), intent(in) :: sql
    character(len=:), allocatable :: value
    type(result_t) :: found
    type(error_t), allocatable :: error
    value = ''
    call db_query(sql, result=found, error=error)
    if (allocated(error)) return
    if (found%rows() == 1) value = found%as_text(1, 'v')
  end function scalar

  subroutine test_access()
    call send('GET', '/admin')
    call check('el índice responde con las secciones', response%status == 200 .and. has('href="/admin/users"') .and. &
               has('href="/admin/audit"') .and. has('/_tf/assets/tf.css'))
    call check('el panel no queda en cachés', header('Cache-Control') == 'no-store')
    call send('GET', '/admin', permissions=' admin.panel ')
    call check('solo muestra las secciones permitidas', response%status == 200 .and. .not. has('href="/admin/users"'))
    call send('GET', '/admin/users', permissions=' admin.panel ')
    call check('cada sección exige su permiso', response%status == 403)
  end subroutine test_access

  subroutine test_users()
    character(len=:), allocatable :: ana, path

    call send('POST', '/admin/users', 'email=ana%3Cb%3E%40example.com&password=otra+contrase%C3%B1a+larga')
    call check('crear cuenta redirige a su ficha', response%status == 303 .and. index(header('Location'), '/admin/users/') == 1)
    ana = scalar('SELECT id::text AS v FROM tf_users WHERE email = ''ana<b>@example.com''')
    path = '/admin/users/'//ana
    call check('la cuenta existe', len(ana) > 0)
    call send('POST', '/admin/users', 'email=nadie%40example.com&password=corta')
    call check('contraseña corta: 422 con el motivo', response%status == 422 .and. has('al menos'))

    call send('GET', '/admin/users?q=ANA')
    call check('busca por email sin distinguir mayúsculas y escapa', response%status == 200 .and. &
               has('ana&lt;b&gt;@example.com') .and. .not. has('ana<b>') .and. .not. has('jefa@'))
    call send('GET', path)
    call check('ficha de la cuenta', response%status == 200 .and. has('Sin roles') .and. has('0 abiertas'))
    call send('GET', '/admin/users/abc')
    call check('id que no es número: 404', response%status == 404)
    call send('GET', '/admin/users/999999')
    call check('cuenta inexistente: 404', response%status == 404)

    call send('POST', path//'/roles', 'role=editor&expires_at=2099-01-31T18%3A00')
    call check('asigna rol con vencimiento en UTC', response%status == 200 .and. has('2099-01-31 18:00') .and. &
               scalar('SELECT granted_by::text AS v FROM tf_user_roles ur JOIN tf_roles r ON r.id = ur.role_id '// &
                      'WHERE r.name = ''editor''') == to_text(int(boss)))
    call send('POST', path//'/roles', 'role=editor&expires_at=mañana')
    call check('fecha inválida: 422', response%status == 422)
    call send('POST', path//'/roles', 'role=fantasma')
    call check('rol inexistente: 422', response%status == 422)
    call send('POST', path//'/roles/remove', 'role=editor')
    call check('quita el rol', response%status == 200 .and. has('Sin roles'))

    call db_execute('INSERT INTO tf_sessions (token_hash, user_id, csrf_token, expires_at) VALUES '// &
                    '(''h1'', '//ana//', ''c'', now() + interval ''1 hour'')', error=error)
    call send('POST', path//'/disable', '')
    call check('deshabilitar cierra sus sesiones', response%status == 200 .and. has('deshabilitada') .and. &
               scalar('SELECT count(*)::text AS v FROM tf_sessions WHERE user_id = '//ana) == '0')
    call send('POST', path//'/enable', '')
    call check('rehabilitar', scalar('SELECT disabled::text AS v FROM tf_users WHERE id = '//ana) == 'false')
    call send('POST', '/admin/users/'//to_text(int(boss))//'/disable', '')
    call check('no se deshabilita a sí misma', response%status == 422)
    call send('POST', '/admin/users/'//to_text(int(boss))//'/roles/remove', 'role=admin')
    call check('no se quita el rol admin a sí misma', response%status == 422 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_user_roles WHERE user_id = '//to_text(int(boss))) == '1')

    call db_execute('INSERT INTO tf_identities (provider, subject, user_id) VALUES (''google'', ''g-1'', '//ana//')', &
                    error=error)
    call send('GET', path)
    call check('muestra identidades vinculadas', has('g-1'))
    call send('POST', path//'/identities/remove', 'provider=google&subject=g-1')
    call check('desvincula la identidad', response%status == 200 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_identities') == '0')
  end subroutine test_users

  subroutine test_roles()
    call send('POST', '/admin/roles', 'name=lector&description=Solo+lee')
    call check('crea rol con descripción', response%status == 200 .and. has('Solo lee'))
    call send('POST', '/admin/roles', 'name=Mal+Nombre')
    call check('nombre de rol inválido: 422', response%status == 422)
    call db_execute('INSERT INTO tf_permissions (name, declared) VALUES (''docs.ver'', true)', error=error)
    call send('POST', '/admin/roles/lector/permissions', 'permission=docs.ver')
    call check('concede un permiso del catálogo', response%status == 200 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_role_permissions WHERE permission = ''docs.ver''') == '1')
    call send('POST', '/admin/roles/lector/permissions', 'permission=docs.vre')
    call check('no inventa permisos fuera del catálogo', response%status == 422 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_permissions WHERE name = ''docs.vre''') == '0')
    call send('POST', '/admin/roles/lector/permissions/remove', 'permission=docs.ver')
    call check('quita el permiso', response%status == 200 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_role_permissions WHERE permission = ''docs.ver''') == '0')
    call send('POST', '/admin/roles/admin/delete', '')
    call check('el rol admin no se borra', response%status == 422)
    call db_execute('INSERT INTO tf_permissions (name) VALUES (''admin.users'') ON CONFLICT DO NOTHING', error=error)
    call db_execute('INSERT INTO tf_role_permissions (role_id, permission) SELECT id, ''admin.users'' FROM tf_roles '// &
                    'WHERE name = ''admin''', error=error)
    call send('POST', '/admin/roles/admin/permissions/remove', 'permission=admin.users')
    call check('el rol admin conserva sus admin.*', response%status == 422)
    call send('POST', '/admin/roles/lector/delete', '')
    call check('borra un rol', response%status == 200 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_roles WHERE name = ''lector''') == '0')
  end subroutine test_roles

  subroutine test_clients()
    character(len=:), allocatable :: id, first_hash

    call send('POST', '/admin/clients', 'name=erp-nocturno')
    call check('crear cliente muestra el secreto una vez', response%status == 200 .and. has('Guarda este secreto') .and. &
               has('tfc_') .and. header('Cache-Control') == 'no-store')
    id = scalar('SELECT id::text AS v FROM tf_api_clients WHERE name = ''erp-nocturno''')
    first_hash = scalar('SELECT secret_hash AS v FROM tf_api_clients WHERE id = '//id)
    call send('GET', '/admin/clients')
    call check('la lista no vuelve a mostrar el secreto', response%status == 200 .and. .not. has('Guarda este secreto'))
    call send('POST', '/admin/clients', 'name=erp-nocturno')
    call check('nombre repetido: 422', response%status == 422)
    call send('POST', '/admin/clients/'//id//'/roles', 'role=editor&expires_at=')
    call check('asigna rol permanente al cliente', response%status == 200 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_api_client_roles WHERE expires_at IS NULL') == '1')
    call send('POST', '/admin/clients/'//id//'/roles/remove', 'role=editor')
    call check('quita el rol al cliente', scalar('SELECT count(*)::text AS v FROM tf_api_client_roles') == '0')
    call send('POST', '/admin/clients/'//id//'/rotate', '')
    call check('rotar muestra el secreto nuevo', response%status == 200 .and. has('Guarda este secreto') .and. &
               scalar('SELECT secret_hash AS v FROM tf_api_clients WHERE id = '//id) /= first_hash)
    call send('POST', '/admin/clients/'//id//'/disable', '')
    call check('deshabilitar cliente', response%status == 200 .and. has('deshabilitado'))
    call send('POST', '/admin/clients/999999/rotate', '')
    call check('rotar uno inexistente: 422', response%status == 422)
  end subroutine test_clients

  subroutine test_oidc()
    call send('POST', '/admin/oidc', 'name=acme&issuer=https%3A%2F%2Fid.acme.example&client_id=web&'// &
              'client_secret=muy-secreto&enabled=1')
    call check('guarda proveedor', response%status == 200 .and. has('acme') .and. has('habilitado') .and. &
               .not. has('muy-secreto'))
    call check('el secreto queda cifrado', index(scalar('SELECT client_secret_encrypted AS v FROM tf_oidc_providers'), &
               'muy-secreto') == 0)
    call send('POST', '/admin/oidc', 'name=acme&issuer=https%3A%2F%2Fid.acme.example&client_id=web2&client_secret=')
    call check('editar sin secreto conserva el anterior y deshabilita', response%status == 200 .and. &
               scalar('SELECT client_id || enabled::text AS v FROM tf_oidc_providers') == 'web2false')
    call send('POST', '/admin/oidc', 'name=nuevo&issuer=http%3A%2F%2Finseguro&client_id=x&client_secret=y')
    call check('issuer sin https: 422', response%status == 422)
    call send('POST', '/admin/oidc/acme/delete', '')
    call check('borra proveedor', response%status == 200 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_oidc_providers') == '0')
  end subroutine test_oidc

  subroutine test_jobs()
    call db_execute('INSERT INTO tf_jobs (kind, status, attempts, max_attempts, last_error) VALUES '// &
                    '(''correo.enviar'', ''dead'', 3, 3, ''smtp.down: <b>sin conexión</b>''), '// &
                    '(''correo.enviar'', ''pending'', 0, 5, ''''), (''informe'', ''done'', 1, 5, ''''), '// &
                    '(''informe'', ''running'', 1, 5, '''')', error=error)
    call send('GET', '/admin/jobs')
    call check('lista la cola con sus conteos', response%status == 200 .and. has('correo.enviar') .and. has('informe') .and. &
               has('1 pendientes') .and. has('1 en curso') .and. has('1 terminados') .and. has('1 dead'))
    call check('el error se escapa', has('&lt;b&gt;sin conexión') .and. .not. has('<b>sin'))
    call check('aparece en la navegación', has('href="/admin/jobs"'))
    call send('GET', '/admin/jobs?status=dead')
    call check('filtra por estado', has('smtp.down') .and. .not. has('informe'))
    call send('GET', '/admin/jobs?kind=inf&status=nada')
    call check('filtra por prefijo de tipo e ignora un estado inválido', has('informe') .and. .not. has('correo.enviar'))
    call send('GET', '/admin/jobs', permissions=' admin.panel ')
    call check('exige admin.jobs', response%status == 403)

    call send('POST', '/admin/jobs/1/retry', '')
    call check('reintenta un trabajo dead', response%status == 200 .and. has('Trabajo devuelto a la cola') .and. &
               scalar('SELECT status AS v FROM tf_jobs WHERE id = 1') == 'pending' .and. &
               scalar('SELECT attempts::text AS v FROM tf_jobs WHERE id = 1') == '0')
    call send('POST', '/admin/jobs/2/retry', '')
    call check('uno pendiente no se reintenta', response%status == 422)
    call send('POST', '/admin/jobs/4/delete', '')
    call check('uno en curso no se borra', response%status == 422 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_jobs WHERE id = 4') == '1')
    call send('POST', '/admin/jobs/3/delete', '')
    call check('borra uno terminado', response%status == 200 .and. &
               scalar('SELECT count(*)::text AS v FROM tf_jobs WHERE id = 3') == '0')
    call send('POST', '/admin/jobs/abc/retry', '')
    call check('un id que no es número: 404', response%status == 404)
    call check('queda en la auditoría', scalar('SELECT count(*)::text AS v FROM tf_audit_log '// &
               'WHERE action = ''admin.job_retried'' AND target_id = ''1''') == '1')
  end subroutine test_jobs

  subroutine test_audit()
    integer :: i

    call send('GET', '/admin/audit?action=admin.user')
    call check('filtra por prefijo de acción', response%status == 200 .and. has('admin.user_created') .and. &
               has('jefa@example.com') .and. .not. has('admin.role_saved'))
    call check('los detalles se escapan', has('ana&lt;b&gt;@example.com') .and. .not. has('ana<b>'))
    call send('GET', '/admin/audit?target_type=oidc_provider')
    call check('filtra por objetivo; nunca guarda el secreto', has('admin.oidc_saved') .and. .not. has('muy-secreto'))
    call send('GET', '/admin/audit?before=abc')
    call check('before inválido se ignora', response%status == 200)
    do i = 1, 55
      call db_execute('INSERT INTO tf_audit_log (action) VALUES (''test.relleno'')', error=error)
    end do
    call send('GET', '/admin/audit?action=test.')
    call check('pagina de a 50', has('Más antiguos') .and. has('before='))
  end subroutine test_audit

end program test_admin_panel
