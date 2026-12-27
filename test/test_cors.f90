program test_cors
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t, next_t
  use tendroforge_config, only: config_t
  use tendroforge_cors, only: use_cors
  use tendroforge_http, only: new_request, request_t, response_t
  implicit none

  character(len=*), parameter :: FRONT = 'http://localhost:5173'
  type(app_t) :: app, plain, wildcard, credentialed
  type(config_t) :: config

  ! Sin orígenes configurados, use_cors no registra nada.
  call plain%get('/items', show_items)
  allocate (config%cors_origins(0))
  call use_cors(plain, config)
  call test_disabled()

  call set_origin(FRONT)
  config%cors_headers = 'Content-Type, Authorization'
  config%cors_max_age_s = 600
  call use_cors(app, config)  ! primero: el más externo
  call app%use(block_on_header)
  call app%get('/items', show_items)
  call app%post('/items', show_items)
  call test_simple_request()
  call test_other_origin()
  call test_preflight()
  call test_short_circuit()

  ! La política es del proceso: volver a llamar a use_cors la reemplaza.
  call set_origin('*')
  call use_cors(wildcard, config)
  call wildcard%get('/items', show_items)
  call test_wildcard()
  call set_origin(FRONT)
  config%cors_credentials = .true.
  call use_cors(credentialed, config)
  call credentialed%get('/items', show_items)
  call test_credentials()
  call finish()

contains

  ! Sin `[string_t(...)]`: gfortran pierde memoria con ese constructor (ver tendroforge_database).
  subroutine set_origin(origin)
    character(len=*), intent(in) :: origin
    if (allocated(config%cors_origins)) deallocate (config%cors_origins)
    allocate (config%cors_origins(1))
    config%cors_origins(1)%text = origin
  end subroutine set_origin

  subroutine show_items(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    if (request%method /= '') call response%json('[]')
  end subroutine show_items

  recursive subroutine block_on_header(request, response, next)
    type(request_t), intent(inout) :: request
    type(response_t), intent(inout) :: response
    class(next_t), intent(in) :: next
    if (request%header('x-block') == 'yes') then
      call response%problem(401, 'sin sesion')
      return
    end if
    call next%run(request, response)
  end subroutine block_on_header

  subroutine send(target_app, method, origin, response, preflight_method)
    type(app_t), intent(in) :: target_app
    character(len=*), intent(in) :: method, origin
    type(response_t), intent(out) :: response
    character(len=*), intent(in), optional :: preflight_method
    type(request_t) :: request
    request = new_request(method, '/items')
    if (len(origin) > 0) call request%add_header('Origin', origin)
    if (present(preflight_method)) call request%add_header('Access-Control-Request-Method', preflight_method)
    call target_app%handle(request, response)
  end subroutine send

  subroutine test_disabled()
    type(response_t) :: response
    call send(plain, 'GET', FRONT, response)
    call check('apagado no agrega cabeceras', .not. response%headers%has('Access-Control-Allow-Origin'))
  end subroutine test_disabled

  subroutine test_simple_request()
    type(response_t) :: response
    call send(app, 'GET', FRONT, response)
    call check('peticion permitida responde', response%status == 200)
    call check_text('permite el origen', response%headers%get('Access-Control-Allow-Origin'), FRONT)
    call check_text('expone el id', response%headers%get('Access-Control-Expose-Headers'), 'X-Request-Id')
    call check_text('varia por origen', response%headers%get('Vary'), 'Origin')
    call check('sin credenciales por defecto', .not. response%headers%has('Access-Control-Allow-Credentials'))
    call send(app, 'GET', '', response)
    call check('sin Origin no agrega cabeceras', .not. response%headers%has('Access-Control-Allow-Origin'))
  end subroutine test_simple_request

  subroutine test_other_origin()
    type(response_t) :: response
    call send(app, 'GET', 'https://evil.example', response)
    call check('origen ajeno no se bloquea en el servidor', response%status == 200)
    call check('origen ajeno no recibe permiso', .not. response%headers%has('Access-Control-Allow-Origin'))
    call check_text('origen ajeno tambien varia', response%headers%get('Vary'), 'Origin')
    call send(app, 'GET', FRONT//'.evil.example', response)
    call check('prefijo de origen no vale', .not. response%headers%has('Access-Control-Allow-Origin'))
    call send(app, 'GET', FRONT//' ', response)
    call check('espacio final no vale', .not. response%headers%has('Access-Control-Allow-Origin'))
  end subroutine test_other_origin

  subroutine test_preflight()
    type(response_t) :: response
    call send(app, 'OPTIONS', FRONT, response, 'POST')
    call check('preflight responde 204', response%status == 204)
    call check_text('preflight permite el origen', response%headers%get('Access-Control-Allow-Origin'), FRONT)
    call check_text('preflight anuncia metodos de la ruta', response%headers%get('Access-Control-Allow-Methods'), &
                    'GET, HEAD, POST, OPTIONS')
    call check_text('preflight anuncia cabeceras', response%headers%get('Access-Control-Allow-Headers'), &
                    'Content-Type, Authorization')
    call check_text('preflight se cachea', response%headers%get('Access-Control-Max-Age'), '600')
    call send(app, 'OPTIONS', 'https://evil.example', response, 'POST')
    call check('preflight ajeno sin permiso', .not. response%headers%has('Access-Control-Allow-Methods'))
  end subroutine test_preflight

  subroutine test_short_circuit()
    type(request_t) :: request
    type(response_t) :: response
    request = new_request('GET', '/items')
    call request%add_header('Origin', FRONT)
    call request%add_header('X-Block', 'yes')
    call app%handle(request, response)
    ! Sin esto el frontend vería un error de red en vez del 401.
    call check_text('un 401 del middleware tambien lleva CORS', &
                    response%headers%get('Access-Control-Allow-Origin'), FRONT)
  end subroutine test_short_circuit

  subroutine test_wildcard()
    type(response_t) :: response
    call send(wildcard, 'GET', 'https://cualquiera.example', response)
    call check_text('comodin permite todo', response%headers%get('Access-Control-Allow-Origin'), '*')
  end subroutine test_wildcard

  subroutine test_credentials()
    type(response_t) :: response
    call send(credentialed, 'GET', FRONT, response)
    call check_text('credenciales repite el origen', response%headers%get('Access-Control-Allow-Origin'), FRONT)
    call check_text('credenciales activadas', response%headers%get('Access-Control-Allow-Credentials'), 'true')
  end subroutine test_credentials

end program test_cors
