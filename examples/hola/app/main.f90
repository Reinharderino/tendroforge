!> Raíz de composición: el único lugar que conoce todos los módulos.
program main
  use tendroforge, only: app_t, config_t, error_t, load_config, log_error, register_health, run_server, use_cors, &
                         use_admin, use_admin_panel, use_api_clients, use_api_docs, use_assets, use_database, use_oidc, use_sessions
  use accounts_http, only: register_accounts
  use accounts_pages, only: register_account_pages
  use categorias_entity, only: register_categorias
  use greetings_http, only: register_greetings
  use productos_entity, only: register_productos
  implicit none
  type(app_t), target :: app
  type(config_t) :: config
  type(error_t), allocatable :: error

  call load_config(config, error)
  if (.not. allocated(error)) then
    call use_cors(app, config)  ! primero: también cubre lo que corte otro middleware
    ! Solo si DATABASE_URL está definida; aplica las migraciones aquí, en el maestro, antes del fork.
    call use_database(app, config, error)
  end if
  if (.not. allocated(error)) then
    call use_sessions(app, config)  ! solo con base de datos
    call use_oidc(app, config)      ! solo si OIDC_PROVIDERS está definida
    call use_api_clients(app, config)  ! POST /oauth/token para integraciones
    call use_assets(app, config)    ! /_tf/assets: fuentes y tema, desde ASSETS_DIR
    call register_health(app)
    call register_greetings(app)
    call register_categorias(app)   ! generados por forge build desde src/catalog/*.f90f
    call register_productos(app)
    call register_accounts(app)
    call register_account_pages(app)
    ! Al final, con todas las rutas registradas: la documentación (/_tf/api), y luego permisos y primer admin.
    call use_admin_panel(app, config)  ! /admin, solo con base de datos
    call use_api_docs(app)
    call use_admin(app, config, error)
  end if
  if (.not. allocated(error)) then
    call run_server(app, config, error)
  end if
  if (allocated(error)) then
    call log_error(error%code//': '//error%message)
    stop 1, quiet=.true.
  end if
end program main
