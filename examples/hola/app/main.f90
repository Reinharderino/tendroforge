!> Raíz de composición: el único lugar que conoce todos los módulos.
program main
  use tendroforge, only: app_t, config_t, error_t, load_config, log_error, register_health, run_server, use_cors, &
                         use_database
  use greetings_http, only: register_greetings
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
    call register_health(app)
    call register_greetings(app)
    call run_server(app, config, error)
  end if
  if (allocated(error)) then
    call log_error(error%code//': '//error%message)
    stop 1, quiet=.true.
  end if
end program main
