!> Raíz de composición: el único lugar que conoce todos los módulos de la app.
program main
  use tendroforge, only: host_t
  use accounts_http, only: register_accounts
  use accounts_pages, only: register_account_pages
  use categorias_entity, only: register_categorias
  use greetings_http, only: register_greetings
  use productos_entity, only: register_productos
  implicit none
  type(host_t), target :: host

  call host%defaults()  ! cors, base, sesiones, oidc, clientes de API, assets, health, panel, docs y admin
  call register_greetings(host%app)
  call register_categorias(host%app)  ! generados por forge build desde src/catalog/*.f90f
  call register_productos(host%app)
  call register_accounts(host%app)
  call register_account_pages(host%app)
  call host%run()
end program main
