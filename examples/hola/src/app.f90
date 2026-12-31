! GENERADO por forge build desde app.f90f. No editar: cambia el .f90f.
# 1 "app.f90f"
!> Une la app con el host: forge escribe aquí cada register_x(app) y cada servicio de src/.
# 5 "app.f90"
module app_modules
  use tendroforge, only: host_t
  use accounts_http, only: register_accounts
  use accounts_pages, only: register_account_pages
  use categorias_entity, only: register_categorias
  use greetings_http, only: register_greetings
  use landing_http, only: register_landing
  use productos_entity, only: register_productos
  implicit none
  private
  public :: wire_modules
contains

  !> Lo escribe `forge build`: las rutas y servicios de los módulos de esta app.
  subroutine wire_modules(host)
    type(host_t), intent(inout) :: host
    call register_accounts(host%app)
    call register_account_pages(host%app)
    call register_categorias(host%app)
    call register_greetings(host%app)
    call register_landing(host%app)
    call register_productos(host%app)
  end subroutine wire_modules
end module app_modules
# 3 "app.f90f"
