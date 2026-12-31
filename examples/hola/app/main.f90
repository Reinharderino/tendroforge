!> Raíz de composición: el host trae los servicios del framework y `wire_modules`, que escribe forge,
!> las rutas y servicios de src/. Un módulo nuevo no cambia este archivo.
program main
  use tendroforge, only: host_t
  use app_modules, only: wire_modules
  implicit none
  type(host_t), target :: host

  call host%defaults()  ! cors, base, sesiones, oidc, clientes de API, assets, health, panel, docs y admin
  call wire_modules(host)
  call host%run()
end program main
