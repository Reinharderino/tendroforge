El sistema base trae usuarios, sesiones, roles y permisos. Sus tablas (`tf_*`) se crean solas al arrancar con una base.

```fortran
call use_sessions(app, config)      ! en main, después de use_database
```

## Entrar y salir

```f90f
module sesion_http
  use tendroforge, only: login
  implicit none

  type, json :: credenciales_t
    character(len=:), allocatable :: email, password
  end type credenciales_t

contains

  handler entrar
    type(credenciales_t) :: credenciales
    credenciales = request%json()
    try call login(request, response, credenciales%email, credenciales%password)
    response%status = 204
  end handler entrar
end module sesion_http
```

Las cuentas se crean con `create_user(email, password, user_id, error)`. La contraseña lleva al menos 12 caracteres.

## Proteger una ruta

```fortran
call app%get('/productos', listar, permission='productos.ver')
call app%get('/perfil', perfil, permission=AUTHENTICATED)   ! basta con haber iniciado sesión
```

Sin sesión responde 401; sin el permiso, 403. El handler ni se ejecuta.

```fortran
call define_role('editor', error)
call grant_permission('editor', 'productos.ver', error)
call assign_role(user_id, 'editor', error)
```

Con sesión, cada `POST`, `PUT`, `PATCH` o `DELETE` exige el token CSRF, en la cabecera `X-CSRF-Token` o en el campo `_csrf`. Lo entrega
`csrf_token(request)`.

## Panel, OIDC y clientes de API

| Quiero | Llama en `main` |
|---|---|
| Panel en `/admin` | `use_admin_panel` y `use_admin`, con `ADMIN_EMAIL` definida |
| Login con Google, Entra o Keycloak | `use_oidc` y las variables `OIDC_*` |
| Integraciones sin usuario humano | `use_api_clients` |
| Documentación de la API en `/_tf/api` | `use_api_docs` |

El orden correcto está en el [`main` del ejemplo](https://github.com/Reinharderino/tendroforge/blob/main/examples/hola/app/main.f90), y cada opción, en el
[README](https://github.com/Reinharderino/tendroforge/blob/main/README.md#usuarios-y-sesiones).
