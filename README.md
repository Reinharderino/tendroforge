# TendroForge

Framework web para construir monolitos modulares en Fortran y desplegarlos como un contenedor.

```fortran
program main
  use tendroforge
  implicit none
  type(app_t), target :: app
  type(config_t) :: config
  type(error_t), allocatable :: error

  call load_config(config, error)
  call app%get('/hola/{nombre}', saludar)
  if (.not. allocated(error)) call run_server(app, config, error)
  if (allocated(error)) call log_error(error%message)
contains
  subroutine saludar(request, response)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    call response%json('{"mensaje":'//json_string('Hola, '//request%param('nombre'))//'}')
  end subroutine saludar
end program main
```

## Probar

Con Docker, en cualquier sistema:

```sh
docker build -t hola .
docker run --rm -p 8080:8080 hola
```

Abre <http://localhost:8080> o <http://localhost:8080/api/hello/Ana>.

Sin Docker, en Ubuntu 24.04:

```sh
sudo apt install gfortran libmicrohttpd-dev pipx
pipx install fpm==0.14.0
cd examples/hola && fpm run
```

`scripts/check.sh` ejecuta todas las pruebas: unitarias y de punta a punta contra el binario real.

## Configuración

| Variable | Defecto | Uso |
|---|---|---|
| `TENDROFORGE_HOST` | `0.0.0.0` | Dirección IPv4 o IPv6. `127.0.0.1` para desarrollo local, `::` para IPv4 + IPv6 |
| `TENDROFORGE_PORT` | `8080` | Puerto |
| `TENDROFORGE_MAX_BODY_BYTES` | `1048576` | Cuerpo máximo; por encima responde 413 |
| `TENDROFORGE_WORKERS` | CPUs disponibles | Procesos que atienden peticiones. Fíjalo en contenedores con cuota de CPU: la cuota no reduce las CPUs visibles |
| `TENDROFORGE_MAX_CONNECTIONS` | `1000` | Conexiones simultáneas, por worker |
| `TENDROFORGE_IDLE_TIMEOUT_S` | `30` | Cierra conexiones sin actividad |
| `TENDROFORGE_SHUTDOWN_GRACE_S` | `20` | Tiempo para terminar peticiones al recibir SIGTERM |

Un valor inválido impide arrancar.

## Desplegar

- **Kubernetes:** `deploy/kubernetes.yaml`. Reemplaza `REGISTRY` y `TAG`.
- **ECS Fargate:** `deploy/ecs-task-definition.json`. Reemplaza `ACCOUNT_ID`, `REGION` y `TAG`; apunta el
  health check del balanceador a `/health/ready`.

El TLS lo termina el Ingress o el balanceador: el contenedor habla HTTP.

El estado del proyecto está en [RESUMEN.md](RESUMEN.md). La arquitectura, las decisiones y lo que falta están en [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md).
