Una API de notas con PostgreSQL, desde cero. Al terminar tendrás una app que migra su base, valida lo que recibe y responde JSON.

## 1. Instalar

En Ubuntu 24.04:

```sh
sudo apt install git gfortran libmicrohttpd-dev libpq-dev libargon2-dev libssl-dev libcurl4-openssl-dev curl
curl -fsSL -o /tmp/fpm.F90 https://github.com/fortran-lang/fpm/releases/download/v0.14.0/fpm-0.14.0.F90
gfortran -O1 -fopenmp /tmp/fpm.F90 -o /tmp/fpm && sudo install /tmp/fpm /usr/local/bin/fpm
git clone https://github.com/Reinharderino/tendroforge.git
```

Para la base, un PostgreSQL desechable:

```sh
docker run -d --rm --name notas-db -p 55432:5432 -e POSTGRES_PASSWORD=dev postgres:16
export DATABASE_URL=postgresql://postgres:dev@127.0.0.1:55432/postgres
```

## 2. Crear el proyecto

Al lado de `tendroforge/`. Todavía no hay un comando que lo haga por ti:

```sh
mkdir -p notas/app notas/src notas/migrations
```

`notas/fpm.toml`:

```toml
name = "notas"
version = "0.1.0"

[build]
auto-executables = true

[dependencies]
tendroforge = { path = "../tendroforge" }

[fortran]
implicit-typing = false
implicit-external = false
source-form = "free"
```

## 3. La tabla

`notas/migrations/0001_crear_notas.sql`. Se aplica sola al arrancar:

```sql
CREATE TABLE notas (
  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  titulo varchar(80) NOT NULL,
  texto text,
  creada_en timestamptz NOT NULL DEFAULT now()
);
```

## 4. El módulo

`notas/src/notas_http.f90f`:

```f90f
module notas_http
  use, intrinsic :: iso_fortran_env, only: int64
  use tendroforge, only: app_t
  implicit none
  private
  public :: register_notas

  type, json :: nota_nueva_t
    character(len=:), allocatable :: titulo
    character(len=:), allocatable, optional :: texto
  end type nota_nueva_t

  type, json :: nota_t
    integer(int64) :: id
    character(len=:), allocatable :: titulo
    character(len=:), allocatable, optional :: texto
    character(len=:), allocatable :: creadaEn
  end type nota_t

contains

  subroutine register_notas(app)
    type(app_t), intent(inout) :: app
    call app%get('/api/notas', listar)
    call app%post('/api/notas', crear)
    call app%get('/api/notas/{id}', mostrar)
  end subroutine register_notas

  handler listar
    type(nota_t), allocatable :: notas(:)
    integer :: limite
    limite = request%int('limite', 20)
    notas = db%query('select * from notas order by id desc limit $1', limite)
    call response%json(notas=notas)
  end handler listar

  handler crear
    type(nota_nueva_t) :: nueva
    type(nota_t) :: nota
    nueva = request%json()
    nota = db%one('insert into notas (titulo, texto) values ($1, $2) returning *', nueva%titulo, nueva%texto)
    call response%json(nota, 201)
  end handler crear

  handler mostrar
    type(nota_t) :: nota
    integer(int64) :: id
    id = request%int('id')
    nota = db%one('select * from notas where id = $1', id)
    call response%json(nota)
  end handler mostrar

end module notas_http
```

La columna `creada_en` llena sola el campo `creadaEn`. `texto` es `optional`: puede faltar en el JSON y ser `NULL` en la base.

## 5. El programa

`notas/app/main.f90`:

```fortran
program main
  use tendroforge, only: app_t, config_t, error_t, load_config, log_error, register_health, run_server, use_database
  use notas_http, only: register_notas
  implicit none
  type(app_t), target :: app
  type(config_t) :: config
  type(error_t), allocatable :: error

  call load_config(config, error)
  if (.not. allocated(error)) call use_database(app, config, error)   ! aplica las migraciones
  if (.not. allocated(error)) then
    call register_health(app)
    call register_notas(app)
    call run_server(app, config, error)
  end if
  if (allocated(error)) then
    call log_error(error%message)
    stop 1, quiet=.true.
  end if
end program main
```

## 6. Traducir y correr

```sh
(cd tendroforge/tools/forge && fpm run forge -- build ../../../notas)
cd notas && fpm run
```

`forge build` escribe `src/notas_http.f90` al lado del `.f90f`. Se guarda en git, pero no se edita: repite este paso cada vez que
cambies un `.f90f`.

## 7. Probar

```sh
curl -H 'Content-Type: application/json' -d '{"titulo":"Comprar pan"}' localhost:8080/api/notas
curl localhost:8080/api/notas/1
```

Los errores ya están resueltos, sin haber escrito ninguna validación:

| Petición | Respuesta |
|---|---|
| `GET /api/notas/99` | 404, `El recurso no existe` |
| `POST /api/notas` con `{}` | 422, `Falta el campo "/titulo"` |
| `GET /api/notas?limite=x` | 400, `El parámetro "limite" debe ser un entero` |

Sigue con [Handlers](Handlers), o con [CRUD desde una tabla](CRUD-desde-una-tabla) si prefieres que `forge` escriba todo esto.
