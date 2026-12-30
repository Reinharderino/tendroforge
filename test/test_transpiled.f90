! GENERADO por forge build desde test_transpiled.f90f. No editar: cambia el .f90f.
# 1 "test_transpiled.f90f"
!> El camino completo: este .f90f pasa por forge transpile, el .f90 generado compila y consulta
!> PostgreSQL (DATABASE_URL). Si alguien edita uno sin el otro, `forge transpile --check` falla.
program test_transpiled
  use, intrinsic :: iso_fortran_env, only: real64
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_execute, result_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_query, only: changes_t, column_t, query_t, table_t, db_fetch, db_insert, ilike, &
                               operator(==), operator(>), operator(>=), operator(.and.), operator(.or.)
  implicit none

  type, extends(table_t) :: productos_t
    type(column_t) :: id, nombre, precio
  end type productos_t

  type(productos_t) :: productos
  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error

  call productos%init('productos')
  productos%id = productos%column('id')
  productos%nombre = productos%column('nombre')
  productos%precio = productos%column('precio')

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_transpiled necesita DATABASE_URL'
  call use_database(app, config, error)
  if (allocated(error)) error stop 'use_database'
  call db_execute('create temp table productos (id serial primary key, nombre text not null, '// &
                  'precio float8 not null)', error=error)
  if (allocated(error)) error stop 'crear tabla'
  call insert('Pan', 990.0_real64)
  call insert('Pan amasado', 1500.0_real64)
  call insert('Queso', 6000.0_real64)
  call insert("x' or '1'='1", 1.0_real64)
  call run_queries()
  call finish()

contains

  ! En una subrutina y no en el programa principal: gfortran no libera al terminar los allocatable del
  ! programa principal, y valgrind lo contaría como fuga.
  subroutine run_queries()
    type(query_t) :: q
    type(result_t) :: result
    real(real64) :: minimo
    character(len=:), allocatable :: busqueda

    minimo = 1000.0_real64
    busqueda = 'pan'
    call q%reset()
    call q%from(productos)
    call q%where(productos%precio > minimo .and. ilike(productos%nombre, '%'//busqueda//'%'))
    call q%select(productos%nombre, productos%precio)
# 58 "test_transpiled.f90f"
    call db_fetch(q, result, error)
    call check('filtra con variables capturadas', .not. allocated(error) .and. result%rows() == 1)
    if (result%rows() == 1) call check_text('fila esperada', result%as_text(1, 'nombre'), 'Pan amasado')

    call q%reset()
    call q%from(productos)
    call q%where(productos%precio >= 1000.0_real64 .or. productos%nombre == 'Pan')
    call q%order_by(productos%precio, descending=.true.)
    call q%limit(2)
# 66 "test_transpiled.f90f"
    call db_fetch(q, result, error)
    call check('ordena y limita', .not. allocated(error) .and. result%rows() == 2)
    if (result%rows() == 2) call check_text('el mas caro primero', result%as_text(1, 'nombre'), 'Queso')

    busqueda = "x' or '1'='1"
    call q%reset()
    call q%from(productos)
    call q%where(productos%nombre == busqueda)
# 72 "test_transpiled.f90f"
    call db_fetch(q, result, error)
    call check('un valor hostil es solo un valor', .not. allocated(error) .and. result%rows() == 1)
  end subroutine run_queries

  subroutine insert(nombre, precio)
    character(len=*), intent(in) :: nombre
    real(real64), intent(in) :: precio
    type(changes_t) :: changes
    call changes%set(productos%nombre, nombre)
    call changes%set(productos%precio, precio)
    call db_insert(productos, changes, error)
    if (allocated(error)) error stop 'insertar'
  end subroutine insert

end program test_transpiled
