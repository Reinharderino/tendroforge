!> Query builder: primero el SQL que genera (sin base), después contra PostgreSQL (DATABASE_URL).
program test_query
  use, intrinsic :: iso_fortran_env, only: real64
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_execute, result_t, sql_params_t, use_database
  use tendroforge_error, only: error_t
  use tendroforge_query, only: changes_t, column_t, condition_t, query_t, table_t, db_delete, db_fetch, db_insert, &
                               db_update, ilike, is_null, operator(==), operator(/=), operator(<), operator(<=), &
                               operator(>), operator(>=), operator(.and.), operator(.or.), operator(.not.)
  implicit none

  !> Lo que en la etapa 5 generará el scaffold desde el catálogo de PostgreSQL.
  type, extends(table_t) :: productos_t
    type(column_t) :: id, nombre, precio, activo, nota
  end type productos_t

  type(productos_t) :: p
  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error

  call p%init('productos')
  p%id = p%column('id')
  p%nombre = p%column('nombre')
  p%precio = p%column('precio')
  p%activo = p%column('activo')
  p%nota = p%column('nota')

  call test_select_sql()
  call test_conditions_sql()
  call test_injection_stays_in_params()
  call test_changes_sql()

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_query necesita DATABASE_URL (un PostgreSQL de pruebas)'
  call use_database(app, config, error)
  if (allocated(error)) error stop 'use_database'
  call test_against_database()
  call finish()

contains

  subroutine expect_params(name, params, expected)
    character(len=*), intent(in) :: name
    type(sql_params_t), intent(in) :: params
    character(len=*), intent(in) :: expected(:)
    integer :: i
    call check(name//': cantidad de parametros', params%count() == size(expected))
    do i = 1, min(params%count(), size(expected))
      call check_text(name//': parametro', params%value_at(i), trim(expected(i)))
    end do
  end subroutine expect_params

  subroutine test_select_sql()
    type(query_t) :: q
    real(real64) :: minimo
    character(len=:), allocatable :: busqueda

    minimo = 1000.5_real64
    busqueda = 'pan'
    call q%from(p)
    call q%select(p%nombre, p%precio)
    call q%where(p%precio > minimo .and. p%nombre == busqueda)
    call q%order_by(p%precio, descending=.true.)
    call q%limit(20)
    call q%offset(40)
    call check_text('select completo', q%to_sql(), &
      'SELECT "productos"."nombre", "productos"."precio" FROM "productos" '// &
      'WHERE ("productos"."precio" > $1 AND "productos"."nombre" = $2) '// &
      'ORDER BY "productos"."precio" DESC LIMIT 20 OFFSET 40')
    call expect_params('select completo', q%parameters(), [character(len=24) :: '1.00050000000000000E+003', 'pan'])

    call q%reset()
    call q%from(p)
    call check_text('sin select trae todas las columnas', q%to_sql(), 'SELECT * FROM "productos"')
    call q%where(p%activo == .true.)
    call q%where(p%id >= 10)
    call check_text('varios where se combinan con AND', q%to_sql(), &
      'SELECT * FROM "productos" WHERE "productos"."activo" = $1 AND "productos"."id" >= $2')
    call expect_params('varios where', q%parameters(), [character(len=4) :: 'true', '10'])
  end subroutine test_select_sql

  subroutine test_conditions_sql()
    type(query_t) :: q
    call q%from(p)
    call q%where(.not. (p%id < 5 .or. p%id <= 1) .and. p%nombre /= 'x' .or. is_null(p%nota))
    call check_text('precedencia como en Fortran: .not. > .and. > .or.', q%to_sql(), &
      'SELECT * FROM "productos" WHERE ((NOT (("productos"."id" < $1 OR "productos"."id" <= $2)) '// &
      'AND "productos"."nombre" <> $3) OR "productos"."nota" IS NULL)')
    call q%reset()
    call q%from(p)
    call q%where(ilike(p%nombre, '%pan%'))
    call check_text('ilike', q%to_sql(), 'SELECT * FROM "productos" WHERE "productos"."nombre" ILIKE $1')
  end subroutine test_conditions_sql

  subroutine test_injection_stays_in_params()
    character(len=*), parameter :: ATTACK = "x' OR '1'='1"
    type(query_t) :: q
    call q%from(p)
    call q%where(p%nombre == ATTACK)
    call check_text('el SQL no cambia con un valor hostil', q%to_sql(), &
      'SELECT * FROM "productos" WHERE "productos"."nombre" = $1')
    call expect_params('valor hostil', q%parameters(), [character(len=len(ATTACK)) :: ATTACK])
  end subroutine test_injection_stays_in_params

  subroutine test_changes_sql()
    type(changes_t) :: changes
    type(condition_t) :: target
    call changes%set(p%nombre, 'Pan')
    call changes%set(p%precio, 990.0_real64)
    call changes%set_null(p%nota)
    target = p%id == 7
    call check_text('update numera SET y despues WHERE', changes%update_sql(p, target), &
      'UPDATE "productos" SET "nombre" = $1, "precio" = $2, "nota" = $3 WHERE "productos"."id" = $4')
    call check_text('insert', changes%insert_sql(p), &
      'INSERT INTO "productos" ("nombre", "precio", "nota") VALUES ($1, $2, $3)')
  end subroutine test_changes_sql

  subroutine test_against_database()
    type(changes_t) :: changes, raise
    type(query_t) :: q
    type(result_t) :: result
    type(error_t), allocatable :: error
    integer :: affected, pan_id

    call db_execute('create temp table productos (id serial primary key, nombre text not null, '// &
                    'precio float8 not null, activo bool not null default true, nota text)', error=error)
    if (allocated(error)) error stop 'crear tabla'

    call changes%set(p%nombre, 'Pan')
    call changes%set(p%precio, 990.0_real64)
    call db_insert(p, changes, error, returning=p%id, result=result)
    call check('insert devuelve el id', .not. allocated(error) .and. result%rows() == 1)
    pan_id = result%as_int(1, 'id')
    call changes%reset()
    call changes%set(p%nombre, "Queso' ); drop table productos; --")
    call changes%set(p%precio, 5000.0_real64)
    call db_insert(p, changes, error)
    call check('insert sin returning', .not. allocated(error))

    call q%from(p)
    call q%select(p%id, p%nombre)
    call q%where(p%precio > 1000.0_real64)
    call db_fetch(q, result, error)
    call check('fetch filtra', .not. allocated(error) .and. result%rows() == 1)
    if (result%rows() == 1) call check_text('el valor hostil se guardo literal', result%as_text(1, 'nombre'), &
                                            "Queso' ); drop table productos; --")

    call raise%set(p%precio, 1200.0_real64)
    call db_update(p, raise, p%id == pan_id, error, affected)
    call check('update afecta una fila', .not. allocated(error) .and. affected == 1)
    call db_fetch(q, result, error)
    call check('el update se ve', result%rows() == 2)

    call db_delete(p, p%precio >= 1200.0_real64 .and. p%id == pan_id, error, affected)
    call check('delete con condicion', .not. allocated(error) .and. affected == 1)
    call db_fetch(q, result, error)
    call check('el delete se ve', result%rows() == 1)
  end subroutine test_against_database

end program test_query
