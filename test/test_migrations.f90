!> Migraciones contra PostgreSQL (DATABASE_URL), aisladas en su propio esquema vía search_path.
program test_migrations
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
  use checks, only: check, finish
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_execute, db_query, result_t, run_migrations, use_database
  use tendroforge_error, only: error_t
  implicit none

  interface
    integer(c_int) function mkdir(path, mode) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: mode
    end function mkdir
  end interface

  character(len=*), parameter :: SCHEMA = 'tf_migraciones_test'
  type(app_t) :: app
  type(config_t) :: config
  type(error_t), allocatable :: error
  character(len=:), allocatable :: directory
  character(len=12) :: pid

  call load_config(config, error)
  if (allocated(error)) error stop 'config'
  if (len(config%database_url) == 0) error stop 'test_migrations necesita DATABASE_URL'
  if (index(config%database_url, '?') > 0) then
    config%database_url = config%database_url//'&options=-csearch_path%3D'//SCHEMA
  else
    config%database_url = config%database_url//'?options=-csearch_path%3D'//SCHEMA
  end if
  config%database_migrate = .false.
  call use_database(app, config, error)
  if (allocated(error)) error stop 'use_database'
  call db_execute('drop schema if exists '//SCHEMA//' cascade', error=error)
  call db_execute('create schema '//SCHEMA, error=error)
  if (allocated(error)) error stop 'crear esquema'

  write (pid, '(i0)') getpid()
  directory = '/tmp/tf-migraciones-'//trim(pid)
  if (mkdir(directory//c_null_char, int(o'700', c_int)) /= 0) error stop 'mkdir'

  call test_apply()
  call test_rejections()
  call test_failed_migration_rolls_back()
  deallocate (directory)  ! gfortran no libera los allocatable del programa principal al terminar
  call finish()

contains

  subroutine put(name, text)
    character(len=*), intent(in) :: name, text
    integer :: unit
    open (newunit=unit, file=directory//'/'//name, access='stream', form='unformatted', status='replace')
    write (unit) text
    close (unit)
  end subroutine put

  subroutine remove(name)
    character(len=*), intent(in) :: name
    integer :: unit
    open (newunit=unit, file=directory//'/'//name, status='old')
    close (unit, status='delete')
  end subroutine remove

  integer function count_of(sql)
    character(len=*), intent(in) :: sql
    type(result_t) :: result
    type(error_t), allocatable :: error
    call db_query(sql, result=result, error=error)
    if (allocated(error)) then
      count_of = -1
    else
      count_of = result%as_int(1, 'n')
    end if
  end function count_of

  logical function failed_with(error, code)
    type(error_t), allocatable, intent(in) :: error
    character(len=*), intent(in) :: code
    failed_with = allocated(error)
    if (failed_with) failed_with = error%code == code
  end function failed_with

  subroutine test_apply()
    type(error_t), allocatable :: error

    call run_migrations(directory, error)
    call check('sin migraciones de la app, aplica las del framework', .not. allocated(error) .and. &
               count_of('select count(*) as n from tendroforge_framework_migrations') == 4)
    call check('crea el esquema del sistema base', count_of("select count(*) as n from information_schema.tables "// &
               "where table_schema = '"//SCHEMA//"' and table_name like 'tf\_%'") == 15)
    call check('la app aun no tiene migraciones', count_of('select count(*) as n from tendroforge_migrations') == 0)

    call put('0001_productos.sql', 'create table productos (id serial primary key, nombre text not null, '// &
             'creado_por bigint references tf_users);'// &
             achar(10)//'create index productos_nombre on productos (nombre);'//achar(10))
    call put('0002_precio.sql', '-- varias sentencias en un archivo'//achar(10)// &
             'alter table productos add column precio numeric not null default 0;'//achar(10)// &
             "insert into productos (nombre, precio) values ('Pan', 990);"//achar(10))
    call put('LEEME.txt', 'los archivos que no terminan en .sql se ignoran')
    call run_migrations(directory, error)
    call check('aplica las migraciones', .not. allocated(error))
    call check('registra cada una', count_of('select count(*) as n from tendroforge_migrations') == 2)
    call check('ejecuta varias sentencias por archivo', count_of('select count(*) as n from productos') == 1)

    call run_migrations(directory, error)
    call check('volver a correr no repite nada', .not. allocated(error) .and. &
               count_of('select count(*) as n from productos') == 1)

    call put('10_descuento.sql', 'alter table productos add column descuento int;')
    call run_migrations(directory, error)
    call check('ordena por numero, no por texto', .not. allocated(error) .and. &
               count_of("select count(*) as n from tendroforge_migrations where version = 10") == 1)
  end subroutine test_apply

  subroutine test_rejections()
    type(error_t), allocatable :: error

    call put('0002_precio.sql', 'alter table productos add column precio numeric;')
    call run_migrations(directory, error)
    call check('una migracion aplicada no se puede editar', failed_with(error, 'migrations.modified'))
    if (allocated(error)) call check('el error nombra el archivo', index(error%message, '0002_precio.sql') > 0)
    call put('0002_precio.sql', '-- varias sentencias en un archivo'//achar(10)// &
             'alter table productos add column precio numeric not null default 0;'//achar(10)// &
             "insert into productos (nombre, precio) values ('Pan', 990);"//achar(10))

    call put('0003_tarde.sql', 'select 1;')
    call run_migrations(directory, error)
    call check('pendiente anterior a una aplicada es fuera de orden', failed_with(error, 'migrations.out_of_order'))
    call remove('0003_tarde.sql')

    call put('0010_otra.sql', 'select 1;')
    call run_migrations(directory, error)
    call check('dos archivos con la misma version', failed_with(error, 'migrations.duplicate'))
    call remove('0010_otra.sql')

    call put('crear-tabla.sql', 'select 1;')
    call run_migrations(directory, error)
    call check('nombre sin numero de version', failed_with(error, 'migrations.invalid_name'))
    call remove('crear-tabla.sql')

    call remove('10_descuento.sql')
    call run_migrations(directory, error)
    call check('falta el archivo de una migracion aplicada', failed_with(error, 'migrations.missing'))
    call put('10_descuento.sql', 'alter table productos add column descuento int;')

    call run_migrations(directory, error)
    call check('tras corregir todo vuelve a arrancar', .not. allocated(error))
  end subroutine test_rejections

  subroutine test_failed_migration_rolls_back()
    type(error_t), allocatable :: error

    call put('0011_rota.sql', 'create table a_medias (id int);'//achar(10)//'esto no es sql;'//achar(10))
    call run_migrations(directory, error)
    call check('una migracion con error detiene el arranque', failed_with(error, 'migrations.failed'))
    if (allocated(error)) call check('nombra el archivo que fallo', index(error%message, '0011_rota.sql') > 0)
    call check('no deja nada a medias', count_of("select count(*) as n from information_schema.tables "// &
               "where table_schema = '"//SCHEMA//"' and table_name = 'a_medias'") == 0)
    call check('ni la registra', count_of('select count(*) as n from tendroforge_migrations where version = 11') == 0)
    call remove('0011_rota.sql')
  end subroutine test_failed_migration_rolls_back

end program test_migrations
