!> `forge schema`: aplica las migraciones y escribe lo que quedó como texto (schema.snapshot).
!>
!> Trabaja en un esquema de PostgreSQL propio y desechable, con el mismo motor que usa la app al
!> arrancar, y lo borra al terminar: las tablas que ya existan en esa base no se tocan. Solo una migración
!> que nombre otro esquema (`public.x`) podría salir de ahí; por eso conviene una base de desarrollo.
module forge_schema_export
  use forge_schema, only: SNAPSHOT_VERSION
  use forge_text, only: NL
  use tendroforge_app, only: app_t
  use tendroforge_config, only: config_t, load_config
  use tendroforge_database, only: db_disconnect, db_execute, db_query, result_t, use_database
  use tendroforge_error, only: error_t, fail
  implicit none
  private
  public :: export_schema

  character(len=*), parameter :: SCRATCH = 'tendroforge_schema_export'

  ! Las tablas del framework (tf_*) y los registros de migraciones no son de la app.
  character(len=*), parameter :: CATALOG_QUERY = &
    "SELECT c.relname AS table_name, a.attname AS column_name, "// &
    "replace(regexp_replace(regexp_replace(regexp_replace(regexp_replace(regexp_replace("// &
    "format_type(a.atttypid, a.atttypmod), "// &
    "'^timestamp(\(\d\))? with time zone$', 'timestamptz'), "// &
    "'^timestamp(\(\d\))? without time zone$', 'timestamp'), "// &
    "'^double precision$', 'double'), "// &
    "'^character varying', 'varchar'), '^character', 'char'), ' ', '_') AS type_name, "// &
    "a.attnotnull AS not_null, "// &
    "a.attidentity <> '' OR a.attgenerated <> '' OR "// &
    "coalesce(pg_get_expr(d.adbin, d.adrelid) LIKE 'nextval(%', false) AS is_generated, "// &
    "a.atthasdef AS has_default, "// &
    "EXISTS (SELECT 1 FROM pg_constraint k WHERE k.conrelid = c.oid AND k.contype = 'p' "// &
    "AND a.attnum = ANY (k.conkey)) AS is_key, "// &
    "coalesce((SELECT r.relname || '.' || ra.attname FROM pg_constraint k "// &
    "JOIN pg_class r ON r.oid = k.confrelid "// &
    "JOIN pg_attribute ra ON ra.attrelid = r.oid AND ra.attnum = k.confkey[1] "// &
    "WHERE k.conrelid = c.oid AND k.contype = 'f' AND k.conkey = ARRAY[a.attnum] "// &
    "ORDER BY k.conname LIMIT 1), '') AS reference "// &
    "FROM pg_class c JOIN pg_attribute a ON a.attrelid = c.oid "// &
    "LEFT JOIN pg_attrdef d ON d.adrelid = c.oid AND d.adnum = a.attnum "// &
    "WHERE c.relnamespace = to_regnamespace('"//SCRATCH//"') AND c.relkind IN ('r', 'p') "// &
    "AND NOT c.relispartition AND a.attnum > 0 AND NOT a.attisdropped "// &
    "AND c.relname NOT LIKE 'tf\_%' AND c.relname NOT LIKE 'tendroforge\_%' "// &
    "ORDER BY c.relname COLLATE ""C"", a.attnum"

contains

  !> `migrations_dir` manda sobre MIGRATIONS_DIR; la conexión sale de DATABASE_URL.
  subroutine export_schema(migrations_dir, snapshot, error)
    character(len=*), intent(in) :: migrations_dir
    character(len=:), allocatable, intent(out) :: snapshot
    type(error_t), allocatable, intent(out) :: error
    type(error_t), allocatable :: cleanup_error
    type(app_t) :: app
    type(config_t) :: config

    snapshot = ''
    call load_config(config, error)
    if (allocated(error)) return
    if (len(config%database_url) == 0) then
      call fail(error, 'forge.no_database', 'forge schema necesita DATABASE_URL, una base de desarrollo')
      return
    end if
    if (index(config%database_url, '?') > 0) then
      config%database_url = config%database_url//'&options=-csearch_path%3D'//SCRATCH
    else
      config%database_url = config%database_url//'?options=-csearch_path%3D'//SCRATCH
    end if

    config%database_migrate = .false.
    call use_database(app, config, error)
    if (.not. allocated(error)) call db_execute('CREATE SCHEMA '//SCRATCH, error=error)
    if (allocated(error)) then
      ! No se borra uno que ya estaba: puede ser de otro forge schema en marcha.
      error%message = error%message//'. Si quedó de una ejecución interrumpida: DROP SCHEMA '//SCRATCH//' CASCADE'
      return
    end if
    config%database_migrate = .true.
    config%migrations_dir = migrations_dir
    call use_database(app, config, error)
    if (.not. allocated(error)) call read_catalog(snapshot, error)
    call db_execute('DROP SCHEMA IF EXISTS '//SCRATCH//' CASCADE', error=cleanup_error)
    if (allocated(cleanup_error) .and. .not. allocated(error)) call move_alloc(cleanup_error, error)
    call db_disconnect()
  end subroutine export_schema

  subroutine read_catalog(snapshot, error)
    character(len=:), allocatable, intent(out) :: snapshot
    type(error_t), allocatable, intent(out) :: error
    type(result_t) :: result
    character(len=:), allocatable :: table, line
    integer :: i

    snapshot = '# GENERADO por forge schema desde migrations/. No editar: agrega una migración.'//NL// &
               SNAPSHOT_VERSION//NL
    call db_query(CATALOG_QUERY, result=result, error=error)
    if (allocated(error)) return
    table = ''
    do i = 1, result%rows()
      if (result%as_text(i, 'table_name') /= table) then
        table = result%as_text(i, 'table_name')
        snapshot = snapshot//NL//'table '//table//NL
      end if
      line = '  column '//result%as_text(i, 'column_name')//' '//result%as_text(i, 'type_name')
      if (result%as_logical(i, 'not_null')) line = line//' not_null'
      if (result%as_logical(i, 'is_generated')) then
        line = line//' generated'
      else if (result%as_logical(i, 'has_default')) then
        line = line//' default'
      end if
      if (result%as_logical(i, 'is_key')) line = line//' primary_key'
      if (len(result%as_text(i, 'reference')) > 0) line = line//' references('//result%as_text(i, 'reference')//')'
      snapshot = snapshot//line//NL
    end do
  end subroutine read_catalog

end module forge_schema_export
