!> Migraciones: archivos `NNNN_nombre.sql` de un directorio, aplicados en orden de versión.
!>
!> Las corre el maestro al arrancar, antes del fork, y cierra la conexión al terminar para que ningún
!> worker la herede. Un advisory lock evita que dos réplicas migren a la vez: la segunda espera y luego
!> no encuentra nada pendiente. Cada migración va en su transacción junto con su registro en
!> `tendroforge_migrations`; si falla, no queda nada a medias. Sentencias que PostgreSQL no admite
!> dentro de una transacción (CREATE INDEX CONCURRENTLY) no pueden ir en una migración.
!>
!> El arranque se detiene si una migración aplicada cambió o desapareció, si hay una pendiente con
!> versión menor que otra ya aplicada, o si dos archivos comparten versión: arrancar con un esquema
!> distinto del que el código espera es peor que no arrancar.
submodule(tendroforge_database) tendroforge_migrations
  use tendroforge_schema, only: framework_migration, framework_migration_count
  implicit none

  !> Clave del advisory lock: cualquier número fijo sirve mientras nadie más lo use.
  character(len=*), parameter :: LOCK_KEY = '7365827301'
  character(len=*), parameter :: NAME_CHARACTERS = 'abcdefghijklmnopqrstuvwxyz0123456789_'
  character(len=*), parameter :: FRAMEWORK_TABLE = 'tendroforge_framework_migrations'
  character(len=*), parameter :: APP_TABLE = 'tendroforge_migrations'

  type :: migration_t
    integer(int64) :: version = 0
    character(len=:), allocatable :: name, script
  end type migration_t

  interface
    type(c_ptr) function tendroforge_list_sql(directory) bind(C)
      import :: c_char, c_ptr
      character(kind=c_char), intent(in) :: directory(*)
    end function tendroforge_list_sql
    subroutine c_free(memory) bind(C, name='free')
      import :: c_ptr
      type(c_ptr), value :: memory
    end subroutine c_free
  end interface

contains

  module subroutine run_migrations(directory, error)
    character(len=*), intent(in) :: directory
    type(error_t), allocatable, intent(out) :: error
    type(migration_t), allocatable :: files(:), builtin(:)
    type(error_t), allocatable :: ignored

    allocate (files(0))  ! sin esto gfortran avisa (en falso) que el descriptor puede no estar inicializado
    call list_migrations(directory, files, error)
    if (allocated(error)) return
    call framework_migrations(builtin)

    ! db_execute conecta si hace falta. Una migración puede tardar más que una consulta de la app
    ! (crear un índice, por ejemplo): sin límite de tiempo mientras dure.
    ! Desde aquí solo se usa la API pública del módulo y las funciones de libpq: gfortran da enlace
    ! interno a los procedimientos privados del módulo, y un submódulo no puede llamarlos.
    call db_execute('SET statement_timeout = 0', error=error)
    if (allocated(error)) return
    call db_execute('SELECT pg_advisory_lock('//LOCK_KEY//')', error=error)
    ! Primero el esquema del framework: las tablas de la app pueden referenciar tf_users.
    if (.not. allocated(error)) call apply_pending('el framework', FRAMEWORK_TABLE, builtin, error)
    if (.not. allocated(error)) call apply_pending(directory, APP_TABLE, files, error)
    call db_execute('SELECT pg_advisory_unlock('//LOCK_KEY//')', error=ignored)
    call disconnect()
  end subroutine run_migrations

  subroutine framework_migrations(builtin)
    type(migration_t), allocatable, intent(out) :: builtin(:)
    integer :: i

    allocate (builtin(framework_migration_count()))
    do i = 1, size(builtin)
      call framework_migration(i, builtin(i)%version, builtin(i)%name, builtin(i)%script)
    end do
  end subroutine framework_migrations

  !> Cierra la conexión del maestro; los workers abren la suya en la primera consulta.
  subroutine disconnect()
    if (.not. c_associated(connection)) return
    call pq_finish(connection)
    connection = c_null_ptr
  end subroutine disconnect

  subroutine apply_pending(source, table, files, error)
    character(len=*), intent(in) :: source, table
    type(migration_t), intent(in) :: files(:)
    type(error_t), allocatable, intent(out) :: error
    type(result_t) :: applied
    character(len=:), allocatable :: checksum
    integer(int64) :: newest
    integer :: i, row
    logical :: found

    call db_execute('CREATE TABLE IF NOT EXISTS '//table//' (version bigint PRIMARY KEY, '// &
                    'name text NOT NULL, checksum text NOT NULL, applied_at timestamptz NOT NULL DEFAULT now())', &
                    error=error)
    if (allocated(error)) return
    call db_query('SELECT version, name, checksum FROM '//table//' ORDER BY version', result=applied, &
                  error=error)
    if (allocated(error)) return

    newest = 0
    do row = 1, applied%rows()
      newest = max(newest, applied%as_int64(row, 'version'))
      found = .false.
      do i = 1, size(files)
        if (files(i)%version == applied%as_int64(row, 'version')) found = .true.
      end do
      if (.not. found) then
        call fail(error, 'migrations.missing', 'Falta el archivo de la migración aplicada '// &
                  applied%as_text(row, 'name')//' en '//source)
        return
      end if
    end do

    do i = 1, size(files)
      call checksum_of(files(i)%script, checksum, error)
      if (allocated(error)) return
      row = applied_row(applied, files(i)%version)
      if (row > 0) then
        if (applied%as_text(row, 'checksum') /= checksum) then
          call fail(error, 'migrations.modified', 'La migración '//files(i)%name//' cambió después de '// &
                    'aplicarse. No se edita una migración aplicada: crea otra que corrija la anterior')
          return
        end if
        cycle
      end if
      if (files(i)%version < newest) then
        call fail(error, 'migrations.out_of_order', 'La migración '//files(i)%name//' está pendiente pero '// &
                  'ya hay aplicadas con versiones mayores. Dale un número mayor que la última')
        return
      end if
      call apply(table, files(i), checksum, error)
      if (allocated(error)) return
    end do
  end subroutine apply_pending

  integer function applied_row(applied, version)
    type(result_t), intent(in) :: applied
    integer(int64), intent(in) :: version
    integer :: row
    applied_row = 0
    do row = 1, applied%rows()
      if (applied%as_int64(row, 'version') == version) then
        applied_row = row
        return
      end if
    end do
  end function applied_row

  subroutine apply(table, file, checksum, error)
    character(len=*), intent(in) :: table
    type(migration_t), intent(in) :: file
    character(len=*), intent(in) :: checksum
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: record
    type(c_ptr) :: answer

    call db_begin(error)
    if (allocated(error)) return
    answer = pq_exec(connection, file%script//c_null_char)
    if (.not. c_associated(answer)) then
      call fail(error, 'migrations.failed', 'La migración '//file%name//' no se pudo enviar: '// &
                error_line(from_c_string(pq_error_message(connection))))
    else if (tendroforge_pg_succeeded(answer) == 0) then
      call fail(error, 'migrations.failed', 'La migración '//file%name//' falló: '// &
                error_line(from_c_string(pq_result_error_message(answer))))
    end if
    if (c_associated(answer)) call pq_clear(answer)
    if (allocated(error)) then
      call db_rollback()
      return
    end if

    call record%add(file%version)
    call record%add(file%name)
    call record%add(checksum)
    call db_execute('INSERT INTO '//table//' (version, name, checksum) VALUES ($1, $2, $3)', &
                    record, error)
    if (.not. allocated(error)) call db_commit(error)
    if (allocated(error)) then
      call db_rollback()
      return
    end if
    call log_info('applied migration '//file%name)
  end subroutine apply

  !> Copia de `first_line` del módulo, por el mismo problema de enlace.
  function error_line(text) result(line)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: line
    if (index(text, achar(10)) > 0) then
      line = text(:index(text, achar(10)) - 1)
    else
      line = trim(text)
    end if
  end function error_line

  !> SHA-256 calculado por el propio PostgreSQL: no hace falta código criptográfico aquí.
  subroutine checksum_of(script, checksum, error)
    character(len=*), intent(in) :: script
    character(len=:), allocatable, intent(out) :: checksum
    type(error_t), allocatable, intent(out) :: error
    type(sql_params_t) :: params
    type(result_t) :: result

    checksum = ''
    call params%add(script)
    call db_query("SELECT encode(sha256(convert_to($1, 'UTF8')), 'hex') AS checksum", params, result, error)
    if (.not. allocated(error)) checksum = result%as_text(1, 'checksum')
  end subroutine checksum_of

  subroutine read_script(path, script, error)
    character(len=*), intent(in) :: path
    character(len=:), allocatable, intent(out) :: script
    type(error_t), allocatable, intent(out) :: error
    integer :: unit, size_bytes, status

    script = ''
    inquire (file=path, size=size_bytes)
    open (newunit=unit, file=path, access='stream', form='unformatted', action='read', status='old', iostat=status)
    if (status /= 0 .or. size_bytes < 0) then
      call fail(error, 'migrations.unreadable', 'No se pudo leer '//path)
      return
    end if
    deallocate (script)
    allocate (character(len=size_bytes) :: script)
    if (size_bytes > 0) read (unit, iostat=status) script
    close (unit)
    if (status /= 0) call fail(error, 'migrations.unreadable', 'No se pudo leer '//path)
    if (index(script, char(0)) > 0) call fail(error, 'migrations.unreadable', path//' contiene un byte nulo')
  end subroutine read_script

  !> Lee los nombres, valida su forma y los ordena por versión. Sin directorio, no hay migraciones.
  subroutine list_migrations(directory, files, error)
    character(len=*), intent(in) :: directory
    type(migration_t), allocatable, intent(out) :: files(:)
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: names, name
    type(c_ptr) :: listing
    integer :: start, finish, i

    allocate (files(0))
    listing = tendroforge_list_sql(directory//c_null_char)
    if (.not. c_associated(listing)) then
      call fail(error, 'migrations.unreadable', 'No se pudo leer el directorio de migraciones '//directory)
      return
    end if
    names = from_c_string(listing)
    call c_free(listing)

    start = 1
    do while (start <= len(names))
      finish = start + index(names(start:), achar(10)) - 2
      name = names(start:finish)
      start = finish + 2
      call add_migration(files, name, error)
      if (allocated(error)) return
    end do
    call sort_by_version(files)
    do i = 1, size(files)
      call read_script(directory//'/'//files(i)%name, files(i)%script, error)
      if (allocated(error)) return
    end do
    do i = 2, size(files)
      if (files(i)%version == files(i - 1)%version) then
        call fail(error, 'migrations.duplicate', files(i - 1)%name//' y '//files(i)%name//' tienen la misma versión')
        return
      end if
    end do
  end subroutine list_migrations

  !> `NNNN_nombre.sql`: número de versión, guion bajo y minúsculas, dígitos o guiones bajos.
  subroutine add_migration(files, name, error)
    type(migration_t), allocatable, intent(inout) :: files(:)
    character(len=*), intent(in) :: name
    type(error_t), allocatable, intent(out) :: error
    type(migration_t), allocatable :: grown(:)
    integer :: separator, status, i
    integer(int64) :: version

    separator = index(name, '_')
    status = 1
    if (separator > 1 .and. separator < len(name) - 4) then
      if (verify(name(:separator - 1), '0123456789') == 0 .and. separator - 1 <= 18 .and. &
          verify(name(separator + 1:len(name) - 4), NAME_CHARACTERS) == 0) then
        read (name(:separator - 1), *, iostat=status) version
      end if
    end if
    if (status /= 0) then
      call fail(error, 'migrations.invalid_name', 'El archivo de migración '//name//' debe llamarse como '// &
                '0001_crear_productos.sql')
      return
    end if
    ! Crecer sin `[files, nuevo]`: gfortran pierde memoria con ese constructor (ver tendroforge_database).
    allocate (grown(size(files) + 1))
    do i = 1, size(files)
      grown(i)%version = files(i)%version
      call move_alloc(files(i)%name, grown(i)%name)
    end do
    grown(size(grown))%version = version
    grown(size(grown))%name = name
    call move_alloc(grown, files)
  end subroutine add_migration

  subroutine sort_by_version(files)
    type(migration_t), intent(inout) :: files(:)
    character(len=:), allocatable :: name
    integer(int64) :: version
    integer :: i, j

    do i = 2, size(files)
      version = files(i)%version
      call move_alloc(files(i)%name, name)
      j = i - 1
      do while (j >= 1)
        if (files(j)%version <= version) exit
        files(j + 1)%version = files(j)%version
        call move_alloc(files(j)%name, files(j + 1)%name)
        j = j - 1
      end do
      files(j + 1)%version = version
      call move_alloc(name, files(j + 1)%name)
    end do
  end subroutine sort_by_version

end submodule tendroforge_migrations
