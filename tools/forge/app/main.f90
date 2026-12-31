!> forge: CLI de TendroForge.
!>
!>     forge schema [--check] [app]        migraciones de app/migrations -> app/schema.snapshot
!>     forge build  [--check] [rutas...]   cada .f90f -> el .f90 de al lado
!>     forge new app <nombre> [--path ruta]   una app mínima que compila, corre y tiene su prueba
!>     forge dev [app]                     traduce, compila y corre la app, y repite al cambiar un archivo
!>
!> Con --check no escriben nada y terminan con error si lo generado falta o quedó desfasado: así los usa
!> la CI. Sin rutas, trabajan en el directorio actual. `forge transpile` es el nombre anterior de `build`
!> y sigue funcionando.
program forge
  use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_f_pointer, c_int, c_null_char, c_ptr, c_size_t
  use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
  use forge_dev, only: package_name, run_dev
  use forge_new, only: new_app
  use forge_schema, only: SNAPSHOT_NAME, number_snapshot, parse_schema, schema_t
  use forge_schema_export, only: export_schema
  use forge_transpile, only: transpile_text
  use forge_types, only: project_t
  use tendroforge_error, only: error_t
  implicit none

  interface
    type(c_ptr) function forge_find_sources(root, plain) bind(C)
      import :: c_char, c_int, c_ptr
      character(kind=c_char), intent(in) :: root(*)
      integer(c_int), value :: plain
    end function forge_find_sources
    subroutine forge_free(memory) bind(C)
      import :: c_ptr
      type(c_ptr), value :: memory
    end subroutine forge_free
    integer(c_size_t) function strlen(text) bind(C)
      import :: c_ptr, c_size_t
      type(c_ptr), value :: text
    end function strlen
  end interface

  character(len=:), allocatable :: command, argument
  character(len=:), allocatable :: dev_root
  type(project_t) :: project
  logical :: check, failed
  integer :: i

  if (command_argument_count() < 1) call usage()
  command = argument_text(1)
  if (command == 'new') call create_app()
  if (command == 'dev') call develop()
  if (command /= 'build' .and. command /= 'transpile' .and. command /= 'schema') call usage()

  check = .false.
  failed = .false.
  do i = 2, command_argument_count()
    argument = argument_text(i)
    if (argument == '--check') then
      check = .true.
    else if (index(argument, '-') == 1) then
      call usage()
    end if
  end do
  ! Un tipo sellado o una interfaz pueden estar en cualquier archivo: antes de traducir se leen todos.
  if (command /= 'schema') call process_arguments(scan_root)
  call process_arguments(process_argument)
  if (failed) stop 1, quiet=.true.

contains

  subroutine usage()
    write (error_unit, '(a)') 'uso: forge schema [--check] [app]'
    write (error_unit, '(a)') '     forge build  [--check] [rutas...]'
    write (error_unit, '(a)') '     forge new app <nombre> [--path <ruta a tendroforge>]'
    write (error_unit, '(a)') '     forge dev [app]'
    stop 2, quiet=.true.
  end subroutine usage

  !> `forge dev [app]`: traduce, compila y corre la app, y repite al cambiar un archivo. Termina con Ctrl-C.
  subroutine develop()
    dev_root = '.'
    if (command_argument_count() >= 2) dev_root = argument_text(2)
    call run_dev(dev_root, translate_all)
    stop 0, quiet=.true.
  end subroutine develop

  !> Lo que hace `forge build` sobre la app, pero sin terminar el programa si algo falla.
  subroutine translate_all(ok)
    logical, intent(out) :: ok
    failed = .false.
    check = .false.
    project = project_t()   ! lo que `scan` anotó en la vuelta anterior ya no vale
    call scan_root(dev_root)
    call process_root(dev_root)
    ok = .not. failed
  end subroutine translate_all

  !> `forge new app nombre [--path ruta]`: crea `./nombre` y termina.
  subroutine create_app()
    character(len=:), allocatable :: framework, problem

    framework = ''
    if (command_argument_count() < 3) call usage()
    if (argument_text(2) /= 'app') call usage()
    if (command_argument_count() == 5 .and. argument_text(4) == '--path') then
      framework = argument_text(5)
    else if (command_argument_count() /= 3) then
      call usage()
    end if
    call new_app(argument_text(3), framework, problem)
    if (len(problem) > 0) then
      write (error_unit, '(a)') 'forge: '//problem
      stop 1, quiet=.true.
    end if
    write (output_unit, '(a)') 'creado: '//argument_text(3)//'/'
    write (output_unit, '(a)') '  cd '//argument_text(3)//' && forge build . && fpm test'
    stop 0, quiet=.true.
  end subroutine create_app

  function argument_text(position) result(text)
    integer, intent(in) :: position
    character(len=:), allocatable :: text
    integer :: length
    call get_command_argument(position, length=length)
    allocate (character(len=length) :: text)
    call get_command_argument(position, text)
  end function argument_text

  subroutine process_arguments(process)
    interface
      subroutine process(path)
        character(len=*), intent(in) :: path
      end subroutine process
    end interface
    character(len=:), allocatable :: path
    integer :: position
    logical :: any_root
    any_root = .false.
    do position = 2, command_argument_count()
      path = argument_text(position)
      if (path == '--check') cycle
      any_root = .true.
      call process(path)
    end do
    if (.not. any_root) call process('.')
  end subroutine process_arguments

  subroutine process_argument(path)
    character(len=*), intent(in) :: path
    if (command == 'schema') then
      call process_schema(path)
    else
      call process_root(path)
    end if
  end subroutine process_argument

  subroutine process_schema(directory)
    character(len=*), intent(in) :: directory
    character(len=:), allocatable :: snapshot, previous
    type(error_t), allocatable :: problem
    logical :: exists

    ! Sin esto, una ruta equivocada produciría un snapshot vacío que parece correcto.
    inquire (file=directory//'/migrations/.', exist=exists)
    if (.not. exists) then
      write (error_unit, '(a)') 'no existe '//directory//'/migrations'
      failed = .true.
      return
    end if
    call export_schema(directory//'/migrations', snapshot, problem)
    if (allocated(problem)) then
      write (error_unit, '(a)') problem%code//': '//problem%message
      failed = .true.
      return
    end if
    ! Los números de campo del .proto se conservan de una corrida a otra: no dependen de la posición de la columna.
    call read_file(directory//'/'//SNAPSHOT_NAME, previous, exists)
    if (.not. exists) previous = ''
    call store(directory//'/'//SNAPSHOT_NAME, number_snapshot(snapshot, previous), 'schema')
  end subroutine process_schema

  !> Busca schema.snapshot en el directorio de `source` y sube hasta el primero de la ruta.
  subroutine find_snapshot(source, schema, found, problem)
    character(len=*), intent(in) :: source
    type(schema_t), intent(out) :: schema
    logical, intent(out) :: found
    character(len=:), allocatable, intent(out) :: problem
    character(len=:), allocatable :: directory, text
    integer :: slash

    problem = ''
    directory = source
    do
      slash = index(directory, '/', back=.true.)
      if (slash == 0) then
        directory = '.'
      else
        directory = directory(:slash - 1)
      end if
      call read_file(directory//'/'//SNAPSHOT_NAME, text, found)
      if (found) then
        call parse_schema(text, schema, problem)
        if (len(problem) > 0) problem = directory//'/'//problem
        return
      end if
      if (slash == 0) return
    end do
  end subroutine find_snapshot

  subroutine process_root(root)
    character(len=*), intent(in) :: root
    call each_source(root, 0_c_int, process_file)
    call each_source(root, 1_c_int, check_plain_file)
  end subroutine process_root

  subroutine scan_root(root)
    character(len=*), intent(in) :: root
    call each_source(root, 1_c_int, scan_file)
  end subroutine scan_root

  !> Llama a `process` con cada .f90f bajo `root`; con `plain`, también con cada .f90.
  subroutine each_source(root, plain, process)
    character(len=*), intent(in) :: root
    integer(c_int), intent(in) :: plain
    interface
      subroutine process(source)
        character(len=*), intent(in) :: source
      end subroutine process
    end interface
    character(len=:), allocatable :: paths
    type(c_ptr) :: found
    character(kind=c_char), pointer :: characters(:)
    integer :: start, finish, length, i

    found = forge_find_sources(root//c_null_char, plain)
    if (.not. c_associated(found)) error stop 'forge: sin memoria'
    length = int(strlen(found))
    allocate (character(len=length) :: paths)
    if (length > 0) then
      call c_f_pointer(found, characters, [length])
      do i = 1, length
        paths(i:i) = characters(i)
      end do
    end if
    call forge_free(found)

    start = 1
    do while (start <= len(paths))
      finish = start + index(paths(start:), achar(10)) - 2
      call process(paths(start:finish))
      start = finish + 2
    end do
  end subroutine each_source

  !> Un .f90 generado no cuenta: vale su .f90f.
  logical function is_generated(source)
    character(len=*), intent(in) :: source
    inquire (file=source//'f', exist=is_generated)
  end function is_generated

  subroutine scan_file(source)
    character(len=*), intent(in) :: source
    character(len=:), allocatable :: text
    logical :: exists
    if (is_generated(source)) return
    call read_file(source, text, exists)
    call project%scan(source, text)
  end subroutine scan_file

  !> Un .f90 corriente no se traduce, pero tampoco puede extender un tipo sellado de otro módulo.
  subroutine check_plain_file(source)
    character(len=*), intent(in) :: source
    character(len=:), allocatable :: error
    if (source(len(source):) == 'f') return
    if (is_generated(source)) return
    call project%check(source, error)
    if (len(error) == 0) return
    write (error_unit, '(a)') error
    failed = .true.
  end subroutine check_plain_file

  subroutine process_file(source)
    character(len=*), intent(in) :: source
    character(len=:), allocatable :: input, output, error, protos, package
    type(schema_t) :: schema
    logical :: exists
    integer :: start, finish, middle

    call read_file(source, input, exists)
    package = app_package(source)
    call find_snapshot(source, schema, exists, error)
    if (len(error) == 0) then
      if (exists) then
        call transpile_text(source, input, output, error, header_name=base_name(source), schema=schema, markers=.true., &
                            project=project, protos=protos, proto_package=package)
      else
        call transpile_text(source, input, output, error, header_name=base_name(source), markers=.true., project=project)
      end if
    end if
    if (len(error) > 0) then
      write (error_unit, '(a)') error
      failed = .true.
      return
    end if
    call store(source(:len(source) - 1), output, 'build')  ! .f90f -> .f90
    ! Un .proto por entity, junto al .f90f: "tabla" NUL "texto" NUL.
    if (.not. allocated(protos)) return
    start = 1
    do while (start <= len(protos))
      middle = start + index(protos(start:), achar(0)) - 1
      finish = middle + index(protos(middle + 1:), achar(0))
      call store(source(:index(source, '/', back=.true.))//protos(start:middle - 1)//'.proto', &
                 protos(middle + 1:finish - 1), 'build')
      start = finish + 1
    end do
  end subroutine process_file

  !> Escribe `target` si cambió; con --check, solo avisa.
  subroutine store(target, output, how)
    character(len=*), intent(in) :: target, output, how
    character(len=:), allocatable :: current
    logical :: exists

    call read_file(target, current, exists)
    if (exists) then
      if (len(current) == len(output)) then
        if (current == output) return
      end if
    end if
    if (check) then
      write (error_unit, '(a)') 'desfasado: '//target//' (corre forge '//how//')'
      failed = .true.
    else
      call write_file(target, output)
      write (output_unit, '(a)') 'generado: '//target
    end if
  end subroutine store

  !> El nombre del paquete proto de la app a la que pertenece `source`: el `name` del fpm.toml más cercano hacia arriba.
  function app_package(source) result(package)
    character(len=*), intent(in) :: source
    character(len=:), allocatable :: package, directory
    integer :: slash, i

    directory = source
    package = ''
    do
      slash = index(directory, '/', back=.true.)
      if (slash == 0) then
        directory = '.'
      else
        directory = directory(:slash - 1)
      end if
      package = package_name(directory)
      if (len(package) > 0 .or. slash == 0 .or. directory == '.' .or. directory == '..') exit
    end do
    if (len(package) == 0) package = 'app'
    do i = 1, len(package)
      if (package(i:i) == '-') package(i:i) = '_'
    end do
  end function app_package

  function base_name(path) result(name)
    character(len=*), intent(in) :: path
    character(len=:), allocatable :: name
    name = path(index(path, '/', back=.true.) + 1:)
  end function base_name

  subroutine read_file(path, text, exists)
    character(len=*), intent(in) :: path
    character(len=:), allocatable, intent(out) :: text
    logical, intent(out) :: exists
    integer :: unit, size_bytes, status

    text = ''
    inquire (file=path, exist=exists, size=size_bytes)
    if (.not. exists) return
    open (newunit=unit, file=path, access='stream', form='unformatted', action='read', status='old', iostat=status)
    if (status /= 0) error stop 'forge: no se pudo abrir '//path
    deallocate (text)
    allocate (character(len=max(size_bytes, 0)) :: text)
    if (size_bytes > 0) read (unit, iostat=status) text
    close (unit)
    if (status /= 0) error stop 'forge: no se pudo leer '//path
  end subroutine read_file

  subroutine write_file(path, text)
    character(len=*), intent(in) :: path, text
    integer :: unit, status
    open (newunit=unit, file=path, access='stream', form='unformatted', action='write', status='replace', &
          iostat=status)
    if (status /= 0) error stop 'forge: no se pudo escribir '//path
    write (unit) text
    close (unit)
  end subroutine write_file

end program forge
