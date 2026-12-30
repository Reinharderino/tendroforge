!> forge: CLI de TendroForge.
!>
!>     forge schema [--check] [app]        migraciones de app/migrations -> app/schema.snapshot
!>     forge build  [--check] [rutas...]   cada .f90f -> el .f90 de al lado
!>
!> Con --check no escriben nada y terminan con error si lo generado falta o quedó desfasado: así los usa
!> la CI. Sin rutas, trabajan en el directorio actual. `forge transpile` es el nombre anterior de `build`
!> y sigue funcionando.
program forge
  use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_f_pointer, c_null_char, c_ptr, c_size_t
  use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
  use forge_schema, only: SNAPSHOT_NAME, parse_schema, schema_t
  use forge_schema_export, only: export_schema
  use forge_transpile, only: transpile_text
  use tendroforge_error, only: error_t
  implicit none

  interface
    type(c_ptr) function forge_find_sources(root) bind(C)
      import :: c_char, c_ptr
      character(kind=c_char), intent(in) :: root(*)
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
  logical :: check, any_root, failed
  integer :: i

  if (command_argument_count() < 1) call usage()
  command = argument_text(1)
  if (command /= 'build' .and. command /= 'transpile' .and. command /= 'schema') call usage()

  check = .false.
  any_root = .false.
  failed = .false.
  do i = 2, command_argument_count()
    argument = argument_text(i)
    if (argument == '--check') then
      check = .true.
    else if (index(argument, '-') == 1) then
      call usage()
    end if
  end do
  do i = 2, command_argument_count()
    argument = argument_text(i)
    if (argument == '--check') cycle
    any_root = .true.
    call process_argument(argument)
  end do
  if (.not. any_root) call process_argument('.')
  if (failed) stop 1, quiet=.true.

contains

  subroutine usage()
    write (error_unit, '(a)') 'uso: forge schema [--check] [app]'
    write (error_unit, '(a)') '     forge build  [--check] [rutas...]'
    stop 2, quiet=.true.
  end subroutine usage

  function argument_text(position) result(text)
    integer, intent(in) :: position
    character(len=:), allocatable :: text
    integer :: length
    call get_command_argument(position, length=length)
    allocate (character(len=length) :: text)
    call get_command_argument(position, text)
  end function argument_text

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
    character(len=:), allocatable :: snapshot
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
    call store(directory//'/'//SNAPSHOT_NAME, snapshot, 'schema')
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
    character(len=:), allocatable :: paths
    type(c_ptr) :: found
    character(kind=c_char), pointer :: characters(:)
    integer :: start, finish, length, i

    found = forge_find_sources(root//c_null_char)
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
      call process_file(paths(start:finish))
      start = finish + 2
    end do
  end subroutine process_root

  subroutine process_file(source)
    character(len=*), intent(in) :: source
    character(len=:), allocatable :: input, output, error
    type(schema_t) :: schema
    logical :: exists

    call read_file(source, input, exists)
    call find_snapshot(source, schema, exists, error)
    if (len(error) == 0) then
      if (exists) then
        call transpile_text(source, input, output, error, header_name=base_name(source), schema=schema, markers=.true.)
      else
        call transpile_text(source, input, output, error, header_name=base_name(source), markers=.true.)
      end if
    end if
    if (len(error) > 0) then
      write (error_unit, '(a)') error
      failed = .true.
      return
    end if
    call store(source(:len(source) - 1), output, 'build')  ! .f90f -> .f90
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
