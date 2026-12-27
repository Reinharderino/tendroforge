!> forge: CLI de TendroForge.
!>
!>     forge transpile [--check] [rutas...]
!>
!> Convierte cada .f90f en el .f90 de al lado. Con --check no escribe nada y termina con error si
!> algún .f90 falta o quedó desfasado: así lo usa la CI. Sin rutas, busca desde el directorio actual.
program forge
  use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_f_pointer, c_null_char, c_ptr, c_size_t
  use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
  use forge_transpile, only: transpile_text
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
  if (command /= 'transpile') call usage()

  check = .false.
  any_root = .false.
  failed = .false.
  do i = 2, command_argument_count()
    argument = argument_text(i)
    if (argument == '--check') check = .true.
  end do
  do i = 2, command_argument_count()
    argument = argument_text(i)
    if (argument == '--check') cycle
    any_root = .true.
    call process_root(argument)
  end do
  if (.not. any_root) call process_root('.')
  if (failed) stop 1, quiet=.true.

contains

  subroutine usage()
    write (error_unit, '(a)') 'uso: forge transpile [--check] [rutas...]'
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
    character(len=:), allocatable :: input, output, error, target, current
    logical :: exists

    target = source(:len(source) - 1)  ! .f90f -> .f90
    call read_file(source, input, exists)
    call transpile_text(source, input, output, error, header_name=base_name(source))
    if (len(error) > 0) then
      write (error_unit, '(a)') error
      failed = .true.
      return
    end if
    call read_file(target, current, exists)
    if (exists) then
      if (len(current) == len(output)) then
        if (current == output) return
      end if
    end if
    if (check) then
      write (error_unit, '(a)') 'desfasado: '//target//' (corre forge transpile)'
      failed = .true.
    else
      call write_file(target, output)
      write (output_unit, '(a)') 'generado: '//target
    end if
  end subroutine process_file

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
