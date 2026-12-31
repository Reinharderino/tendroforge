!> Fuzz del transpilador: los ejemplos válidos del glosario, mutados, no pueden romper a `forge`.
!>
!> Tres propiedades: (1) cada ejemplo válido se traduce sin error, (2) una entrada mutada se traduce o se rechaza con
!> un mensaje "archivo:línea: ..." y nunca interrumpe el proceso, (3) la traducción es determinista (la misma entrada
!> da el mismo resultado), que es lo que `forge build --check` necesita.
!>
!> Corta y fija por defecto; FUZZ_ITERATIONS y FUZZ_SEED la cambian. `fuzz_support.f90` es copia de la de test/ (fpm no
!> comparte módulos de prueba entre paquetes); scripts/check.sh comprueba que sigan iguales.
program test_fuzz
  use, intrinsic :: iso_fortran_env, only: int64
  use forge_schema, only: parse_schema, schema_t
  use forge_text, only: NL, next_line
  use forge_transpile, only: transpile_text
  use fuzz_support, only: escape, iterations_from_env, mutate, rng_t, seed_from_env
  implicit none

  character(len=*), parameter :: NAME = 'ejemplo.f90f'
  character(len=*), parameter :: ALPHABET = '()%=>,''":&;_ 0123456789'//NL
  integer, parameter :: MAX_REPORTED = 8
  integer :: passed = 0, failed = 0, reported = 0
  integer(int64) :: seed

  seed = seed_from_env()
  call run()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine run()
    character(len=:), allocatable :: glossary, snapshot, error, output, again, error_again, mutated
    character(len=:), allocatable :: corpus
    integer, allocatable :: starts(:), ends(:)
    type(schema_t) :: schema
    type(rng_t) :: rng
    integer :: count, i, pick, iterations

    call read_file('../../docs/GLOSARIO.md', glossary)
    call read_file('../../examples/hola/schema.snapshot', snapshot)
    call parse_schema(snapshot, schema, error)
    call record('snapshot del ejemplo', len(error) == 0, 0, snapshot)
    if (len(error) > 0) return
    call collect_examples(glossary, corpus, starts, ends, count)
    call record('hay ejemplos en el glosario', count > 20, 0, 'ejemplos')
    iterations = iterations_from_env(300)
    write (*, '(a,i0,a,i0,a,i0,a)') 'fuzz forge: semilla ', seed, ', ', iterations, ' vueltas, ', count, ' ejemplos'

    do i = 1, count
      call transpile_text(NAME, corpus(starts(i):ends(i)), output, error, schema=schema)
      call record('el ejemplo válido se traduce', len(error) == 0, i, corpus(starts(i):ends(i))//NL//error)
    end do

    call rng%seed(seed + 11)
    do i = 1, iterations
      pick = 1 + rng%below(count)
      mutated = mutate(rng, corpus(starts(pick):ends(pick)), ALPHABET)
      call transpile_text(NAME, mutated, output, error, schema=schema)
      call record('un rechazo señala archivo y línea', len(error) == 0 .or. index(error, NAME//':') == 1, i, mutated//NL//error)
      call transpile_text(NAME, mutated, again, error_again, schema=schema)
      call record('la traducción es determinista', output == again .and. error == error_again, i, mutated)
    end do
  end subroutine run

  !> Los bloques ```f90f del glosario que deben traducirse (los marcados `error` no).
  subroutine collect_examples(text, corpus, starts, ends, count)
    character(len=*), intent(in) :: text
    character(len=:), allocatable, intent(out) :: corpus
    integer, allocatable, intent(out) :: starts(:), ends(:)
    integer, intent(out) :: count
    character(len=:), allocatable :: line
    integer :: position
    logical :: inside

    allocate (starts(400), ends(400))
    corpus = ''
    count = 0
    inside = .false.
    position = 1
    do while (position <= len(text))
      call next_line(text, position, line)
      if (inside) then
        if (line == '```') then
          inside = .false.
          ends(count) = len(corpus)
        else
          corpus = corpus//line//NL
        end if
      else if (line == '```f90f') then
        inside = .true.
        count = count + 1
        starts(count) = len(corpus) + 1
      end if
    end do
  end subroutine collect_examples

  subroutine record(name, ok, iteration, input)
    character(len=*), intent(in) :: name, input
    logical, intent(in) :: ok
    integer, intent(in) :: iteration
    character(len=24) :: where

    if (ok) then
      passed = passed + 1
      return
    end if
    failed = failed + 1
    if (reported >= MAX_REPORTED) return
    reported = reported + 1
    write (where, '(a,i0,a,i0)') 'FUZZ_SEED=', seed, ' vuelta ', iteration
    write (*, '(a)') 'FALLA  forge: '//name//' ('//trim(where)//') entrada: '//escape(input)
  end subroutine record

  subroutine read_file(path, text)
    character(len=*), intent(in) :: path
    character(len=:), allocatable, intent(out) :: text
    integer :: unit, bytes, status
    open (newunit=unit, file=path, access='stream', form='unformatted', action='read', status='old', iostat=status)
    if (status /= 0) error stop 'test_fuzz: corre desde tools/forge'
    inquire (unit=unit, size=bytes)
    allocate (character(len=bytes) :: text)
    read (unit) text
    close (unit)
  end subroutine read_file

end program test_fuzz
