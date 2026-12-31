!> docs/GLOSARIO.md es parte del lenguaje: cada palabra tiene su entrada con un ejemplo, no sobran
!> entradas, y cada bloque ```f90f se traduce (o falla, si es ```f90f error). Los de docs/wiki, también.
program test_glossary
  use forge_contract, only: CONTRACT_WORDS
  use forge_db, only: DB_WORDS
  use forge_entity, only: ENTITY_WORDS
  use forge_flow, only: FLOW_WORDS
  use forge_json_type, only: JSON_WORDS
  use forge_modules, only: MODULES_WORDS
  use forge_query, only: QUERY_METHODS
  use forge_schema, only: parse_schema, schema_t
  use forge_text, only: NL, next_line, number_text
  use forge_transpile, only: transpile_text
  implicit none

  integer :: passed = 0, failed = 0

  call run()
  write (*, '(i0,a,i0,a)') passed, ' correctas, ', failed, ' fallidas'
  if (failed > 0) error stop 1

contains

  subroutine run()
    character(len=*), parameter :: WORDS = ENTITY_WORDS//' '//QUERY_METHODS//' '//JSON_WORDS//' '//FLOW_WORDS//' '//DB_WORDS// &
                                          ' '//CONTRACT_WORDS//' '//MODULES_WORDS
    character(len=*), parameter :: WIKI = 'Home Primeros-pasos Handlers Base-de-datos CRUD-desde-una-tabla Contratos '// &
                                         'Usuarios-y-permisos'
    character(len=:), allocatable :: text, snapshot, error, word
    type(schema_t) :: schema
    integer :: start, finish

    call read_file('../../docs/GLOSARIO.md', text)
    call read_file('../../examples/hola/schema.snapshot', snapshot)
    call parse_schema(snapshot, schema, error)
    call record('snapshot del ejemplo', len(error) == 0, error)
    if (len(error) > 0) return

    start = 1
    do while (start <= len(WORDS))
      finish = start + index(WORDS(start:)//' ', ' ') - 2
      word = WORDS(start:finish)
      call record('falta la entrada de '//word, index(text, NL//'#### `'//word//'`'//NL) > 0, '')
      call record('falta en el índice '//word, index(text, NL//'| [`'//word//'`](#'//word//') |') > 0, '')
      start = finish + 2
    end do
    call check_document(text, ' '//WORDS//' ', schema)

    start = 1
    do while (start <= len(WIKI))
      finish = start + index(WIKI(start:)//' ', ' ') - 2
      call read_file('../../docs/wiki/'//WIKI(start:finish)//'.md', text)
      call check_document(text, ' ', schema)
      start = finish + 2
    end do
  end subroutine run

  subroutine check_document(text, words, schema)
    character(len=*), intent(in) :: text, words
    type(schema_t), intent(in) :: schema
    character(len=:), allocatable :: line, block, entry, output, error
    integer :: position, line_number, block_line
    logical :: inside, must_fail, has_example

    position = 1
    line_number = 0
    inside = .false.
    entry = ''
    has_example = .true.
    must_fail = .false.
    block = ''
    block_line = 0
    do while (position <= len(text))
      call next_line(text, position, line)
      line_number = line_number + 1
      if (inside) then
        if (line /= '```') then
          block = block//line//NL
          cycle
        end if
        inside = .false.
        call transpile_text('ejemplo.f90f', block, output, error, schema=schema)
        call record('ejemplo de la línea '//number_text(block_line), (len(error) > 0) .eqv. must_fail, error)
        if (.not. must_fail) has_example = .true.
      else if (index(line, '```f90f') == 1) then
        inside = .true.
        must_fail = index(line, 'error') > 0
        block = ''
        block_line = line_number
      else if (index(line, '#') == 1) then
        call record(entry//' no tiene un ejemplo', has_example, '')
        has_example = .true.
        if (index(line, '#### `') == 1) then
          entry = line(7:len(line) - 1)
          has_example = .false.
          call record('entrada de una palabra que no existe: '//entry, index(words, ' '//entry//' ') > 0, '')
        end if
      end if
    end do
    call record('el documento termina fuera de un bloque', .not. inside, '')
  end subroutine check_document

  subroutine record(name, ok, detail)
    character(len=*), intent(in) :: name, detail
    logical, intent(in) :: ok
    if (ok) then
      passed = passed + 1
    else
      failed = failed + 1
      write (*, '(a)') 'FALLA  '//name//' | '//detail
    end if
  end subroutine record

  subroutine read_file(path, text)
    character(len=*), intent(in) :: path
    character(len=:), allocatable, intent(out) :: text
    integer :: unit, bytes, status
    open (newunit=unit, file=path, access='stream', form='unformatted', action='read', status='old', iostat=status)
    if (status /= 0) error stop 'test_glossary: corre desde tools/forge'
    inquire (unit=unit, size=bytes)
    allocate (character(len=bytes) :: text)
    read (unit) text
    close (unit)
  end subroutine read_file

end program test_glossary
