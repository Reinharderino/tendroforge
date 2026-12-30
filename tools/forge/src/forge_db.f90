!> Consultas que llenan variables:
!>
!>     productos = db%query('select * from productos where precio > $1', minimo)   ! lista de objetos
!>     productos = db%query(from(t)%where(p => p%precio > minimo))
!>     producto  = db%one('select * from productos where id = $1', id)             ! uno, o 404
!>     total     = db%value('select count(*) from productos')                      ! un valor suelto
!>     call db%run('delete from productos where id = $1', id)
!>     borrados  = db%run('delete from productos where activo = $1', .false.)
!>
!> Los argumentos que siguen al SQL son $1, $2..., siempre como parámetros. Si algo falla, pasa lo mismo que
!> con `try`.
module forge_db
  use forge_flow, only: context_t, guard_block, ERROR_NAME
  use forge_query, only: translate_query
  use forge_text, only: DESIGNATOR_CHARACTERS, NL, balanced, next_part, next_word, skip_spaces, to_lower
  implicit none
  private
  public :: is_db, translate_db, DB_WORDS

  !> Las palabras de esta parte del lenguaje. docs/GLOSARIO.md debe documentarlas todas: lo exige
  !> test_glossary.
  character(len=*), parameter :: DB_WORDS = 'query one value run'

contains

  logical function is_db(code)
    character(len=*), intent(in) :: code
    character(len=:), allocatable :: target, method, arguments, message
    is_db = splits(code, target, method, arguments, message)
  end function is_db

  !> `destino = db%metodo(...)` o `call db%run(...)`; en la segunda, `target` queda vacío.
  logical function splits(code, target, method, arguments, message)
    character(len=*), intent(in) :: code
    character(len=:), allocatable, intent(out) :: target, method, arguments, message
    character(len=:), allocatable :: right
    integer :: equals, position

    splits = .false.
    target = ''
    method = ''
    arguments = ''
    message = ''
    position = 1
    if (next_word(code, position) == 'call') then
      right = trim(adjustl(code(position:)))
    else
      equals = index(code, '=')
      if (equals < 2) return
      target = trim(adjustl(code(:equals - 1)))
      if (verify(target, DESIGNATOR_CHARACTERS//'()') /= 0) return
      right = trim(adjustl(code(equals + 1:)))
    end if
    if (index(to_lower(right), 'db%') /= 1) return
    position = 4
    method = next_word(right, position)
    if (index(' '//DB_WORDS//' ', ' '//method//' ') == 0) return
    if (len(target) == 0 .and. method /= 'run') return
    call skip_spaces(right, position)
    if (position > len(right)) return
    if (right(position:position) /= '(') return
    call balanced(right, position, arguments, message)
    splits = .true.
    if (len(message) == 0 .and. position <= len(right)) then
      message = 'db%'//method//'(...) va solo; "'//trim(adjustl(right(position:)))//'" va en otra sentencia'
    end if
  end function splits

  subroutine translate_db(code, indent, context, generated, message)
    character(len=*), intent(in) :: code, indent
    type(context_t), intent(inout) :: context
    character(len=:), allocatable, intent(out) :: generated, message
    character(len=:), allocatable :: target, method, arguments, source, uses, declarations, body, params, builder
    integer :: position
    logical :: inline_query

    generated = ''
    if (.not. splits(code, target, method, arguments, message)) return
    if (len(message) > 0) return
    position = 1
    source = ''
    if (len_trim(arguments) > 0) source = trim(adjustl(next_part(arguments, position)))
    if (len(source) == 0) then
      message = 'db%'//method//' necesita una consulta: un texto SQL, un query_t o from(...)'
      return
    end if

    uses = 'tf_rows_t => rows_t'
    declarations = '  type(tf_rows_t) :: tf_rows'//NL
    body = ''
    params = ''
    inline_query = starts_from(source)
    if (position <= len(arguments)) then
      if (inline_query) then
        message = 'from(...) ya lleva sus valores dentro: no admite más argumentos'
        return
      end if
      uses = uses//', tf_params_t => sql_params_t'
      declarations = declarations//'  type(tf_params_t) :: tf_params'//NL
      do while (position <= len(arguments))
        body = body//'  call tf_params%add_value('//trim(adjustl(next_part(arguments, position)))//')'//NL
      end do
      params = ', params=tf_params'
    end if
    if (inline_query) then
      if (method == 'run') then
        message = 'db%run espera SQL; from(...) solo consulta'
        return
      end if
      uses = uses//', tf_query_t => query_t'
      declarations = declarations//'  type(tf_query_t) :: tf_query'//NL
      call translate_query(source, 'tf_query', '  ', builder, message)
      if (len(message) > 0) return
      body = body//builder
      source = 'tf_query'
    end if

    select case (method)
    case ('run')
      body = body//'  call tf_rows%execute('//source//', error='//ERROR_NAME//params
      if (len(target) > 0) body = body//', affected='//target
      body = body//')'//NL
    case ('query')
      declarations = declarations//'  integer :: tf_i'//NL
      if (context%is_scalar(target)) then
        message = 'db%query llena una lista: declara '//target//' como allocatable y (:), o usa db%one'
        return
      end if
      ! Con error no hay filas: la lista queda vacía. Se asigna con (0) antes de liberarla porque, si no,
      ! gfortran advierte sin razón que sus límites podrían no estar definidos.
      body = body//open_rows()// &
        '  if (.not. allocated('//target//')) allocate ('//target//'(0))'//NL// &
        '  deallocate ('//target//')'//NL// &
        '  allocate ('//target//'(tf_rows%count()))'//NL// &
        '  do tf_i = 1, size('//target//')'//NL// &
        '    call tf_rows%go(tf_i)'//NL// &
        '    call '//target//'(tf_i)%from_fields(tf_rows, '//ERROR_NAME//')'//NL// &
        '    if (allocated('//ERROR_NAME//')) exit'//NL// &
        '  end do'//NL
    case ('one')
      body = body//open_rows()// &
        '  if (.not. allocated('//ERROR_NAME//')) call tf_rows%first('//ERROR_NAME//')'//NL// &
        '  if (.not. allocated('//ERROR_NAME//')) call '//target//'%from_fields(tf_rows, '//ERROR_NAME//')'//NL
    case ('value')
      body = body//open_rows()// &
        '  if (.not. allocated('//ERROR_NAME//')) call tf_rows%read_value('//target//', '//ERROR_NAME//')'//NL
    end select
    call guard_block(uses, declarations, body, indent, context, 'db%'//method, generated, message)

  contains

    function open_rows() result(line)
      character(len=:), allocatable :: line
      line = '  call tf_rows%open('//source//', error='//ERROR_NAME//params//')'//NL
    end function open_rows

  end subroutine translate_db

  logical function starts_from(source)
    character(len=*), intent(in) :: source
    integer :: position
    position = 1
    starts_from = next_word(source, position) == 'from'
    if (.not. starts_from) return
    call skip_spaces(source, position)
    starts_from = position <= len(source)
    if (starts_from) starts_from = source(position:position) == '('
  end function starts_from

end module forge_db
