!> Lo que comparten las páginas HTML que genera `forge build`: marco, tablas, formularios y navegación.
!> Sin JavaScript. Todo valor pasa por html_escape aquí, para que el código generado no pueda olvidarlo.
!>
!> Un formulario se dibuja siempre desde una lista de textos (`values`): sale de la fila al editar, y de
!> lo que escribió el usuario cuando hay un error, para que no pierda su trabajo.
module tendroforge_pages
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge_auth, only: csrf_token
  use tendroforge_database, only: result_t
  use tendroforge_entity, only: count_characters, error_response, parse_integer, parse_real
  use tendroforge_error, only: error_t, fail
  use tendroforge_http, only: request_t, response_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_query, only: column_t, query_t, table_t, db_fetch
  use tendroforge_text, only: html_escape, to_text
  use tendroforge_url, only: percent_encode
  implicit none
  private
  public :: layout_i, set_page_layout, entity_page, entity_error_page, notice_html, action_notice
  public :: read_entity_form, form_field, form_value, load_options, option_cell
  public :: input_field, static_field, filter_field, entity_form, cell, link_to, pager, MAX_OPTIONS

  !> Con más filas, un selector deja de servir: el campo pasa a pedir el identificador.
  integer, parameter :: MAX_OPTIONS = 500
  character(len=*), parameter :: EMPTY_CELL = '—'

  abstract interface
    !> Documento completo a partir del título (texto sin escapar) y el contenido (HTML).
    function layout_i(request, title, content) result(html)
      import :: request_t
      type(request_t), intent(in) :: request
      character(len=*), intent(in) :: title, content
      character(len=:), allocatable :: html
    end function layout_i
  end interface

  procedure(layout_i), pointer, save :: layout => null()

  !> Campo de un formulario HTML. Vacío es NULL; si la columna no admite nulos, es un error, salvo que
  !> tenga un valor por defecto y se esté creando (`optional`): entonces decide la base.
  interface form_field
    module procedure form_text, form_int, form_int64, form_real, form_logical
  end interface form_field

  !> Agrega a `values` un campo de la fila como texto; sin asignar, no agrega nada.
  interface form_value
    module procedure value_text, value_int, value_int64, value_real, value_logical
  end interface form_value

  interface cell
    module procedure cell_text, cell_int, cell_int64, cell_real, cell_logical
  end interface cell

contains

  ! ---- Marco ----

  !> Cambia el marco de todas las páginas generadas: tu navegación, tu marca. Se llama en main.
  subroutine set_page_layout(custom)
    procedure(layout_i) :: custom
    layout => custom
  end subroutine set_page_layout

  function default_layout(request, title, content) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: title, content
    character(len=:), allocatable :: html, state

    state = ''
    if (request%user_id > 0) state = '<span>sesión iniciada</span>'
    html = '<!doctype html><html lang="es"><meta charset="utf-8">'// &
      '<meta name="viewport" content="width=device-width,initial-scale=1">'// &
      '<title>'//html_escape(title)//'</title><meta name="theme-color" content="#0c0a07">'// &
      '<link rel="stylesheet" href="/_tf/assets/tf.css"><body class="doc-page admin">'// &
      '<header class="admin-bar"><p class="kicker"><a href="/">Inicio</a></p>'//state//'</header>'// &
      '<main class="doc"><h1>'//html_escape(title)//'</h1>'//content//'</main></body></html>'
  end function default_layout

  subroutine entity_page(request, response, title, content, status)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: title, content
    integer, intent(in), optional :: status

    if (associated(layout)) then
      call response%html(layout(request, title, content), status)
    else
      call response%html(default_layout(request, title, content), status)
    end if
    ! Lleva datos y el token CSRF de una sesión: que no quede en cachés compartidas.
    call response%add_header('Cache-Control', 'no-store')
  end subroutine entity_page

  !> Error que no se puede mostrar junto a un formulario: la fila no existe, la base no responde.
  subroutine entity_error_page(request, response, title, back, error)
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
    character(len=*), intent(in) :: title, back
    type(error_t), intent(in) :: error
    character(len=:), allocatable :: message
    integer :: status
    call error_response(request, error, status, message)
    call entity_page(request, response, title, notice_html(message, .false.)// &
                     '<p>'//link_to(back, 'Volver a la lista')//'</p>', status)
  end subroutine entity_error_page

  function notice_html(text, ok) result(html)
    character(len=*), intent(in) :: text
    logical, intent(in) :: ok
    character(len=:), allocatable :: html
    html = ''
    if (len(text) == 0) return
    if (ok) then
      html = '<p class="msg ok" role="status">'//html_escape(text)//'</p>'
    else
      html = '<p class="msg" role="alert">'//html_escape(text)//'</p>'
    end if
  end function notice_html

  !> Aviso tras un cambio. La URL trae un código, nunca el texto: si no, cualquiera podría armar un
  !> enlace que muestre su mensaje como si fuera de la app.
  function action_notice(request) result(html)
    type(request_t), intent(in) :: request
    character(len=:), allocatable :: html
    select case (request%query%get('aviso'))
    case ('creado'); html = notice_html('Creado.', .true.)
    case ('guardado'); html = notice_html('Cambios guardados.', .true.)
    case ('borrado'); html = notice_html('Borrado.', .true.)
    case default; html = ''
    end select
  end function action_notice

  function link_to(url, text) result(html)
    character(len=*), intent(in) :: url, text
    character(len=:), allocatable :: html
    html = '<a href="'//html_escape(url)//'">'//html_escape(text)//'</a>'
  end function link_to

  !> Enlaces a la página anterior y la siguiente, que conservan los filtros.
  function pager(request, path, limit, offset, has_more) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: path
    integer, intent(in) :: limit, offset
    logical, intent(in) :: has_more
    character(len=:), allocatable :: html, query, name
    integer :: i

    query = ''
    do i = 1, request%query%count()
      name = request%query%name_at(i)
      if (name == 'offset' .or. name == 'aviso' .or. len(request%query%value_at(i)) == 0) cycle
      query = query//percent_encode(name)//'='//percent_encode(request%query%value_at(i))//'&'
    end do
    html = ''
    if (offset > 0) html = link_to(path//'?'//query//'offset='//to_text(max(offset - limit, 0)), '← Anteriores')
    if (has_more .and. offset <= huge(offset) - limit) html = html//' '// &
      link_to(path//'?'//query//'offset='//to_text(offset + limit), 'Siguientes →')
    if (len(html) > 0) html = '<nav class="row" aria-label="Páginas">'//html//'</nav>'
  end function pager

  ! ---- Selectores ----

  !> Pares (clave, texto) de otra tabla, ordenados por texto. `complete` es falso si no cupieron.
  subroutine load_options(table_name, key_name, label_name, options, complete, error)
    character(len=*), intent(in) :: table_name, key_name, label_name
    type(pair_list_t), intent(out) :: options
    logical, intent(out) :: complete
    type(error_t), allocatable, intent(inout) :: error
    type(table_t) :: table
    type(column_t) :: key, label
    type(query_t) :: query
    type(result_t) :: result
    integer :: i

    complete = .true.
    if (allocated(error)) return
    call table%init(table_name)
    key = table%column(key_name)
    label = table%column(label_name)
    call query%from(table)
    call query%select(key, label)
    call query%order_by(label)
    call query%order_by(key)
    call query%limit(MAX_OPTIONS + 1)
    call db_fetch(query, result, error)
    if (allocated(error)) return
    complete = result%rows() <= MAX_OPTIONS
    do i = 1, min(result%rows(), MAX_OPTIONS)
      if (result%is_null(i, label_name)) then
        call options%add(result%as_text(i, key_name), result%as_text(i, key_name))
      else
        call options%add(result%as_text(i, key_name), result%as_text(i, label_name))
      end if
    end do
  end subroutine load_options

  !> Celda con el texto de la opción que corresponde al campo `name`, o el valor si no está entre ellas.
  function option_cell(options, values, name) result(html)
    type(pair_list_t), intent(in) :: options, values
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: html, value
    value = values%get(name)
    if (len(value) == 0) then
      html = '<td>'//EMPTY_CELL//'</td>'
    else if (options%has(value)) then
      html = '<td>'//html_escape(options%get(value))//'</td>'
    else
      html = '<td>'//html_escape(value)//'</td>'
    end if
  end function option_cell

  ! ---- Formularios ----

  subroutine read_entity_form(request, form, error)
    type(request_t), intent(in) :: request
    type(pair_list_t), intent(out) :: form
    type(error_t), allocatable, intent(inout) :: error
    logical :: ok
    if (allocated(error)) return
    call request%read_form(form, ok)
    if (.not. ok) call fail(error, 'entity.invalid', 'El formulario no es válido')
  end subroutine read_entity_form

  !> Un formulario con su token CSRF. `fields` ya es HTML.
  function entity_form(request, action, fields, button, plain) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: action, fields, button
    logical, intent(in), optional :: plain
    character(len=:), allocatable :: html, style
    style = ''
    if (present(plain)) then
      if (plain) style = ' class="plain"'
    end if
    html = '<form method="post" action="'//html_escape(action)//'" class="grid">'// &
           '<input type="hidden" name="_csrf" value="'//html_escape(csrf_token(request))//'">'//fields// &
           '<button'//style//'>'//html_escape(button)//'</button></form>'
  end function entity_form

  !> Un campo con su etiqueta. `kind`: text, long, int, real, decimal, date, datetime, logical o choice.
  function input_field(values, name, label, kind, required, max_length, options) result(html)
    type(pair_list_t), intent(in) :: values
    character(len=*), intent(in) :: name, label, kind
    logical, intent(in), optional :: required
    integer, intent(in), optional :: max_length
    type(pair_list_t), intent(in), optional :: options
    character(len=:), allocatable :: html
    logical :: needed

    needed = .false.
    if (present(required)) needed = required
    html = '<label>'
    if (kind == 'long') html = '<label class="wide">'
    html = html//html_escape(label)
    if (needed) html = html//' *'
    html = html//control(name, values%get(name), kind, needed, max_length, options)//'</label>'
  end function input_field

  !> Un dato que se muestra y no se edita. Nada, si la fila no lo tiene.
  function static_field(values, name, label) result(html)
    type(pair_list_t), intent(in) :: values
    character(len=*), intent(in) :: name, label
    character(len=:), allocatable :: html
    html = ''
    if (values%has(name)) html = '<p class="note">'//html_escape(label)//': '//html_escape(values%get(name))//'</p>'
  end function static_field

  !> Como input_field, para filtrar: nada es obligatorio y vacío significa "todos".
  function filter_field(request, name, label, kind, options) result(html)
    type(request_t), intent(in) :: request
    character(len=*), intent(in) :: name, label, kind
    type(pair_list_t), intent(in), optional :: options
    character(len=:), allocatable :: html, simple
    simple = kind
    if (kind == 'long') simple = 'text'
    html = '<label>'//html_escape(label)// &
           control(name, request%query%get(name), simple, .false., options=options, blank='Todos')//'</label>'
  end function filter_field

  function control(name, value, kind, required, max_length, options, blank) result(html)
    character(len=*), intent(in) :: name, value, kind
    logical, intent(in) :: required
    integer, intent(in), optional :: max_length
    type(pair_list_t), intent(in), optional :: options
    character(len=*), intent(in), optional :: blank  !< texto de la opción vacía
    character(len=:), allocatable :: html, attributes, first
    integer :: i

    first = '<option value=""></option>'
    if (present(blank)) first = '<option value="">'//blank//'</option>'

    attributes = ' name="'//name//'"'
    if (required) attributes = attributes//' required'
    if (present(max_length)) then
      if (max_length > 0) attributes = attributes//' maxlength="'//to_text(max_length)//'"'
    end if
    select case (kind)
    case ('long')
      ! El salto inicial lo descarta el navegador: sin él, se comería uno del propio texto.
      html = '<textarea rows="4"'//attributes//'>'//achar(10)//html_escape(value)//'</textarea>'
    case ('logical')
      html = '<select'//attributes//'>'//first//option('true', 'Sí', value)// &
             option('false', 'No', value)//'</select>'
    case ('choice')
      html = '<select'//attributes//'>'//first
      do i = 1, options%count()
        html = html//option(options%name_at(i), options%value_at(i), value)
      end do
      ! Si el valor actual ya no está en la lista, se conserva en vez de perderse al guardar.
      if (len(value) > 0 .and. .not. options%has(value)) html = html//option(value, value, value)
      html = html//'</select>'
    case ('int'); html = '<input type="number" step="1"'//with_value()
    case ('real', 'decimal'); html = '<input type="number" step="any"'//with_value()
    case ('date'); html = '<input type="date"'//with_value()
    case ('datetime'); html = '<input type="datetime-local" step="any"'//with_value()
    case default; html = '<input type="text"'//with_value()
    end select

  contains

    function with_value() result(text)
      character(len=:), allocatable :: text
      text = attributes//' value="'//html_escape(value)//'">'
    end function with_value

  end function control

  function option(value, text, selected) result(html)
    character(len=*), intent(in) :: value, text, selected
    character(len=:), allocatable :: html
    html = '<option value="'//html_escape(value)//'"'
    if (len(value) == len(selected) .and. value == selected) html = html//' selected'
    html = html//'>'//html_escape(text)//'</option>'
  end function option

  !> Verdadero si el campo trae un valor que convertir. Un campo que no viene en el formulario no cambia.
  logical function filled(form, name, label, seen, error, not_null, optional)
    type(pair_list_t), intent(in) :: form
    character(len=*), intent(in) :: name, label
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: not_null, optional

    filled = .false.
    seen = .false.
    if (allocated(error)) return
    if (form%has(name)) then
      filled = len(form%get(name)) > 0
      seen = filled .or. .not. not_null
    end if
    if (filled .or. .not. not_null .or. optional) return
    call fail(error, 'entity.required', 'Falta completar "'//label//'"')
  end function filled

  subroutine form_text(form, name, label, value, seen, error, not_null, optional, max_length)
    type(pair_list_t), intent(in) :: form
    character(len=*), intent(in) :: name, label
    character(len=:), allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: not_null, optional
    integer, intent(in), optional :: max_length

    if (.not. filled(form, name, label, seen, error, not_null, optional)) return
    value = form%get(name)
    if (.not. present(max_length)) return
    if (count_characters(value) > max_length) then
      call fail(error, 'entity.too_long', '"'//label//'" admite hasta '//to_text(max_length)//' caracteres')
    end if
  end subroutine form_text

  subroutine form_int64(form, name, label, value, seen, error, not_null, optional)
    type(pair_list_t), intent(in) :: form
    character(len=*), intent(in) :: name, label
    integer(int64), allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: not_null, optional
    integer(int64) :: number
    logical :: ok
    if (.not. filled(form, name, label, seen, error, not_null, optional)) return
    call parse_integer(form%get(name), number, ok)
    if (ok) then
      value = number
    else
      call fail(error, 'entity.invalid', '"'//label//'" debe ser un número entero')
    end if
  end subroutine form_int64

  subroutine form_int(form, name, label, value, seen, error, not_null, optional)
    type(pair_list_t), intent(in) :: form
    character(len=*), intent(in) :: name, label
    integer, allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: not_null, optional
    integer(int64), allocatable :: wide
    call form_int64(form, name, label, wide, seen, error, not_null, optional)
    if (.not. allocated(wide)) return
    if (abs(wide) <= int(huge(0), int64)) then
      value = int(wide)
    else
      call fail(error, 'entity.invalid', '"'//label//'" es un número demasiado grande')
    end if
  end subroutine form_int

  subroutine form_real(form, name, label, value, seen, error, not_null, optional)
    type(pair_list_t), intent(in) :: form
    character(len=*), intent(in) :: name, label
    real(real64), allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: not_null, optional
    real(real64) :: number
    logical :: ok
    if (.not. filled(form, name, label, seen, error, not_null, optional)) return
    call parse_real(form%get(name), number, ok)
    if (ok) then
      value = number
    else
      call fail(error, 'entity.invalid', '"'//label//'" debe ser un número')
    end if
  end subroutine form_real

  subroutine form_logical(form, name, label, value, seen, error, not_null, optional)
    type(pair_list_t), intent(in) :: form
    character(len=*), intent(in) :: name, label
    logical, allocatable, intent(inout) :: value
    logical, intent(out) :: seen
    type(error_t), allocatable, intent(inout) :: error
    logical, intent(in) :: not_null, optional
    if (.not. filled(form, name, label, seen, error, not_null, optional)) return
    select case (form%get(name))
    case ('true'); value = .true.
    case ('false'); value = .false.
    case default; call fail(error, 'entity.invalid', '"'//label//'" debe ser Sí o No')
    end select
  end subroutine form_logical

  ! ---- Fila a texto ----

  subroutine value_text(values, name, value)
    type(pair_list_t), intent(inout) :: values
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(in) :: value
    if (allocated(value)) call values%add(name, value)
  end subroutine value_text

  subroutine value_int(values, name, value)
    type(pair_list_t), intent(inout) :: values
    character(len=*), intent(in) :: name
    integer, allocatable, intent(in) :: value
    if (allocated(value)) call values%add(name, to_text(value))
  end subroutine value_int

  subroutine value_int64(values, name, value)
    type(pair_list_t), intent(inout) :: values
    character(len=*), intent(in) :: name
    integer(int64), allocatable, intent(in) :: value
    if (allocated(value)) call values%add(name, int64_text(value))
  end subroutine value_int64

  subroutine value_real(values, name, value)
    type(pair_list_t), intent(inout) :: values
    character(len=*), intent(in) :: name
    real(real64), allocatable, intent(in) :: value
    if (allocated(value)) call values%add(name, real_text(value))
  end subroutine value_real

  subroutine value_logical(values, name, value)
    type(pair_list_t), intent(inout) :: values
    character(len=*), intent(in) :: name
    logical, allocatable, intent(in) :: value
    if (allocated(value)) call values%add(name, trim(merge('true ', 'false', value)))
  end subroutine value_logical

  pure function int64_text(value) result(text)
    integer(int64), intent(in) :: value
    character(len=:), allocatable :: text
    character(len=20) :: buffer
    write (buffer, '(i0)') value
    text = trim(buffer)
  end function int64_text

  !> La forma decimal más corta que se lee como el mismo número: 0.1 y no 0.10000000000000001.
  function real_text(value) result(text)
    real(real64), intent(in) :: value
    character(len=:), allocatable :: text
    character(len=40) :: buffer, layout_text
    real(real64) :: again
    integer :: digits, exponent_at, power, status

    text = ''
    if (.not. ieee_is_finite(value)) return
    do digits = 0, 16
      write (layout_text, '(a,i0,a)') '(es40.', digits, 'e3)'
      write (buffer, layout_text) value
      read (buffer, *, iostat=status) again
      if (status == 0 .and. .not. (again < value .or. again > value)) exit
    end do
    text = trim(adjustl(buffer))
    ! es: "1.5E+000". Con exponentes chicos, mejor en notación corriente.
    exponent_at = index(text, 'E')
    read (text(exponent_at + 1:), *, iostat=status) power
    if (status /= 0 .or. power < -5 .or. power > 15) return
    write (layout_text, '(a,i0,a)') '(f40.', max(min(digits, 16) - power, 0), ')'
    write (buffer, layout_text) value
    text = trim(adjustl(buffer))
    if (text(len(text):) == '.') text = text(:len(text) - 1)
    if (text(1:1) == '.') text = '0'//text
    if (index(text, '-.') == 1) text = '-0'//text(2:)
  end function real_text

  ! ---- Celdas ----

  function cell_text(value) result(html)
    character(len=:), allocatable, intent(in) :: value
    character(len=:), allocatable :: html
    html = '<td>'//EMPTY_CELL//'</td>'
    if (allocated(value)) html = '<td>'//html_escape(value)//'</td>'
  end function cell_text

  function cell_int(value) result(html)
    integer, allocatable, intent(in) :: value
    character(len=:), allocatable :: html
    html = '<td>'//EMPTY_CELL//'</td>'
    if (allocated(value)) html = '<td>'//to_text(value)//'</td>'
  end function cell_int

  function cell_int64(value) result(html)
    integer(int64), allocatable, intent(in) :: value
    character(len=:), allocatable :: html
    html = '<td>'//EMPTY_CELL//'</td>'
    if (allocated(value)) html = '<td>'//int64_text(value)//'</td>'
  end function cell_int64

  function cell_real(value) result(html)
    real(real64), allocatable, intent(in) :: value
    character(len=:), allocatable :: html
    html = '<td>'//EMPTY_CELL//'</td>'
    if (allocated(value)) html = '<td>'//real_text(value)//'</td>'
  end function cell_real

  function cell_logical(value) result(html)
    logical, allocatable, intent(in) :: value
    character(len=:), allocatable :: html
    html = '<td>'//EMPTY_CELL//'</td>'
    if (allocated(value)) then
      if (value) then
        html = '<td>Sí</td>'
      else
        html = '<td>No</td>'
      end if
    end if
  end function cell_logical

end module tendroforge_pages
