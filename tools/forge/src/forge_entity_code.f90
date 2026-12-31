!> Escribe el módulo Fortran de una entidad ya comprobada. Aquí no hay errores de usuario: todo lo que
!> puede estar mal lo rechaza antes forge_entity.
module forge_entity_code
  use forge_entity_model
  use forge_proto, only: CLEAR_FIELDS_NUMBER, FILTER_BASE, is_writable, proto_kind, request_kind, service_name
  use forge_text, only: NL, emit, number_text
  implicit none
  private
  public :: generate

  integer, parameter :: MAX_SELECT = 16  !< límite de query%select

contains

  !> `init` y `column` son de table_t: una columna con ese nombre lleva un guion bajo al final.
  pure function component(name) result(text)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text
    text = name
    if (name == 'init' .or. name == 'column') text = name//'_'
  end function component

  pure function fortran_type(kind) result(text)
    character(len=*), intent(in) :: kind
    character(len=:), allocatable :: text
    select case (kind)
    case ('int'); text = 'integer'
    case ('int64'); text = 'integer(int64)'
    case ('real'); text = 'real(real64)'
    case ('logical'); text = 'logical'
    case default; text = 'character(len=:)'
    end select
  end function fortran_type

  !> Con `package`, además de la API REST, el módulo sirve Connect (`List` y `Get`) para lo que la entidad lista o muestra.
  subroutine generate(entity, output, package)
    type(entity_t), intent(in) :: entity
    character(len=:), allocatable, intent(out) :: output
    character(len=*), intent(in), optional :: package
    character(len=:), allocatable :: name, key, key_kind, kinds
    logical :: writes, creates, updates, deletes, shows, lists, finds, transactional, paged, connect
    integer :: i, columns

    output = ''
    name = entity%name
    columns = size(entity%table%columns)
    key = component(entity%table%columns(entity%key)%name)
    key_kind = fortran_type(entity%table%columns(entity%key)%kind)
    lists = entity%operations(OP_LIST)%declared
    shows = entity%operations(OP_SHOW)%declared
    creates = entity%operations(OP_CREATE)%declared
    updates = entity%operations(OP_UPDATE)%declared
    deletes = entity%operations(OP_DELETE)%declared
    writes = creates .or. updates
    finds = shows .or. writes .or. entity%hooks(HOOK_DELETE) .or. (deletes .and. allocated(entity%pages))
    transactional = any(entity%hooks(HOOK_CREATE:))
    paged = allocated(entity%pages)
    connect = present(package) .and. (lists .or. shows .or. creates .or. updates .or. deletes)

    call put(0, 'module '//name//'_entity')
    kinds = ''
    if (uses_kind('int64')) kinds = 'int64'
    if (uses_kind('real')) kinds = join(kinds, 'real64')
    if (len(kinds) > 0) call put(1, 'use, intrinsic :: iso_fortran_env, only: '//kinds)
    call put_uses()
    call put(1, 'implicit none')
    call put(1, 'private')
    call put(1, 'public :: '//name//', '//name//'_t, '//name//'_row_t, init_'//name//', register_'//name)
    do i = 1, size(HOOKS)
      if (entity%hooks(i)) call put(1, 'public :: '//name//'_'//trim(HOOKS(i)))
    end do
    call blank()
    call put(1, '!> La tabla, para consultas: from('//name//')%where(p => p%'//key//' == ...)')
    call put(1, 'type, extends(table_t) :: '//name//'_t')
    do i = 1, columns
      if (known(i)) call put(2, 'type(column_t) :: '//component(entity%table%columns(i)%name))
    end do
    call put(1, 'end type '//name//'_t')
    call blank()
    call put(1, '!> Una fila. Un campo sin asignar es NULL.')
    call put(1, 'type :: '//name//'_row_t')
    do i = 1, columns
      if (known(i)) call put(2, fortran_type(entity%table%columns(i)%kind)//', allocatable :: '// &
                             component(entity%table%columns(i)%name))
    end do
    call put(1, 'end type '//name//'_row_t')
    call blank()
    call put(1, 'type('//name//'_t), save :: '//name)
    call put(1, 'logical, save :: ready = .false.')
    call blank()
    if (any(entity%hooks)) call put_interfaces()
    call put(0, 'contains')
    call blank()
    call put_init()
    call put_register()
    if (lists) call put_list()
    if (shows) call put_show()
    if (creates) call put_create()
    if (updates) call put_update()
    if (deletes) call put_delete()
    if (paged) call put_pages()
    if (lists) call put_fetch()
    if (creates) call put_insert()
    if (updates) call put_change()
    if (deletes) call put_remove()
    if (writes) call put_read_row()
    if (finds) call put_find()
    if (lists .or. finds) call put_load()
    if (lists .or. shows .or. writes) call put_json()
    if (connect) call put_connect()
    call put(0, 'end module '//name//'_entity')

  contains

    subroutine put(level, text)
      integer, intent(in) :: level
      character(len=*), intent(in) :: text
      output = output//emit(repeat('  ', level), text)
    end subroutine put

    subroutine blank()
      output = output//NL
    end subroutine blank

    logical function known(i)
      integer, intent(in) :: i
      known = entity%table%columns(i)%kind /= ''
    end function known

    logical function uses_kind(kind)
      character(len=*), intent(in) :: kind
      integer :: i
      uses_kind = .false.
      do i = 1, columns
        if (entity%table%columns(i)%kind == kind) uses_kind = .true.
      end do
    end function uses_kind

    logical function writable(i)
      integer, intent(in) :: i
      writable = is_writable(entity, i)
    end function writable

    !> Columnas que el cliente no escribe pero un gancho sí puede.
    logical function hook_only(i)
      integer, intent(in) :: i
      hook_only = known(i) .and. i /= entity%key .and. .not. entity%table%columns(i)%generated .and. .not. writable(i)
    end function hook_only

    integer function writable_total()
      integer :: i
      writable_total = 0
      do i = 1, columns
        if (writable(i)) writable_total = writable_total + 1
      end do
    end function writable_total

    subroutine put_uses()
      character(len=:), allocatable :: names
      integer :: i
      names = 'app_t, column_t, error_t, request_t, response_t, table_t'
      do i = 1, size(OPERATIONS)
        if (.not. entity%operations(i)%declared) cycle
        if (index(entity%operations(i)%access, 'AUTHENTICATED') == 0) cycle
        names = names//', AUTHENTICATED'
        exit
      end do
      call put(1, 'use tendroforge, only: '//names)
      names = 'operator(==), respond_error'
      if (lists .or. finds) names = names//', query_t, result_t, db_fetch, load_value'
      if ((lists .or. finds) .and. uses_kind('timestamp')) names = names//', load_timestamp'
      if (lists) names = names//', read_page, to_text'
      if (paged) then
        names = names//', pair_list_t, cell, entity_page, error_response, form_value, link_to, notice_html, pager, action_notice'
        if (may_need('current_user_id')) names = names//', current_user_id'
        if (may_need('has_permission')) names = names//', has_permission'
        if (any(entity%filtered) .or. any(entity%searched)) names = names//', filter_field'
        if (references() > 0) names = names//', load_options, option_cell'
        if (writes) names = names//', form_field, input_field, read_entity_form, static_field'
        if (writes .or. deletes) names = names//', entity_error_page, entity_form'
      end if
      if (lists .and. (any(entity%filtered) .or. any(entity%searched))) names = names//', read_filter'
      if (any(entity%searched)) names = names//', ilike, like_pattern, operator(.or.)'
      if (lists .or. shows .or. writes) names = names//', json_add'
      if (shows .or. updates .or. deletes) names = names//', read_key'
      if (finds .or. deletes .or. creates) names = names//', fail'
      if (writes) names = names//', changes_t, json_t, read_field, read_object, set_value'
      if (creates) names = names//', db_insert'
      if (updates) names = names//', db_update'
      if (deletes) names = names//', db_delete'
      if (transactional) names = names//', db_begin, db_commit, db_rollback'
      if (entity%audited) names = names//', audit'
      call put(1, 'use tendroforge, only: '//names)
      if (connect) call put(1, 'use tendroforge, only: connect_decode, connect_fail, connect_add, pb_writer_t, CONTENT_JSON, '// &
                            'CONTENT_PROTO, pair_list_t, to_text, connect_rest_body, connect_inner_request')
    end subroutine put_uses

    subroutine put_interfaces()
      integer :: i
      character(len=:), allocatable :: hook
      call put(1, '! Reglas propias: se implementan en un submódulo, `submodule ('//name//'_entity) ...`.')
      call put(1, 'interface')
      do i = 1, size(HOOKS)
        if (.not. entity%hooks(i)) cycle
        hook = name//'_'//trim(HOOKS(i))
        if (i == HOOK_VALIDATE) then
          call put(2, 'module subroutine '//hook//'(row, error)')
          call put(3, 'type('//name//'_row_t), intent(in) :: row')
        else
          call put(2, 'module subroutine '//hook//'(request, row, error)')
          call put(3, 'type(request_t), intent(in) :: request')
          if (i == HOOK_DELETE) then
            call put(3, 'type('//name//'_row_t), intent(in) :: row')
          else
            call put(3, 'type('//name//'_row_t), intent(inout) :: row')
          end if
        end if
        call put(3, 'type(error_t), allocatable, intent(out) :: error')
        call put(2, 'end subroutine '//hook)
      end do
      call put(1, 'end interface')
      call blank()
    end subroutine put_interfaces

    subroutine put_init()
      integer :: i
      call put(1, '!> Prepara la tabla para usarla en consultas. Se puede llamar más de una vez.')
      call put(1, 'subroutine init_'//name//'()')
      call put(2, 'if (ready) return')
      call put(2, 'call '//name//"%init('"//name//"')")
      do i = 1, columns
        if (known(i)) call put(2, name//'%'//component(entity%table%columns(i)%name)//' = '//name//"%column('"// &
                               entity%table%columns(i)%name//"')")
      end do
      call put(2, 'ready = .true.')
      call put(1, 'end subroutine init_'//name)
      call blank()
    end subroutine put_init

    subroutine put_register()
      call put(1, 'subroutine register_'//name//'(app)')
      call put(2, 'type(app_t), intent(inout) :: app')
      call put(2, 'call init_'//name//'()')
      call put_route(OP_LIST, 'get', '', 'list_rows', 'Lista '//name//'.')
      call put_route(OP_SHOW, 'get', '/{id}', 'show_row', 'Muestra una fila de '//name//'.')
      call put_route(OP_CREATE, 'post', '', 'create_row', 'Crea una fila de '//name//'.')
      call put_route(OP_UPDATE, 'patch', '/{id}', 'update_row', 'Cambia los campos enviados de una fila de '//name//'.')
      call put_route(OP_DELETE, 'delete', '/{id}', 'delete_row', 'Borra una fila de '//name//'.')
      if (paged) then
        call put_page_route(OP_LIST, 'get', '', 'list_page', 'Página: lista de '//name//'.')
        call put_page_route(OP_CREATE, 'get', '/nuevo', 'new_page', 'Página: formulario de alta.')
        call put_page_route(OP_CREATE, 'post', '/nuevo', 'new_submit', 'Página: guarda el alta.')
        call put_page_route(OP_UPDATE, 'get', '/{id}', 'edit_page', 'Página: formulario de edición.')
        call put_page_route(OP_UPDATE, 'post', '/{id}', 'edit_submit', 'Página: guarda los cambios.')
        call put_page_route(OP_DELETE, 'get', '/{id}/borrar', 'delete_page', 'Página: confirma el borrado.')
        call put_page_route(OP_DELETE, 'post', '/{id}/borrar', 'delete_submit', 'Página: borra.')
      end if
      if (connect) call put_connect_routes()
      call put(1, 'end subroutine register_'//name)
      call blank()
    end subroutine put_register

    subroutine put_route(operation, method, suffix, handler, summary)
      integer, intent(in) :: operation
      character(len=*), intent(in) :: method, suffix, handler, summary
      call put_any_route(operation, method, entity%path//suffix, handler, summary)
    end subroutine put_route

    subroutine put_page_route(operation, method, suffix, handler, summary)
      integer, intent(in) :: operation
      character(len=*), intent(in) :: method, suffix, handler, summary
      call put_any_route(operation, method, entity%pages//suffix, handler, summary)
    end subroutine put_page_route

    subroutine put_any_route(operation, method, route, handler, summary)
      integer, intent(in) :: operation
      character(len=*), intent(in) :: method, route, handler, summary
      character(len=:), allocatable :: call_text
      if (.not. entity%operations(operation)%declared) return
      call_text = 'call app%'//method//"('"//route//"', "//handler
      if (len(entity%operations(operation)%access) > 0) call_text = call_text//', '//entity%operations(operation)%access
      call put(2, call_text//", summary='"//summary//"')")
    end subroutine put_any_route

    subroutine put_handler(handler)
      character(len=*), intent(in) :: handler
      call put(1, 'subroutine '//handler//'(request, response)')
      call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put(2, 'type(error_t), allocatable :: error')
    end subroutine put_handler

    !> Tras un fallo: responde y termina el handler.
    subroutine put_api_failure()
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call respond_error(request, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
    end subroutine put_api_failure

    !> Tras un fallo dentro de una rutina de guardado: deshace y devuelve `error`.
    subroutine put_undo()
      if (transactional) then
        call put(2, 'if (allocated(error)) then')
        call put(3, 'call db_rollback()')
        call put(3, 'return')
        call put(2, 'end if')
      else
        call put(2, 'if (allocated(error)) return')
      end if
    end subroutine put_undo

    subroutine put_key(variable)
      character(len=*), intent(in) :: variable
      if (key_kind == 'character(len=:)') then
        call put(2, 'character(len=:), allocatable :: '//variable)
      else
        call put(2, key_kind//' :: '//variable)
      end if
    end subroutine put_key

    !> Sin select, la consulta trae todas las columnas; con más de 16 no hay otra forma.
    subroutine put_select()
      character(len=:), allocatable :: names
      integer :: i, total
      total = 0
      names = ''
      do i = 1, columns
        if (.not. known(i)) cycle
        total = total + 1
        names = join(names, name//'%'//component(entity%table%columns(i)%name))
      end do
      if (total <= MAX_SELECT) call put(2, 'call query%select('//names//')')
    end subroutine put_select

    subroutine put_list()
      call put_handler('list_rows')
      call put(2, 'type(result_t) :: result')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'character(len=:), allocatable :: items')
      call put(2, 'integer :: limit, offset, i')
      call blank()
      call put(2, 'call fetch_rows(request, result, limit, offset, error)')
      call put_api_failure()
      call put(2, "items = ''")
      call put(2, 'do i = 1, min(result%rows(), limit)')
      call put(3, 'call load_row(result, i, row)')
      call put(3, "if (i > 1) items = items//','")
      call put(3, 'items = items//row_json(row)')
      call put(2, 'end do')
      call put(2, "call response%json('{""items"":['//items//'],""limit"":'//to_text(limit)// "// &
               "',""offset"":'//to_text(offset)// "// &
               "',""has_more"":'//trim(merge('true ', 'false', result%rows() > limit))//'}')")
      call put(1, 'end subroutine list_rows')
      call blank()
    end subroutine put_list

    subroutine put_fetch()
      character(len=:), allocatable :: condition, field
      integer :: i, n
      call put(1, '!> Las filas que piden los filtros y la página de la URL, y una más si hay otra página.')
      call put(1, 'subroutine fetch_rows(request, result, limit, offset, error)')
      call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type(result_t), intent(out) :: result')
      call put(2, 'integer, intent(out) :: limit, offset')
      call put(2, 'type(error_t), allocatable, intent(inout) :: error')
      call put(2, 'type(query_t) :: query')
      if (any(entity%searched)) call put(2, 'character(len=:), allocatable :: search_text')
      do i = 1, columns
        if (entity%filtered(i)) call put(2, fortran_type(entity%table%columns(i)%kind)//', allocatable :: by_'// &
                                         entity%table%columns(i)%name)
      end do
      call blank()
      call put(2, 'call read_page(request, '//number_text(entity%page_size)//', '//number_text(entity%max_page_size)// &
               ', limit, offset, error)')
      do i = 1, columns
        if (entity%filtered(i)) call put(2, "call read_filter(request, '"//entity%table%columns(i)%name//"', by_"// &
                                         entity%table%columns(i)%name//', error)')
      end do
      if (any(entity%searched)) call put(2, "call read_filter(request, 'q', search_text, error)")
      call put(2, 'if (allocated(error)) return')
      call put(2, 'call query%from('//name//')')
      call put_select()
      do i = 1, columns
        if (.not. entity%filtered(i)) cycle
        field = entity%table%columns(i)%name
        call put(2, 'if (allocated(by_'//field//')) call query%where('//name//'%'//component(field)//' == by_'//field//')')
      end do
      if (any(entity%searched)) then
        condition = ''
        do i = 1, columns
          if (.not. entity%searched(i)) cycle
          if (len(condition) > 0) condition = condition//' .or. '
          condition = condition//'ilike('//name//'%'//component(entity%table%columns(i)%name)//', like_pattern(search_text))'
        end do
        call put(2, 'if (allocated(search_text)) call query%where('//condition//')')
      end if
      do n = 1, entity%order_count
        field = name//'%'//component(entity%table%columns(entity%ordered(n))%name)
        if (entity%descending(n)) field = field//', descending=.true.'
        call put(2, 'call query%order_by('//field//')')
      end do
      ! La clave al final hace el orden total: sin ella, paginar podría repetir o saltar filas.
      if (.not. any(entity%ordered(:entity%order_count) == entity%key)) call put(2, 'call query%order_by('//name//'%'//key//')')
      call put(2, 'call query%limit(limit + 1)')
      call put(2, 'call query%offset(offset)')
      call put(2, 'call db_fetch(query, result, error)')
      call put(1, 'end subroutine fetch_rows')
      call blank()
    end subroutine put_fetch

    ! ---- Connect: la misma lectura que el REST, con otro códec ----

    subroutine put_connect_routes()
      character(len=:), allocatable :: base
      base = '/'//package//'.v1.'//service_name(name)//'/'
      call put_any_route(OP_LIST, 'post', base//'List', 'connect_list', 'Connect: lista '//name//'.')
      call put_any_route(OP_SHOW, 'post', base//'Get', 'connect_get', 'Connect: muestra una fila de '//name//'.')
      call put_any_route(OP_CREATE, 'post', base//'Create', 'connect_create', 'Connect: crea una fila de '//name//'.')
      call put_any_route(OP_UPDATE, 'post', base//'Update', 'connect_update', 'Connect: cambia una fila de '//name//'.')
      call put_any_route(OP_DELETE, 'post', base//'Delete', 'connect_delete', 'Connect: borra una fila de '//name//'.')
    end subroutine put_connect_routes

    !> Declara los campos de un mensaje de petición para connect_decode.
    subroutine put_message_fields(names, numbers, kinds, total, prefix)
      character(len=*), intent(in) :: names(:), kinds(:)
      integer, intent(in) :: numbers(:), total
      character(len=*), intent(in), optional :: prefix
      character(len=:), allocatable :: name_list, number_list, kind_list, stem
      integer :: i, width

      stem = 'field_'
      if (present(prefix)) stem = prefix
      width = 1
      name_list = ''
      number_list = ''
      kind_list = ''
      do i = 1, total
        width = max(width, len_trim(names(i)))
        name_list = join(name_list, "'"//trim(names(i))//"'")
        number_list = join(number_list, number_text(numbers(i)))
        kind_list = join(kind_list, "'"//trim(kinds(i))//"'")
      end do
      call put(2, 'character(len='//number_text(width)//'), parameter :: '//stem//'names('//number_text(total)//') = '// &
               '[character(len='//number_text(width)//') :: '//name_list//']')
      call put(2, 'integer, parameter :: '//stem//'numbers('//number_text(total)//') = ['//number_list//']')
      call put(2, 'character(len=9), parameter :: '//stem//'kinds('//number_text(total)//') = '// &
               '[character(len=9) :: '//kind_list//']')
    end subroutine put_message_fields

    subroutine put_connect_list()
      character(len=64) :: names(columns + 3), kinds(columns + 3)
      integer :: numbers(columns + 3), total, i

      total = 2
      names(1:2) = ['limit ', 'offset']
      kinds(1:2) = 'int32'
      numbers(1:2) = [1, 2]
      if (any(entity%searched)) then
        total = total + 1
        names(total) = 'q'
        kinds(total) = 'string'
        numbers(total) = 3
      end if
      do i = 1, columns
        if (.not. entity%filtered(i)) cycle
        if (len(request_kind(entity%table%columns(i)%kind)) == 0) cycle
        total = total + 1
        names(total) = entity%table%columns(i)%name
        kinds(total) = request_kind(entity%table%columns(i)%kind)
        numbers(total) = FILTER_BASE + entity%table%columns(i)%field
      end do

      call put(1, '!> Connect `List`: el mismo `fetch_rows` del REST, con los filtros del mensaje.')
      call put(1, 'subroutine connect_list(request, response)')
      call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put_message_fields(names, numbers, kinds, total)
      call put(2, 'type(request_t) :: inner')
      call put(2, 'type(pair_list_t) :: values')
      call put(2, 'type(error_t), allocatable :: error')
      call put(2, 'type(result_t) :: result')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'type(pb_writer_t) :: message')
      call put(2, 'character(len=:), allocatable :: items')
      call put(2, 'logical :: binary')
      call put(2, 'integer :: limit, offset, i')
      call blank()
      call put(2, 'call connect_decode(request, field_names, field_numbers, field_kinds, values, binary, error)')
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, 'inner = request')
      call put(3, 'do i = 1, values%count()')
      call put(4, 'call inner%query%add(values%name_at(i), values%value_at(i))')
      call put(3, 'end do')
      call put(3, 'call fetch_rows(inner, result, limit, offset, error)')
      call put(2, 'end if')
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call connect_fail(request, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
      call put(2, 'if (binary) then')
      call put(3, 'do i = 1, min(result%rows(), limit)')
      call put(4, 'call load_row(result, i, row)')
      call put(4, 'call message%message(1, row_proto(row))')
      call put(3, 'end do')
      call put(3, 'call message%int32(2, limit)')
      call put(3, 'call message%int32(3, offset)')
      call put(3, 'call message%bool(4, result%rows() > limit)')
      call put(3, 'call response%bytes(CONTENT_PROTO, message%contents())')
      call put(2, 'else')
      call put(3, "items = ''")
      call put(3, 'do i = 1, min(result%rows(), limit)')
      call put(4, 'call load_row(result, i, row)')
      call put(4, "if (i > 1) items = items//','")
      call put(4, 'items = items//row_connect_json(row)')
      call put(3, 'end do')
      call put(3, "call response%bytes(CONTENT_JSON, '{""items"":['//items//'],""limit"":'//to_text(limit)// "// &
               "',""offset"":'//to_text(offset)// "// &
               "',""has_more"":'//trim(merge('true ', 'false', result%rows() > limit))//'}')")
      call put(2, 'end if')
      call put(1, 'end subroutine connect_list')
      call blank()
    end subroutine put_connect_list

    subroutine put_connect_get()
      character(len=64) :: names(1), kinds(1)
      integer :: numbers(1)
      character(len=:), allocatable :: key_name

      key_name = entity%table%columns(entity%key)%name
      names(1) = key_name
      kinds(1) = request_kind(entity%table%columns(entity%key)%kind)
      numbers(1) = 1
      call put(1, '!> Connect `Get`: el mismo `find_row` del REST. La clave llega en el mensaje.')
      call put(1, 'subroutine connect_get(request, response)')
      call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put_message_fields(names, numbers, kinds, 1)
      call put(2, 'type(request_t) :: inner')
      call put(2, 'type(pair_list_t) :: values')
      call put(2, 'type(error_t), allocatable :: error')
      call put(2, 'type('//name//'_row_t) :: row')
      call put_key('key')
      call put(2, 'logical :: binary')
      call blank()
      call put(2, 'call connect_decode(request, field_names, field_numbers, field_kinds, values, binary, error)')
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, 'inner = request')
      call put(3, "if (values%has('"//key_name//"')) call inner%params%add('id', values%get('"//key_name//"'))")
      call put(3, 'call read_key(inner, key, error)')
      call put(2, 'end if')
      call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call connect_fail(request, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
      call put(2, 'call connect_reply(response, binary, row)')
      call put(1, 'end subroutine connect_get')
      call blank()
    end subroutine put_connect_get

    !> La fila en los dos formatos de Connect: protobuf binario y proto3-JSON.
    subroutine put_connect_codecs()
      integer :: i

      call put(1, '!> La fila como mensaje protobuf. Un campo sin asignar (NULL) no se escribe.')
      call put(1, 'function row_proto(row) result(bytes)')
      call put(2, 'type('//name//'_row_t), intent(in) :: row')
      call put(2, 'character(len=:), allocatable :: bytes')
      call put(2, 'type(pb_writer_t) :: message')
      call blank()
      do i = 1, columns
        if (.not. known(i) .or. entity%hidden(i)) cycle
        call put(2, 'if (allocated(row%'//component(entity%table%columns(i)%name)//')) call message%'// &
                 proto_kind(entity%table%columns(i)%kind)//'('//number_text(entity%table%columns(i)%field)//', row%'// &
                 component(entity%table%columns(i)%name)//')')
      end do
      call put(2, 'bytes = message%contents()')
      call put(1, 'end function row_proto')
      call blank()
      call put(1, '!> La fila como proto3-JSON: los enteros de 64 bits van como texto y lo que es NULL se omite.')
      call put(1, 'function row_connect_json(row) result(json)')
      call put(2, 'type('//name//'_row_t), intent(in) :: row')
      call put(2, 'character(len=:), allocatable :: json')
      call blank()
      call put(2, "json = ''")
      do i = 1, columns
        if (.not. known(i) .or. entity%hidden(i)) cycle
        call put(2, "call connect_add(json, '"//entity%table%columns(i)%name//"', row%"// &
                 component(entity%table%columns(i)%name)//')')
      end do
      call put(2, "json = '{'//json//'}'")
      call put(1, 'end function row_connect_json')
      call blank()
    end subroutine put_connect_codecs

    !> La respuesta de una llamada que devuelve una fila: la misma en binario o en proto3-JSON.
    subroutine put_connect_reply()
      call put(1, 'subroutine connect_reply(response, binary, row)')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put(2, 'logical, intent(in) :: binary')
      call put(2, 'type('//name//'_row_t), intent(in) :: row')
      call put(2, 'if (binary) then')
      call put(3, 'call response%bytes(CONTENT_PROTO, row_proto(row))')
      call put(2, 'else')
      call put(3, 'call response%bytes(CONTENT_JSON, row_connect_json(row))')
      call put(2, 'end if')
      call put(1, 'end subroutine connect_reply')
      call blank()
    end subroutine put_connect_reply

    !> Falla una llamada: responde el error en el formato de Connect y termina.
    subroutine put_connect_failure()
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call connect_fail(incoming, response, error)')
      call put(3, 'return')
      call put(2, 'end if')
    end subroutine put_connect_failure

    !> Los campos de entrada de un alta o un cambio: las columnas escribibles, con el número de campo de la fila.
    subroutine put_input_fields(with_clear)
      logical, intent(in) :: with_clear
      character(len=64) :: names(columns + 1), kinds(columns + 1)
      integer :: numbers(columns + 1), total, i

      total = 0
      do i = 1, columns
        if (.not. writable(i)) cycle
        total = total + 1
        names(total) = entity%table%columns(i)%name
        kinds(total) = proto_kind(entity%table%columns(i)%kind)
        numbers(total) = entity%table%columns(i)%field
      end do
      if (with_clear) then
        total = total + 1
        names(total) = 'clear_fields'
        kinds(total) = 'strings'
        numbers(total) = CLEAR_FIELDS_NUMBER
      end if
      call put_message_fields(names, numbers, kinds, total)
    end subroutine put_input_fields

    !> La clave de una petición de Update o Delete, en tablas aparte (la clave no es un campo del cuerpo REST).
    subroutine put_key_fields(number)
      integer, intent(in) :: number
      character(len=64) :: names(1), kinds(1)
      integer :: numbers(1)

      names(1) = entity%table%columns(entity%key)%name
      kinds(1) = request_kind(entity%table%columns(entity%key)%kind)
      numbers(1) = number
      call put_message_fields(names, numbers, kinds, 1, 'key_')
    end subroutine put_key_fields

    subroutine put_connect_create()
      call put(1, '!> Connect `Create`: el mensaje entra por el mismo `read_row` e `insert_row` del REST.')
      call put(1, 'subroutine connect_create(incoming, response)')
      call put(2, 'type(request_t), intent(in) :: incoming')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put_input_fields(.false.)
      call put(2, 'type(request_t) :: request')
      call put(2, 'type(error_t), allocatable :: error')
      call put(2, 'type(json_t) :: body')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'logical :: seen('//seen_size()//'), binary')
      call put(2, 'character(len=:), allocatable :: id, rest')
      call blank()
      call put(2, 'call connect_rest_body(incoming, field_names, field_numbers, field_kinds, rest, binary, error)')
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, "request = connect_inner_request(incoming, 'POST', rest)")
      call put(3, "call read_object(request, '"//writable_names()//"', body, error)")
      call put(2, 'end if')
      call put(2, 'if (.not. allocated(error)) call read_row(body, row, seen, '//creating_for(.false., '.true.')//'error)')
      call put(2, 'if (.not. allocated(error)) call insert_row('//request_for(HOOK_CREATE)//'row, seen, id, error)')
      call put_connect_failure()
      call put(2, 'call connect_reply(response, binary, row)')
      call put(1, 'end subroutine connect_create')
      call blank()
    end subroutine put_connect_create

    subroutine put_connect_update()
      call put(1, '!> Connect `Update`: lo que llega se cambia; `clear_fields` (o un null) deja un campo en NULL.')
      call put(1, 'subroutine connect_update(incoming, response)')
      call put(2, 'type(request_t), intent(in) :: incoming')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put_input_fields(.true.)
      call put_key_fields(entity%table%columns(entity%key)%field)
      call put(2, 'type(request_t) :: request')
      call put(2, 'type(pair_list_t) :: values')
      call put(2, 'type(error_t), allocatable :: error')
      call put(2, 'type(json_t) :: body')
      call put(2, 'type('//name//'_row_t) :: input, row')
      call put(2, 'logical :: seen('//seen_size()//'), binary')
      call put(2, 'character(len=:), allocatable :: rest')
      call put_key('key')
      call blank()
      call put(2, 'call connect_decode(incoming, key_names, key_numbers, key_kinds, values, binary, error)')
      call put(2, 'if (.not. allocated(error)) call connect_rest_body(incoming, field_names, field_numbers, field_kinds, rest, &')
      call put(3, 'binary, error)')
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, "request = connect_inner_request(incoming, 'PATCH', rest, values%get('"// &
               entity%table%columns(entity%key)%name//"'))")
      call put(3, 'call read_key(request, key, error)')
      call put(2, 'end if')
      call put(2, "if (.not. allocated(error)) call read_object(request, '"//writable_names()//"', body, error)")
      call put(2, 'if (.not. allocated(error)) call read_row(body, input, seen, '//creating_for(.false., '.false.')//'error)')
      call put(2, 'if (.not. allocated(error)) call change_row('//request_for(HOOK_UPDATE)//'key, input, seen, row, error)')
      call put_connect_failure()
      call put(2, 'call connect_reply(response, binary, row)')
      call put(1, 'end subroutine connect_update')
      call blank()
    end subroutine put_connect_update

    subroutine put_connect_delete()
      call put(1, '!> Connect `Delete`: la clave llega en el mensaje; la respuesta es un mensaje vacío.')
      call put(1, 'subroutine connect_delete(incoming, response)')
      call put(2, 'type(request_t), intent(in) :: incoming')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put_key_fields(1)
      call put(2, 'type(request_t) :: request')
      call put(2, 'type(pair_list_t) :: values')
      call put(2, 'type(error_t), allocatable :: error')
      call put_key('key')
      call put(2, 'logical :: binary')
      call blank()
      call put(2, 'call connect_decode(incoming, key_names, key_numbers, key_kinds, values, binary, error)')
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, "request = connect_inner_request(incoming, 'DELETE', '', values%get('"// &
               entity%table%columns(entity%key)%name//"'))")
      call put(3, 'call read_key(request, key, error)')
      call put(2, 'end if')
      call put(2, 'if (.not. allocated(error)) call remove_row('//request_for(HOOK_DELETE)//'key, error)')
      call put_connect_failure()
      call put(2, 'if (binary) then')
      call put(3, "call response%bytes(CONTENT_PROTO, '')")
      call put(2, 'else')
      call put(3, "call response%bytes(CONTENT_JSON, '{}')")
      call put(2, 'end if')
      call put(1, 'end subroutine connect_delete')
      call blank()
    end subroutine put_connect_delete

    subroutine put_connect()
      if (lists) call put_connect_list()
      if (shows) call put_connect_get()
      if (creates) call put_connect_create()
      if (updates) call put_connect_update()
      if (deletes) call put_connect_delete()
      if (shows .or. creates .or. updates) call put_connect_reply()
      if (lists .or. shows .or. creates .or. updates) call put_connect_codecs()
    end subroutine put_connect

    subroutine put_show()
      call put_handler('show_row')
      call put(2, 'type('//name//'_row_t) :: row')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put_api_failure()
      call put(2, 'call response%json(row_json(row))')
      call put(1, 'end subroutine show_row')
      call blank()
    end subroutine put_show

    function seen_size() result(text)
      character(len=:), allocatable :: text
      text = number_text(max(writable_total(), 1))
    end function seen_size

    function writable_names() result(names)
      character(len=:), allocatable :: names
      integer :: i
      names = ''
      do i = 1, columns
        if (.not. writable(i)) cycle
        if (len(names) > 0) names = names//' '
        names = names//entity%table%columns(i)%name
      end do
    end function writable_names

    subroutine put_create()
      call put_handler('create_row')
      call put(2, 'type(json_t) :: body')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'logical :: seen('//seen_size()//')')
      call put(2, 'character(len=:), allocatable :: id')
      call blank()
      call put(2, "call read_object(request, '"//writable_names()//"', body, error)")
      call put(2, 'call read_row(body, row, seen, '//creating_for(.false., '.true.')//'error)')
      call put(2, 'if (.not. allocated(error)) call insert_row('//request_for(HOOK_CREATE)//'row, seen, id, error)')
      call put_api_failure()
      call put(2, "call response%add_header('Location', '"//entity%path//"/'//id)")
      call put(2, 'call response%json(row_json(row), 201)')
      call put(1, 'end subroutine create_row')
      call blank()
    end subroutine put_create

    subroutine put_update()
      call put(1, '!> Solo cambia los campos que llegan; un null los deja en NULL.')
      call put_handler('update_row')
      call put(2, 'type(json_t) :: body')
      call put(2, 'type('//name//'_row_t) :: input, row')
      call put(2, 'logical :: seen('//seen_size()//')')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, "call read_object(request, '"//writable_names()//"', body, error)")
      call put(2, 'call read_row(body, input, seen, '//creating_for(.false., '.false.')//'error)')
      call put(2, 'if (.not. allocated(error)) call change_row('//request_for(HOOK_UPDATE)//'key, input, seen, row, error)')
      call put_api_failure()
      call put(2, 'call response%json(row_json(row))')
      call put(1, 'end subroutine update_row')
      call blank()
    end subroutine put_update

    subroutine put_delete()
      call put_handler('delete_row')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, 'if (.not. allocated(error)) call remove_row('//request_for(HOOK_DELETE)//'key, error)')
      call put_api_failure()
      call put(2, 'response%status = 204')
      call put(1, 'end subroutine delete_row')
      call blank()
    end subroutine put_delete

    !> Las rutinas de guardado reciben la petición solo si la auditoría o un gancho la usan.
    function request_for(hook) result(text)
      integer, intent(in) :: hook
      character(len=:), allocatable :: text
      text = ''
      if (entity%audited .or. entity%hooks(hook)) text = 'request, '
    end function request_for

    !> ¿Hay campos escribibles obligatorios con (`has_default`) o sin valor por defecto?
    logical function any_required(has_default)
      logical, intent(in) :: has_default
      integer :: i
      any_required = .false.
      do i = 1, columns
        if (.not. writable(i) .or. .not. entity%table%columns(i)%not_null) cycle
        if (entity%table%columns(i)%has_default .eqv. has_default) any_required = .true.
      end do
    end function any_required

    !> Argumento `creating` de las rutinas de lectura, si la entidad lo necesita.
    function creating_for(has_default, value) result(text)
      logical, intent(in) :: has_default
      character(len=*), intent(in) :: value
      character(len=:), allocatable :: text
      text = ''
      if (any_required(has_default)) text = value//', '
    end function creating_for

    !> Sin transacción propia no hay nada antes que pueda fallar: `error` llega limpio.
    subroutine put_begin()
      if (transactional) call put(2, 'call db_begin(error)')
    end subroutine put_begin

    subroutine put_insert()
      integer :: i, n
      character(len=:), allocatable :: field, condition
      call put(1, '!> Guarda una fila nueva, con sus reglas. `row` vuelve como quedó en la base.')
      call put(1, 'subroutine insert_row('//request_for(HOOK_CREATE)//'row, seen, id, error)')
      if (len(request_for(HOOK_CREATE)) > 0) call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      call put(2, 'logical, intent(in) :: seen(:)')
      call put(2, 'character(len=:), allocatable, intent(out) :: id')
      call put(2, 'type(error_t), allocatable, intent(inout) :: error')
      call put(2, 'type(changes_t) :: changes')
      call put(2, 'type(result_t) :: result')
      call blank()
      call put(2, "id = ''")
      call put_begin()
      if (entity%hooks(HOOK_CREATE)) call put(2, 'if (.not. allocated(error)) call '//name// &
                                              '_before_create(request, row, error)')
      if (entity%hooks(HOOK_VALIDATE)) call put(2, 'if (.not. allocated(error)) call '//name//'_validate(row, error)')
      call put_undo()
      n = 0
      do i = 1, columns
        field = component(entity%table%columns(i)%name)
        if (writable(i)) then
          n = n + 1
          condition = 'seen('//number_text(n)//')'
          if (entity%hooks(HOOK_CREATE)) condition = condition//' .or. allocated(row%'//field//')'
        else if (hook_only(i) .and. entity%hooks(HOOK_CREATE)) then
          condition = 'allocated(row%'//field//')'
        else
          cycle
        end if
        call put(2, 'if ('//condition//') call set_value(changes, '//name//'%'//field//', row%'//field//')')
      end do
      call put(2, 'if (changes%count() == 0) then')
      call put(3, "call fail(error, 'entity.invalid', 'No hay ningún campo que guardar')")
      call put(2, 'else')
      call put(3, 'call db_insert('//name//', changes, error, returning='//name//'%'//key//', result=result)')
      call put(2, 'end if')
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, "id = result%as_text(1, '"//entity%table%columns(entity%key)%name//"')")
      call put(3, 'call find_row(result%'//key_reader()//"(1, '"//entity%table%columns(entity%key)%name//"'), row, error)")
      call put(2, 'end if')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_commit(error)')
      call put_undo()
      if (entity%audited) call put_audit('creado', 'id')
      call put(1, 'end subroutine insert_row')
      call blank()
    end subroutine put_insert

    function key_reader() result(reader)
      character(len=:), allocatable :: reader
      select case (entity%table%columns(entity%key)%kind)
      case ('int'); reader = 'as_int'
      case ('int64'); reader = 'as_int64'
      case default; reader = 'as_text'
      end select
    end function key_reader

    subroutine put_audit(action, id)
      character(len=*), intent(in) :: action, id
      call put(2, "call audit(request, '"//name//'.'//action//"', '"//name//"', "//id//')')
    end subroutine put_audit

    subroutine put_key_argument()
      if (key_kind == 'character(len=:)') then
        call put(2, 'character(len=*), intent(in) :: key')
      else
        call put(2, key_kind//', intent(in) :: key')
      end if
    end subroutine put_key_argument

    subroutine put_change()
      integer :: i, n
      character(len=:), allocatable :: field
      call put(1, '!> Aplica a la fila los campos vistos de `input`, con sus reglas.')
      call put(1, '!> `row` vuelve como quedó en la base.')
      call put(1, 'subroutine change_row('//request_for(HOOK_UPDATE)//'key, input, seen, row, error)')
      if (len(request_for(HOOK_UPDATE)) > 0) call put(2, 'type(request_t), intent(in) :: request')
      call put_key_argument()
      call put(2, 'type('//name//'_row_t), intent(inout) :: input')
      call put(2, 'logical, intent(in) :: seen(:)')
      call put(2, 'type('//name//'_row_t), intent(out) :: row')
      call put(2, 'type(error_t), allocatable, intent(inout) :: error')
      call put(2, 'type(changes_t) :: changes')
      call put(2, 'integer :: affected')
      call blank()
      call put_begin()
      call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put_undo()
      n = 0
      do i = 1, columns
        if (.not. writable(i)) cycle
        n = n + 1
        field = component(entity%table%columns(i)%name)
        call put(2, 'if (seen('//number_text(n)//')) call move_alloc(input%'//field//', row%'//field//')')
      end do
      if (entity%hooks(HOOK_UPDATE)) call put(2, 'call '//name//'_before_update(request, row, error)')
      if (entity%hooks(HOOK_VALIDATE)) call put(2, 'if (.not. allocated(error)) call '//name//'_validate(row, error)')
      if (entity%hooks(HOOK_UPDATE) .or. entity%hooks(HOOK_VALIDATE)) call put_undo()
      n = 0
      do i = 1, columns
        field = component(entity%table%columns(i)%name)
        if (writable(i)) then
          n = n + 1
          call put(2, 'if (seen('//number_text(n)//')) call set_value(changes, '//name//'%'//field//', row%'//field//')')
        else if (hook_only(i) .and. entity%hooks(HOOK_UPDATE)) then
          call put(2, 'call set_value(changes, '//name//'%'//field//', row%'//field//')')
        end if
      end do
      call put(2, 'if (changes%count() > 0) then')
      call put(3, 'call db_update('//name//', changes, '//name//'%'//key//' == key, error, affected)')
      call put(3, 'if (.not. allocated(error) .and. affected == 0) then')
      call put(4, "call fail(error, 'entity.not_found', 'El recurso no existe')")
      call put(3, 'end if')
      call put(3, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put(2, 'end if')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_commit(error)')
      call put_undo()
      if (entity%audited) then
        call put(2, 'if (changes%count() > 0) then')
        call put(3, "call audit(request, '"//name//".modificado', '"//name//"', request%param('id'))")
        call put(2, 'end if')
      end if
      call put(1, 'end subroutine change_row')
      call blank()
    end subroutine put_change

    subroutine put_remove()
      call put(1, 'subroutine remove_row('//request_for(HOOK_DELETE)//'key, error)')
      if (len(request_for(HOOK_DELETE)) > 0) call put(2, 'type(request_t), intent(in) :: request')
      call put_key_argument()
      call put(2, 'type(error_t), allocatable, intent(inout) :: error')
      if (entity%hooks(HOOK_DELETE)) call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'integer :: affected')
      call blank()
      call put_begin()
      if (entity%hooks(HOOK_DELETE)) then
        call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
        call put(2, 'if (.not. allocated(error)) call '//name//'_before_delete(request, row, error)')
      end if
      call put(2, 'if (.not. allocated(error)) then')
      call put(3, 'call db_delete('//name//', '//name//'%'//key//' == key, error, affected)')
      call put(3, 'if (.not. allocated(error) .and. affected == 0) then')
      call put(4, "call fail(error, 'entity.not_found', 'El recurso no existe')")
      call put(3, 'end if')
      call put(2, 'end if')
      if (transactional) call put(2, 'if (.not. allocated(error)) call db_commit(error)')
      call put_undo()
      if (entity%audited) call put_audit('borrado', "request%param('id')")
      call put(1, 'end subroutine remove_row')
      call blank()
    end subroutine put_remove

    ! ---- Páginas ----

    integer function references()
      integer :: i
      references = 0
      do i = 1, columns
        if (allocated(entity%reference_label(i)%text)) references = references + 1
      end do
    end function references

    !> Número de la referencia de una columna: options1, options2... El nombre de la columna no cabría.
    function reference_number(column) result(text)
      integer, intent(in) :: column
      character(len=:), allocatable :: text
      integer :: i, n
      n = 0
      do i = 1, column
        if (allocated(entity%reference_label(i)%text)) n = n + 1
      end do
      text = number_text(n)
    end function reference_number

    !> Condición para mostrar el enlace a una operación; vacía si es pública.
    function allowed(operation) result(condition)
      integer, intent(in) :: operation
      character(len=:), allocatable :: condition
      condition = ''
      associate (access => entity%operations(operation)%access)
        if (index(access, 'AUTHENTICATED') > 0) then
          condition = 'current_user_id(request) > 0'
        else if (len(access) > 0) then
          condition = 'has_permission(request, '//access(len('permission=') + 1:)//')'
        end if
      end associate
    end function allowed

    !> Solo las operaciones con enlace propio (create, update, delete) comprueban su acceso en la página.
    logical function may_need(function_name)
      character(len=*), intent(in) :: function_name
      integer :: operation
      may_need = .false.
      do operation = OP_CREATE, OP_DELETE
        if (.not. entity%operations(operation)%declared) cycle
        if (index(allowed(operation), function_name) == 1) may_need = .true.
      end do
    end function may_need

    subroutine put_if(level, condition, statement)
      integer, intent(in) :: level
      character(len=*), intent(in) :: condition, statement
      if (len(condition) > 0) then
        call put(level, 'if ('//condition//') '//statement)
      else
        call put(level, statement)
      end if
    end subroutine put_if

    function title() result(text)
      character(len=:), allocatable :: text
      text = humanize(name)
      if (allocated(entity%title)) text = entity%title
    end function title

    function label(i) result(text)
      integer, intent(in) :: i
      character(len=:), allocatable :: text
      text = entity%table%columns(i)%name
      if (allocated(entity%reference_label(i)%text) .and. len(text) > 3) then
        if (text(len(text) - 2:) == '_id') text = text(:len(text) - 3)
      end if
      text = humanize(text)
      if (allocated(entity%labels(i)%text)) text = entity%labels(i)%text
    end function label

    function control_kind(i) result(kind)
      integer, intent(in) :: i
      character(len=:), allocatable :: kind
      kind = entity%table%columns(i)%kind
      select case (kind)
      case ('text'); if (entity%table%columns(i)%max_length == 0) kind = 'long'
      case ('int64'); kind = 'int'
      case ('uuid'); kind = 'text'
      case ('timestamp')
        kind = 'datetime'
        if (index(entity%table%columns(i)%sql_type, 'timestamptz') == 1) kind = 'text'  ! el control no tiene zona
      end select
    end function control_kind

    subroutine put_option_variables()
      integer :: i
      do i = 1, references()
        call put(2, 'type(pair_list_t) :: options'//number_text(i))
        call put(2, 'logical :: complete'//number_text(i))
      end do
    end subroutine put_option_variables

    subroutine put_load_options()
      integer :: i
      character(len=:), allocatable :: reference
      do i = 1, columns
        if (.not. allocated(entity%reference_label(i)%text)) cycle
        reference = entity%table%columns(i)%reference
        call put(2, "call load_options('"//reference(:index(reference, '.') - 1)//"', '"// &
                 reference(index(reference, '.') + 1:)//"', '"//entity%reference_label(i)%text//"', options"// &
                 reference_number(i)//', complete'//reference_number(i)//', error)')
      end do
    end subroutine put_load_options

    !> Argumentos finales de un control: su tipo y, si es una referencia, sus opciones.
    function control_arguments(i) result(text)
      integer, intent(in) :: i
      character(len=:), allocatable :: text
      if (allocated(entity%reference_label(i)%text)) then
        text = "trim(merge('choice', '"//padded(control_kind(i))//"', complete"//reference_number(i)//'))'
      else
        text = "'"//control_kind(i)//"'"
      end if
    end function control_arguments

    function padded(kind) result(text)
      character(len=*), intent(in) :: kind
      character(len=6) :: text
      text = kind
    end function padded

    subroutine put_pages()
      integer :: i, n
      integer :: order(size(entity%table%columns))
      character(len=:), allocatable :: heads, links

      n = entity%shown_count
      order = entity%shown
      if (n == 0) then
        do i = 1, columns
          if (.not. known(i) .or. entity%hidden(i)) cycle
          n = n + 1
          order(n) = i
        end do
      end if

      call put_handler('list_page')
      call put(2, 'type(result_t) :: result')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'type(pair_list_t) :: values')
      call put_option_variables()
      call put(2, 'character(len=:), allocatable :: html, items, message')
      call put(2, 'integer :: limit, offset, status, i')
      call blank()
      call put(2, 'call fetch_rows(request, result, limit, offset, error)')
      call put_load_options()
      call put(2, 'status = 200')
      call put(2, "message = ''")
      call put(2, 'if (allocated(error)) call error_response(request, error, status, message)')
      call put(2, 'html = action_notice(request)//notice_html(message, .false.)')
      if (creates) call put_if(2, allowed(OP_CREATE), "html = html//'<p>'//link_to('"//entity%pages//"/nuevo', 'Nuevo')//'</p>'")
      if (any(entity%filtered) .or. any(entity%searched)) then
        call put(2, "html = html//'<form method=""get"" action="""//entity%pages//""" class=""grid filters"">'")
        if (any(entity%searched)) call put(2, "html = html//filter_field(request, 'q', 'Buscar', 'text')")
        do i = 1, columns
          if (.not. entity%filtered(i)) cycle
          if (allocated(entity%reference_label(i)%text)) then
            call put(2, "html = html//filter_field(request, '"//entity%table%columns(i)%name//"', '"//label(i)//"', "// &
                     control_arguments(i)//', options'//reference_number(i)//')')
          else
            call put(2, "html = html//filter_field(request, '"//entity%table%columns(i)%name//"', '"//label(i)//"', "// &
                     control_arguments(i)//')')
          end if
        end do
        call put(2, "html = html//'<button class=""plain"">Filtrar</button></form>'")
      end if
      call put(2, 'if (status == 200) then')
      call put(3, "items = ''")
      call put(3, 'do i = 1, min(result%rows(), limit)')
      call put(4, 'call load_row(result, i, row)')
      call put(4, 'values = row_values(row)')
      call put(4, "items = items//'<tr>'")
      heads = ''
      do i = 1, n
        heads = heads//'<th>'//escaped(label(order(i)))//'</th>'
        if (allocated(entity%reference_label(order(i))%text)) then
          call put(4, 'items = items//option_cell(options'//reference_number(order(i))//", values, '"// &
                   entity%table%columns(order(i))%name//"')")
        else
          call put(4, 'items = items//cell(row%'//component(entity%table%columns(order(i))%name)//')')
        end if
      end do
      links = entity%table%columns(entity%key)%name
      if (updates .or. deletes) then
        call put(4, "items = items//'<td>'")
        if (updates) call put_if(4, allowed(OP_UPDATE), "items = items//link_to('"//entity%pages//"/'//values%get('"//links// &
                                 "'), 'Editar')//' '")
        if (deletes) call put_if(4, allowed(OP_DELETE), "items = items//link_to('"//entity%pages//"/'//values%get('"//links// &
                                 "')//'/borrar', 'Borrar')")
        call put(4, "items = items//'</td>'")
        heads = heads//'<th></th>'
      end if
      call put(4, "items = items//'</tr>'")
      call put(3, 'end do')
      call put(3, 'if (result%rows() == 0) then')
      call put(4, "html = html//'<p>No hay registros.</p>'")
      call put(3, 'else')
      call put(4, "html = html//'<div class=""scroll""><table><thead><tr>'")
      do while (len(heads) > 0)
        i = index(heads, '</th>') + 4
        call put(4, "html = html//'"//heads(:i)//"'")
        heads = heads(i + 1:)
      end do
      call put(4, "html = html//'</tr></thead><tbody>'//items//'</tbody></table></div>'")
      call put(3, 'end if')
      call put(3, "html = html//pager(request, '"//entity%pages//"', limit, offset, result%rows() > limit)")
      call put(2, 'end if')
      call put(2, "call entity_page(request, response, '"//title()//"', html, status)")
      call put(1, 'end subroutine list_page')
      call blank()

      if (creates) call put_new()
      if (updates) call put_edit()
      if (deletes) call put_delete_pages()
      if (writes) call put_form()
      call put_values()
    end subroutine put_pages

    subroutine put_new()
      call put(1, 'subroutine new_page(request, response)')
      call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put(2, 'type(pair_list_t) :: values')
      call put(2, "call show_form(request, response, values, .true., '', 200)")
      call put(1, 'end subroutine new_page')
      call blank()
      call put_handler('new_submit')
      call put(2, 'type(pair_list_t) :: form')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'logical :: seen('//seen_size()//')')
      call put(2, 'character(len=:), allocatable :: id, message')
      call put(2, 'integer :: status')
      call blank()
      call put(2, 'call read_entity_form(request, form, error)')
      call put(2, 'call read_form_row(form, row, seen, '//creating_for(.true., '.true.')//'error)')
      call put(2, 'if (.not. allocated(error)) call insert_row('//request_for(HOOK_CREATE)//'row, seen, id, error)')
      call put(2, 'if (allocated(error)) then')
      call put(3, 'call error_response(request, error, status, message)')
      call put(3, 'call show_form(request, response, form, .true., message, status)')
      call put(3, 'return')
      call put(2, 'end if')
      call put(2, "call response%redirect('"//entity%pages//"?aviso=creado')")
      call put(1, 'end subroutine new_submit')
      call blank()
    end subroutine put_new

    subroutine put_edit()
      call put_handler('edit_page')
      call put(2, 'type('//name//'_row_t) :: row')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put_page_failure()
      call put(2, "call show_form(request, response, row_values(row), .false., '', 200)")
      call put(1, 'end subroutine edit_page')
      call blank()
      call put_handler('edit_submit')
      call put(2, 'type(pair_list_t) :: form')
      call put(2, 'type('//name//'_row_t) :: input, row')
      call put(2, 'logical :: seen('//seen_size()//')')
      call put(2, 'character(len=:), allocatable :: message')
      call put(2, 'integer :: status')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, 'call read_entity_form(request, form, error)')
      call put(2, 'call read_form_row(form, input, seen, '//creating_for(.true., '.false.')//'error)')
      call put(2, 'if (.not. allocated(error)) call change_row('//request_for(HOOK_UPDATE)//'key, input, seen, row, error)')
      call put(2, 'if (allocated(error)) then')
      call put(3, "if (error%code == 'entity.not_found') then")
      call put(4, "call entity_error_page(request, response, '"//title()//"', '"//entity%pages//"', error)")
      call put(4, 'return')
      call put(3, 'end if')
      call put(3, 'call error_response(request, error, status, message)')
      call put(3, 'call show_form(request, response, form, .false., message, status)')
      call put(3, 'return')
      call put(2, 'end if')
      call put(2, "call response%redirect('"//entity%pages//"?aviso=guardado')")
      call put(1, 'end subroutine edit_submit')
      call blank()
    end subroutine put_edit

    subroutine put_page_failure()
      call put(2, 'if (allocated(error)) then')
      call put(3, "call entity_error_page(request, response, '"//title()//"', '"//entity%pages//"', error)")
      call put(3, 'return')
      call put(2, 'end if')
    end subroutine put_page_failure

    subroutine put_delete_pages()
      integer :: i, described
      call put(1, '!> Pide confirmación: un enlace nunca borra.')
      call put_handler('delete_page')
      call put(2, 'type('//name//'_row_t) :: row')
      call put(2, 'type(pair_list_t) :: values')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, 'if (.not. allocated(error)) call find_row(key, row, error)')
      call put_page_failure()
      call put(2, 'values = row_values(row)')
      ! Para reconocer la fila: su primer texto visible, o la clave si no tiene.
      described = entity%key
      do i = columns, 1, -1
        if (entity%table%columns(i)%kind == 'text' .and. .not. entity%hidden(i)) described = i
      end do
      call put(2, "call entity_page(request, response, '"//title()//"', "// &
               "'<p>¿Borrar este registro? No se puede deshacer.</p>'// "// &
               "static_field(values, '"//entity%table%columns(described)%name//"', '"//label(described)//"')// "// &
               "entity_form(request, '"//entity%pages//"/'//request%param('id')//'/borrar', '', 'Borrar')// "// &
               "'<p>'//link_to('"//entity%pages//"', 'Cancelar')//'</p>')")
      call put(1, 'end subroutine delete_page')
      call blank()
      call put_handler('delete_submit')
      call put_key('key')
      call blank()
      call put(2, 'call read_key(request, key, error)')
      call put(2, 'if (.not. allocated(error)) call remove_row('//request_for(HOOK_DELETE)//'key, error)')
      call put_page_failure()
      call put(2, "call response%redirect('"//entity%pages//"?aviso=borrado')")
      call put(1, 'end subroutine delete_submit')
      call blank()
    end subroutine put_delete_pages

    subroutine put_form()
      integer :: i, n
      character(len=:), allocatable :: text, required
      call put(1, 'subroutine show_form(request, response, values, creating, message, status)')
      call put(2, 'type(request_t), intent(in) :: request')
      call put(2, 'type(response_t), intent(inout) :: response')
      call put(2, 'type(pair_list_t), intent(in) :: values')
      call put(2, 'logical, intent(in) :: creating')
      call put(2, 'character(len=*), intent(in) :: message')
      call put(2, 'integer, intent(in) :: status')
      if (references() > 0) call put(2, 'type(error_t), allocatable :: error')
      call put_option_variables()
      call put(2, 'character(len=:), allocatable :: html')
      call blank()
      if (references() > 0) then
        call put_load_options()
        call put_page_failure()
      end if
      call put(2, "html = ''")
      do i = 1, columns
        if (.not. writable(i)) cycle
        text = "html = html//input_field(values, '"//entity%table%columns(i)%name//"', '"//label(i)//"', "//control_arguments(i)
        if (entity%table%columns(i)%not_null) then
          required = '.true.'
          if (entity%table%columns(i)%has_default) required = '.not. creating'
          text = text//', required='//required
        end if
        if (entity%table%columns(i)%max_length > 0) text = text//', max_length='//number_text(entity%table%columns(i)%max_length)
        if (allocated(entity%reference_label(i)%text)) text = text//', options=options'//reference_number(i)
        call put(2, text//')')
      end do
      call put(2, 'if (creating) then')
      call put(3, "html = entity_form(request, '"//entity%pages//"/nuevo', html, 'Crear')")
      call put(2, 'else')
      call put(3, "html = entity_form(request, '"//entity%pages//"/'//request%param('id'), html, 'Guardar')")
      do i = 1, columns
        if (.not. known(i) .or. writable(i) .or. entity%hidden(i)) cycle
        call put(3, "html = html//static_field(values, '"//entity%table%columns(i)%name//"', '"//label(i)//"')")
      end do
      if (deletes) call put_if(3, allowed(OP_DELETE), "html = html//'<p>'//link_to('"//entity%pages// &
                               "/'//request%param('id')//'/borrar', 'Borrar')//'</p>'")
      call put(2, 'end if')
      call put(2, "html = notice_html(message, .false.)//html//'<p>'//link_to('"//entity%pages//"', 'Volver a la lista')//'</p>'")
      call put(2, "call entity_page(request, response, '"//title()//"', html, status)")
      call put(1, 'end subroutine show_form')
      call blank()

      call put(1, '!> Como read_row, desde un formulario HTML: vacío es NULL.')
      call put(1, 'subroutine read_form_row(form, row, seen, '//creating_for(.true., 'creating')//'error)')
      call put(2, 'type(pair_list_t), intent(in) :: form')
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      call put(2, 'logical, intent(out) :: seen(:)')
      if (any_required(.true.)) call put(2, 'logical, intent(in) :: creating')
      call put(2, 'type(error_t), allocatable, intent(inout) :: error')
      call put(2, 'seen = .false.')
      n = 0
      do i = 1, columns
        if (.not. writable(i)) cycle
        n = n + 1
        text = "call form_field(form, '"//entity%table%columns(i)%name//"', '"//label(i)//"', row%"// &
               component(entity%table%columns(i)%name)//', seen('//number_text(n)//'), error, not_null='
        if (entity%table%columns(i)%not_null) then
          text = text//'.true., optional='
        else
          text = text//'.false., optional='
        end if
        if (entity%table%columns(i)%has_default) then
          text = text//'creating'
        else
          text = text//'.false.'
        end if
        if (entity%table%columns(i)%max_length > 0) text = text//', max_length='//number_text(entity%table%columns(i)%max_length)
        call put(2, text//')')
      end do
      call put(1, 'end subroutine read_form_row')
      call blank()
    end subroutine put_form

    subroutine put_values()
      integer :: i
      call put(1, '!> Los campos visibles de la fila como textos, para mostrarlos o editarlos.')
      call put(1, 'function row_values(row) result(values)')
      call put(2, 'type('//name//'_row_t), intent(in) :: row')
      call put(2, 'type(pair_list_t) :: values')
      do i = 1, columns
        if (.not. known(i) .or. entity%hidden(i)) cycle
        call put(2, "call form_value(values, '"//entity%table%columns(i)%name//"', row%"// &
                 component(entity%table%columns(i)%name)//')')
      end do
      call put(1, 'end function row_values')
      call blank()
    end subroutine put_values

    subroutine put_read_row()
      integer :: i, n
      character(len=:), allocatable :: text
      call put(1, '!> Lee los campos que el cliente puede escribir. Al crear exige los obligatorios.')
      call put(1, 'subroutine read_row(body, row, seen, '//creating_for(.false., 'creating')//'error)')
      call put(2, 'type(json_t), intent(in) :: body')
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      call put(2, 'logical, intent(out) :: seen(:)')
      if (any_required(.false.)) call put(2, 'logical, intent(in) :: creating')
      call put(2, 'type(error_t), allocatable, intent(inout) :: error')
      call put(2, 'seen = .false.')
      n = 0
      do i = 1, columns
        if (.not. writable(i)) cycle
        n = n + 1
        associate (column => entity%table%columns(i))
          text = "call read_field(body, '"//column%name//"', row%"//component(column%name)//', seen('// &
                 number_text(n)//'), error'
          if (column%not_null .and. .not. column%has_default) text = text//', required=creating'
          if (column%not_null) text = text//', not_null=.true.'
          if (column%max_length > 0) text = text//', max_length='//number_text(column%max_length)
        end associate
        call put(2, text//')')
      end do
      call put(1, 'end subroutine read_row')
      call blank()
    end subroutine put_read_row

    subroutine put_find()
      call put(1, 'subroutine find_row(key, row, error)')
      call put_key_argument()
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      call put(2, 'type(error_t), allocatable, intent(out) :: error')
      call put(2, 'type(query_t) :: query')
      call put(2, 'type(result_t) :: result')
      call put(2, 'call query%from('//name//')')
      call put_select()
      call put(2, 'call query%where('//name//'%'//key//' == key)')
      call put(2, 'call db_fetch(query, result, error)')
      call put(2, 'if (allocated(error)) return')
      call put(2, 'if (result%rows() == 0) then')
      call put(3, "call fail(error, 'entity.not_found', 'El recurso no existe')")
      call put(2, 'else')
      call put(3, 'call load_row(result, 1, row)')
      call put(2, 'end if')
      call put(1, 'end subroutine find_row')
      call blank()
    end subroutine put_find

    subroutine put_load()
      integer :: i
      character(len=:), allocatable :: loader
      call put(1, 'subroutine load_row(result, i, row)')
      call put(2, 'type(result_t), intent(in) :: result')
      call put(2, 'integer, intent(in) :: i')
      call put(2, 'type('//name//'_row_t), intent(inout) :: row')
      do i = 1, columns
        if (.not. known(i)) cycle
        loader = 'load_value'
        if (entity%table%columns(i)%kind == 'timestamp') loader = 'load_timestamp'
        call put(2, 'call '//loader//"(result, i, '"//entity%table%columns(i)%name//"', row%"// &
                 component(entity%table%columns(i)%name)//')')
      end do
      call put(1, 'end subroutine load_row')
      call blank()
    end subroutine put_load

    subroutine put_json()
      integer :: i
      call put(1, 'function row_json(row) result(json)')
      call put(2, 'type('//name//'_row_t), intent(in) :: row')
      call put(2, 'character(len=:), allocatable :: json')
      call put(2, "json = ''")
      do i = 1, columns
        if (.not. known(i) .or. entity%hidden(i)) cycle
        call put(2, "call json_add(json, '"//entity%table%columns(i)%name//"', row%"// &
                 component(entity%table%columns(i)%name)//')')
      end do
      call put(2, "json = '{'//json//'}'")
      call put(1, 'end function row_json')
      call blank()
    end subroutine put_json

  end subroutine generate

  !> "creado_en" -> "Creado en".
  pure function humanize(name) result(text)
    character(len=*), intent(in) :: name
    character(len=len(name)) :: text
    integer :: i
    text = name
    do i = 1, len(text)
      if (text(i:i) == '_') text(i:i) = ' '
    end do
    if (text(1:1) >= 'a' .and. text(1:1) <= 'z') text(1:1) = achar(iachar(text(1:1)) - 32)
  end function humanize

  !> Para los textos que van directo en HTML. Las comillas no pueden aparecer: parse_literal las rechaza.
  pure function escaped(text) result(html)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: html
    integer :: i
    html = ''
    do i = 1, len(text)
      select case (text(i:i))
      case ('&'); html = html//'&amp;'
      case ('<'); html = html//'&lt;'
      case ('>'); html = html//'&gt;'
      case default; html = html//text(i:i)
      end select
    end do
  end function escaped

  pure function join(list, item) result(text)
    character(len=*), intent(in) :: list, item
    character(len=:), allocatable :: text
    text = item
    if (len(list) > 0) text = list//', '//item
  end function join

end module forge_entity_code
