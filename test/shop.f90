! GENERADO por forge build desde shop.f90f. No editar: cambia el .f90f.
# 1 "shop.f90f"
!> Módulo de prueba escrito como lo haría una app: db%, request%form() y parámetros con tipo.
module shop
# 6 "shop.f90"
  use tendroforge, only: json_object_t, json_t, json_writer_t, error_t, fields_t, to_text
  use tendroforge, only: json_member, json_new
# 3 "shop.f90f"
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use tendroforge
  implicit none
  private
  public :: register_shop

  type, extends(table_t) :: articles_t
    type(column_t) :: id, nombre, precio_total
  end type articles_t

# 20 "shop.f90"
  type, extends(json_object_t) :: article_t
    integer(int64) :: id
    character(len=:), allocatable :: nombre
    real(real64) :: precioTotal
    logical :: activo = .true.
    integer, allocatable :: stock
    character(len=:), allocatable :: creado
    character(len=:), allocatable :: noExiste
  contains
    procedure :: from_json => article_t_from_json
    procedure :: from_fields => article_t_from_fields
    procedure :: write_json => article_t_write_json
  end type article_t
# 22 "shop.f90f"

# 36 "shop.f90"
  type, extends(json_object_t) :: order_t
    integer :: id
    type(article_t), allocatable :: articulos(:)
    type(article_t), allocatable :: destacado
    integer, allocatable :: codigos(:)
  contains
    procedure :: from_json => order_t_from_json
    procedure :: from_fields => order_t_from_fields
    procedure :: write_json => order_t_write_json
  end type order_t
# 29 "shop.f90f"

# 49 "shop.f90"
  type, extends(json_object_t) :: form_t
    character(len=:), allocatable :: nombre
    integer :: edad
    real(real64) :: peso = 1.5_real64
    logical :: acepta = .false.
    character(len=:), allocatable :: nota
    integer, allocatable :: hijos
  contains
    procedure :: from_json => form_t_from_json
    procedure :: from_fields => form_t_from_fields
    procedure :: write_json => form_t_write_json
  end type form_t
# 38 "shop.f90f"

# 64 "shop.f90"
  type, extends(json_object_t) :: only_lists_t
    integer, allocatable :: codigos(:)
  contains
    procedure :: from_json => only_lists_t_from_json
    procedure :: from_fields => only_lists_t_from_fields
    procedure :: write_json => only_lists_t_write_json
  end type only_lists_t
# 42 "shop.f90f"

  type(articles_t), save :: articles

contains
# 77 "shop.f90"
  recursive subroutine article_t_from_json(self, json, node, path, error)
    class(article_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_int64(node, path, 'id', self%id, error, required=.true.)
    call json%read_text(node, path, 'nombre', self%nombre, error, .true.)
    call json%read_real(node, path, 'precioTotal', self%precioTotal, error, required=.true.)
    self%activo = .true.
    call json%read_logical(node, path, 'activo', self%activo, error, required=.false.)
    call json%optional_int(node, path, 'stock', self%stock, error)
    call json%read_text(node, path, 'creado', self%creado, error, .false.)
    call json%read_text(node, path, 'noExiste', self%noExiste, error, .false.)
  end subroutine article_t_from_json

  subroutine article_t_from_fields(self, fields, error)
    class(article_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_int64('id', self%id, error, .true.)
    call fields%read_text('nombre', self%nombre, error, .true.)
    call fields%read_real('precioTotal', self%precioTotal, error, .true.)
    self%activo = .true.
    call fields%read_logical('activo', self%activo, error, .false.)
    call fields%optional_int('stock', self%stock, error)
    call fields%read_text('creado', self%creado, error, .false.)
    call fields%read_text('noExiste', self%noExiste, error, .false.)
  end subroutine article_t_from_fields

  recursive subroutine article_t_write_json(self, out)
    class(article_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_int64('id', self%id)
    call out%member_text('nombre', self%nombre)
    call out%member_real('precioTotal', self%precioTotal)
    call out%member_logical('activo', self%activo)
    call out%member_int('stock', self%stock)
    call out%member_text('creado', self%creado)
    call out%member_text('noExiste', self%noExiste)
    call out%raw('}')
  end subroutine article_t_write_json

  recursive subroutine order_t_from_json(self, json, node, path, error)
    class(order_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    integer :: child
    integer :: i
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_int(node, path, 'id', self%id, error, required=.true.)
    if (allocated(self%articulos)) deallocate (self%articulos)
    child = json%array_member(node, path, 'articulos', error, .true.)
    if (child > 0) then
      allocate (self%articulos(json%size(child)))
      child = json%first(child)
      do i = 1, size(self%articulos)
        call self%articulos(i)%from_json(json, child, path//'/articulos/'//to_text(i - 1), error)
        if (allocated(error)) return
        child = json%next(child)
      end do
    end if
    if (allocated(self%destacado)) deallocate (self%destacado)
    child = json%object_member(node, path, 'destacado', error, .false.)
    if (child > 0) then
      allocate (self%destacado)
      call self%destacado%from_json(json, child, path//'/destacado', error)
    end if
    call json%items_int(node, path, 'codigos', self%codigos, error, .false.)
  end subroutine order_t_from_json

  subroutine order_t_from_fields(self, fields, error)
    class(order_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_int('id', self%id, error, .true.)
    if (allocated(self%articulos)) deallocate (self%articulos)
    allocate (self%articulos(0))
    if (allocated(self%destacado)) deallocate (self%destacado)
    if (allocated(self%codigos)) deallocate (self%codigos)
  end subroutine order_t_from_fields

  recursive subroutine order_t_write_json(self, out)
    class(order_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    integer :: i
    call out%separate()
    call out%raw('{')
    call out%member_int('id', self%id)
    if (allocated(self%articulos)) then
      call out%key('articulos')
      call out%raw('[')
      do i = 1, size(self%articulos)
        call self%articulos(i)%write_json(out)
      end do
      call out%raw(']')
    else
      call out%member_null('articulos')
    end if
    if (allocated(self%destacado)) then
      call out%key('destacado')
      call self%destacado%write_json(out)
    else
      call out%member_null('destacado')
    end if
    call out%items_int('codigos', self%codigos)
    call out%raw('}')
  end subroutine order_t_write_json

  recursive subroutine form_t_from_json(self, json, node, path, error)
    class(form_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%read_text(node, path, 'nombre', self%nombre, error, .true.)
    call json%read_int(node, path, 'edad', self%edad, error, required=.true.)
    self%peso = 1.5_real64
    call json%read_real(node, path, 'peso', self%peso, error, required=.false.)
    self%acepta = .false.
    call json%read_logical(node, path, 'acepta', self%acepta, error, required=.false.)
    call json%read_text(node, path, 'nota', self%nota, error, .false.)
    call json%optional_int(node, path, 'hijos', self%hijos, error)
  end subroutine form_t_from_json

  subroutine form_t_from_fields(self, fields, error)
    class(form_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    call fields%read_text('nombre', self%nombre, error, .true.)
    call fields%read_int('edad', self%edad, error, .true.)
    self%peso = 1.5_real64
    call fields%read_real('peso', self%peso, error, .false.)
    self%acepta = .false.
    call fields%read_logical('acepta', self%acepta, error, .false.)
    call fields%read_text('nota', self%nota, error, .false.)
    call fields%optional_int('hijos', self%hijos, error)
  end subroutine form_t_from_fields

  recursive subroutine form_t_write_json(self, out)
    class(form_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%member_text('nombre', self%nombre)
    call out%member_int('edad', self%edad)
    call out%member_real('peso', self%peso)
    call out%member_logical('acepta', self%acepta)
    call out%member_text('nota', self%nota)
    call out%member_int('hijos', self%hijos)
    call out%raw('}')
  end subroutine form_t_write_json

  recursive subroutine only_lists_t_from_json(self, json, node, path, error)
    class(only_lists_t), intent(inout) :: self
    type(json_t), intent(in) :: json
    integer, intent(in) :: node
    character(len=*), intent(in) :: path
    type(error_t), allocatable, intent(inout) :: error
    call json%expect_object(node, path, error)
    if (allocated(error)) return
    call json%items_int(node, path, 'codigos', self%codigos, error, .true.)
  end subroutine only_lists_t_from_json

  subroutine only_lists_t_from_fields(self, fields, error)
    class(only_lists_t), intent(inout) :: self
    class(fields_t), intent(in) :: fields
    type(error_t), allocatable, intent(inout) :: error
    if (allocated(error)) return
    if (same_type_as(fields, self)) return
    if (allocated(self%codigos)) deallocate (self%codigos)
    allocate (self%codigos(0))
  end subroutine only_lists_t_from_fields

  recursive subroutine only_lists_t_write_json(self, out)
    class(only_lists_t), intent(in) :: self
    type(json_writer_t), intent(inout) :: out
    call out%separate()
    call out%raw('{')
    call out%items_int('codigos', self%codigos)
    call out%raw('}')
  end subroutine only_lists_t_write_json

# 46 "shop.f90f"

  subroutine register_shop(app)
    type(app_t), intent(inout) :: app
    call articles%init('articulos')
    articles%id = articles%column('id')
    articles%nombre = articles%column('nombre')
    articles%precio_total = articles%column('precio_total')
    call app%get('/articulos', list_articles)
    call app%get('/articulos/{id}', show_article)
    call app%get('/baratos', cheap)
    call app%get('/baratos-query', cheap_query)
    call app%get('/resumen', summary)
    call app%get('/malas/{caso}', wrong)
    call app%get('/pedido', with_items)
    call app%post('/formulario', submit)
    call app%get('/parametros/{id}', parameters)
    call app%post('/ajuste', adjust)
  end subroutine register_shop

# 290 "shop.f90"
  subroutine list_articles(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 66 "shop.f90f"
    type(article_t), allocatable :: found(:)
    character(len=:), allocatable :: nothing

    if (request%method == 'NUNCA') nothing = ''  ! para que el compilador no sepa que queda sin asignar
# 70 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t, tf_params_t => sql_params_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
      type(tf_params_t) :: tf_params
      integer :: tf_i
# 70 "shop.f90f"
      call tf_params%add_value(nothing)
# 70 "shop.f90f"
      call tf_rows%open('select *, creado_en as creado from articulos where $1::text is null or nombre = $1 order by id', &
          error=tf_error, params=tf_params)
      if (.not. allocated(found)) allocate (found(0))
      deallocate (found)
      allocate (found(tf_rows%count()))
      do tf_i = 1, size(found)
# 70 "shop.f90f"
        call tf_rows%go(tf_i)
# 70 "shop.f90f"
        call found(tf_i)%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) exit
      end do
      if (allocated(tf_error)) then
# 70 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 72 "shop.f90f"
    call response%json(found)
# 331 "shop.f90"
  end subroutine list_articles
# 74 "shop.f90f"

# 335 "shop.f90"
  subroutine show_article(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 76 "shop.f90f"
    type(article_t) :: found
    integer(int64) :: id

# 79 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 79 "shop.f90f"
      call request%read_int('id', id, error=tf_error)
      if (allocated(tf_error)) then
# 79 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 80 "shop.f90f"
# 80 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t, tf_params_t => sql_params_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
      type(tf_params_t) :: tf_params
# 80 "shop.f90f"
      call tf_params%add_value(id)
# 80 "shop.f90f"
      call tf_rows%open('select id, nombre, precio_total from articulos where id = $1', &
          error=tf_error, params=tf_params)
      if (.not. allocated(tf_error)) call tf_rows%first(tf_error)
      if (.not. allocated(tf_error)) call found%from_fields(tf_rows, tf_error)
      if (allocated(tf_error)) then
# 80 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 81 "shop.f90f"
    call response%json(found)
# 379 "shop.f90"
  end subroutine show_article
# 83 "shop.f90f"

# 383 "shop.f90"
  subroutine cheap(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 85 "shop.f90f"
    type(article_t), allocatable :: found(:)
    real(real64) :: maximum
    integer :: limit

# 89 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 89 "shop.f90f"
      call request%read_real('max', maximum, error=tf_error, default=real(1000, kind(maximum)))
      if (allocated(tf_error)) then
# 89 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 90 "shop.f90f"
# 90 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 90 "shop.f90f"
      call request%read_int('limite', limit, error=tf_error, default=int(10, kind(limit)))
      if (allocated(tf_error)) then
# 90 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 91 "shop.f90f"
# 91 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t, tf_query_t => query_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
      type(tf_query_t) :: tf_query
      integer :: tf_i
# 91 "shop.f90f"
      call tf_query%reset()
# 91 "shop.f90f"
      call tf_query%from(articles)
# 91 "shop.f90f"
      call tf_query%where(articles%precio_total <= maximum)
# 91 "shop.f90f"
      call tf_query%order_by(articles%id, descending=.true.)
# 91 "shop.f90f"
      call tf_query%limit(limit)
# 91 "shop.f90f"
      call tf_rows%open(tf_query, error=tf_error)
      if (.not. allocated(found)) allocate (found(0))
      deallocate (found)
      allocate (found(tf_rows%count()))
      do tf_i = 1, size(found)
# 91 "shop.f90f"
        call tf_rows%go(tf_i)
# 91 "shop.f90f"
        call found(tf_i)%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) exit
      end do
      if (allocated(tf_error)) then
# 91 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 92 "shop.f90f"
# 92 "shop.f90f"
    call response%json(json_new(json_member('articulos', found)//json_member('total', size(found))))
# 93 "shop.f90f"
# 459 "shop.f90"
  end subroutine cheap
# 94 "shop.f90f"

# 463 "shop.f90"
  subroutine cheap_query(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 96 "shop.f90f"
    type(article_t), allocatable :: found(:)
    type(query_t) :: q

    call q%reset()
    call q%from(articles)
    call q%where(articles%precio_total <= 1000.0_real64)
    call q%order_by(articles%id)
# 100 "shop.f90f"
# 100 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
      integer :: tf_i
# 100 "shop.f90f"
      call tf_rows%open(q, error=tf_error)
      if (.not. allocated(found)) allocate (found(0))
      deallocate (found)
      allocate (found(tf_rows%count()))
      do tf_i = 1, size(found)
# 100 "shop.f90f"
        call tf_rows%go(tf_i)
# 100 "shop.f90f"
        call found(tf_i)%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) exit
      end do
      if (allocated(tf_error)) then
# 100 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 101 "shop.f90f"
    call response%json(found)
# 504 "shop.f90"
  end subroutine cheap_query
# 103 "shop.f90f"

# 508 "shop.f90"
  subroutine summary(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 105 "shop.f90f"
    integer :: total
    integer(int64) :: wide
    real(real64) :: average
    logical :: any_active
    character(len=:), allocatable :: first, missing_text

# 111 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
# 111 "shop.f90f"
      call tf_rows%open('select count(*) from articulos', error=tf_error)
      if (.not. allocated(tf_error)) call tf_rows%read_value(total, tf_error)
      if (allocated(tf_error)) then
# 111 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 112 "shop.f90f"
# 112 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
# 112 "shop.f90f"
      call tf_rows%open('select 9007199254740993', error=tf_error)
      if (.not. allocated(tf_error)) call tf_rows%read_value(wide, tf_error)
      if (allocated(tf_error)) then
# 112 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 113 "shop.f90f"
# 113 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
# 113 "shop.f90f"
      call tf_rows%open('select avg(precio_total) from articulos', error=tf_error)
      if (.not. allocated(tf_error)) call tf_rows%read_value(average, tf_error)
      if (allocated(tf_error)) then
# 113 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 114 "shop.f90f"
# 114 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
# 114 "shop.f90f"
      call tf_rows%open('select bool_or(activo) from articulos', error=tf_error)
      if (.not. allocated(tf_error)) call tf_rows%read_value(any_active, tf_error)
      if (allocated(tf_error)) then
# 114 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 115 "shop.f90f"
# 115 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
# 115 "shop.f90f"
      call tf_rows%open('select nombre from articulos order by id', error=tf_error)
      if (.not. allocated(tf_error)) call tf_rows%read_value(first, tf_error)
      if (allocated(tf_error)) then
# 115 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 116 "shop.f90f"
# 116 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t => &
          rows_t
      type(tf_error_t), allocatable :: tf_error
      type(tf_rows_t) :: tf_rows
# 116 "shop.f90f"
      call tf_rows%open('select null::text', error=tf_error)
      if (.not. allocated(tf_error)) call tf_rows%read_value(missing_text, tf_error)
      if (allocated(tf_error)) then
# 116 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 117 "shop.f90f"
# 117 "shop.f90f"
    call response%json(json_new(json_member('total', total)//json_member('largo', &
        wide)//json_member('promedio', average)//json_member('activo', &
        any_active)//json_member('primero', first)//json_member('nada', missing_text)))
# 118 "shop.f90f"
# 621 "shop.f90"
  end subroutine summary
# 119 "shop.f90f"

# 625 "shop.f90"
  subroutine wrong(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 121 "shop.f90f"
    type(article_t) :: article
    type(only_lists_t) :: lists
    integer :: number

    number = 0
    select case (request%param('caso'))
    case ('sin-columna')
# 128 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
# 128 "shop.f90f"
        call tf_rows%open('select 1 as id', error=tf_error)
        if (.not. allocated(tf_error)) call tf_rows%first(tf_error)
        if (.not. allocated(tf_error)) call article%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) then
# 128 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 129 "shop.f90f"
    case ('nulo')
# 130 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
# 130 "shop.f90f"
        call tf_rows%open("select 1 as id, null as nombre, 1 as precio_total", error=tf_error)
        if (.not. allocated(tf_error)) call tf_rows%first(tf_error)
        if (.not. allocated(tf_error)) call article%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) then
# 130 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 131 "shop.f90f"
    case ('tipo')
# 132 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
# 132 "shop.f90f"
        call tf_rows%open("select 'x' as id, 'a' as nombre, 1 as precio_total", error=tf_error)
        if (.not. allocated(tf_error)) call tf_rows%first(tf_error)
        if (.not. allocated(tf_error)) call article%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) then
# 132 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 133 "shop.f90f"
    case ('valor-nulo')
# 134 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
# 134 "shop.f90f"
        call tf_rows%open('select null::int', error=tf_error)
        if (.not. allocated(tf_error)) call tf_rows%read_value(number, tf_error)
        if (allocated(tf_error)) then
# 134 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 135 "shop.f90f"
    case ('sql')
# 136 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
# 136 "shop.f90f"
        call tf_rows%execute('select no_existe', error=tf_error)
        if (allocated(tf_error)) then
# 136 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 137 "shop.f90f"
    case ('vacio')
# 138 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
# 138 "shop.f90f"
        call tf_rows%open('select id from articulos where id = -1', error=tf_error)
        if (.not. allocated(tf_error)) call tf_rows%read_value(number, tf_error)
        if (allocated(tf_error)) then
# 138 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 139 "shop.f90f"
    case ('listas')
# 140 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
# 140 "shop.f90f"
        call tf_rows%open('select 1', error=tf_error)
        if (.not. allocated(tf_error)) call tf_rows%first(tf_error)
        if (.not. allocated(tf_error)) call lists%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) then
# 140 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 141 "shop.f90f"
      number = size(lists%codigos)
    end select
# 143 "shop.f90f"
    call response%json(json_new(json_member('numero', number)))
# 144 "shop.f90f"
# 764 "shop.f90"
  end subroutine wrong
# 145 "shop.f90f"

  !> La cabecera y sus líneas, dentro de un bucle: cada vuelta reutiliza las variables.
# 769 "shop.f90"
  subroutine with_items(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 148 "shop.f90f"
    type(order_t) :: order
    integer :: i

    do i = 1, 3
# 152 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t, tf_params_t => sql_params_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
        type(tf_params_t) :: tf_params
# 152 "shop.f90f"
        call tf_params%add_value(i)
# 152 "shop.f90f"
        call tf_rows%open('select $1::int as id', error=tf_error, params=tf_params)
        if (.not. allocated(tf_error)) call tf_rows%first(tf_error)
        if (.not. allocated(tf_error)) call order%from_fields(tf_rows, tf_error)
        if (allocated(tf_error)) then
# 152 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 153 "shop.f90f"
# 153 "shop.f90f"
      block
        use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error, tf_rows_t &
            => rows_t, tf_params_t => sql_params_t
        type(tf_error_t), allocatable :: tf_error
        type(tf_rows_t) :: tf_rows
        type(tf_params_t) :: tf_params
        integer :: tf_i
# 153 "shop.f90f"
        call tf_params%add_value(i)
# 153 "shop.f90f"
        call tf_rows%open('select id, nombre, precio_total from articulos where id <= $1 order by id', &
            error=tf_error, params=tf_params)
        if (.not. allocated(order%articulos)) allocate (order%articulos(0))
        deallocate (order%articulos)
        allocate (order%articulos(tf_rows%count()))
        do tf_i = 1, size(order%articulos)
# 153 "shop.f90f"
          call tf_rows%go(tf_i)
# 153 "shop.f90f"
          call order%articulos(tf_i)%from_fields(tf_rows, tf_error)
          if (allocated(tf_error)) exit
        end do
        if (allocated(tf_error)) then
# 153 "shop.f90f"
          call tf_respond_error(request, response, tf_error)
          return
        end if
      end block
# 154 "shop.f90f"
    end do
    call response%json(order)
# 831 "shop.f90"
  end subroutine with_items
# 157 "shop.f90f"

# 835 "shop.f90"
  subroutine submit(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 159 "shop.f90f"
    type(form_t) :: form
# 160 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 160 "shop.f90f"
      call request%read_form(form, error=tf_error)
      if (allocated(tf_error)) then
# 160 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 161 "shop.f90f"
    call response%json(form)
# 856 "shop.f90"
  end subroutine submit
# 163 "shop.f90f"

# 860 "shop.f90"
  subroutine parameters(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 165 "shop.f90f"
    integer :: id
    logical :: active
    character(len=:), allocatable :: text

# 169 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 169 "shop.f90f"
      call request%read_int('id', id, error=tf_error)
      if (allocated(tf_error)) then
# 169 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 170 "shop.f90f"
# 170 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 170 "shop.f90f"
      call request%read_logical('activo', active, error=tf_error, default=.true.)
      if (allocated(tf_error)) then
# 170 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 171 "shop.f90f"
# 171 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 171 "shop.f90f"
      call request%read_text('q', text, error=tf_error)
      if (allocated(tf_error)) then
# 171 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 172 "shop.f90f"
# 172 "shop.f90f"
    call response%json(json_new(json_member('id', id)//json_member('activo', &
        active)//json_member('q', text)))
# 173 "shop.f90f"
# 913 "shop.f90"
  end subroutine parameters
# 174 "shop.f90f"

  !> Un procedimiento con `error`, dentro de una transacción.
# 918 "shop.f90"
  subroutine adjust(request, response)
    use tendroforge, only: request_t, response_t
    type(request_t), intent(in) :: request
    type(response_t), intent(inout) :: response
# 177 "shop.f90f"
    integer :: changed
# 178 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 178 "shop.f90f"
      call db_begin(error=tf_error)
      if (allocated(tf_error)) then
# 178 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 179 "shop.f90f"
# 179 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 179 "shop.f90f"
      call raise_prices(10, changed, error=tf_error)
      if (allocated(tf_error)) then
# 179 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 180 "shop.f90f"
# 180 "shop.f90f"
    block
      use tendroforge, only: tf_error_t => error_t, tf_respond_error => respond_error
      type(tf_error_t), allocatable :: tf_error
# 180 "shop.f90f"
      call db_commit(error=tf_error)
      if (allocated(tf_error)) then
# 180 "shop.f90f"
        call tf_respond_error(request, response, tf_error)
        return
      end if
    end block
# 181 "shop.f90f"
# 181 "shop.f90f"
    call response%json(json_new(json_member('cambiados', changed)))
# 182 "shop.f90f"
# 967 "shop.f90"
  end subroutine adjust
# 183 "shop.f90f"

  subroutine raise_prices(amount, changed, error)
    integer, intent(in) :: amount
    integer, intent(out) :: changed
    type(error_t), allocatable, intent(out) :: error

    changed = 0
# 190 "shop.f90f"
    block
      use tendroforge, only: tf_rows_t => rows_t, tf_params_t => sql_params_t
      type(tf_rows_t) :: tf_rows
      type(tf_params_t) :: tf_params
# 190 "shop.f90f"
      call tf_params%add_value(amount)
# 190 "shop.f90f"
      call tf_params%add_value(.true.)
# 190 "shop.f90f"
      call tf_rows%execute('update articulos set precio_total = precio_total + $1 where activo = $2', &
          error=error, params=tf_params, affected=changed)
      if (allocated(error)) return
    end block
# 191 "shop.f90f"
# 191 "shop.f90f"
    block
      use tendroforge, only: tf_rows_t => rows_t
      type(tf_rows_t) :: tf_rows
# 191 "shop.f90f"
      call tf_rows%execute("insert into articulos(id, nombre, precio_total) values (1, 'repetido', 0)", &
          error=error)
      if (allocated(error)) return
    end block
# 192 "shop.f90f"
  end subroutine raise_prices

end module shop
