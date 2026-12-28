!> Archivos estáticos: extensiones permitidas, nada oculto ni fuera del directorio, binarios intactos, ETag.
program test_assets
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
  use checks, only: check, check_text, finish
  use tendroforge_app, only: app_t
  use tendroforge_assets, only: use_assets
  use tendroforge_config, only: config_t
  use tendroforge_http, only: new_request, request_t, response_t
  implicit none

  interface
    integer(c_int) function mkdir(path, mode) bind(C)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: mode
    end function mkdir
  end interface

  character(len=*), parameter :: CSS = 'body { color: #efe6d2; }'
  type(app_t) :: app
  type(config_t) :: config
  type(response_t) :: response
  character(len=:), allocatable :: directory, font, etag
  character(len=12) :: pid
  integer :: i

  write (pid, '(i0)') getpid()
  directory = '/tmp/tf-assets-'//trim(pid)
  if (mkdir(directory//c_null_char, int(o'700', c_int)) /= 0) error stop 'mkdir'
  font = 'wOF2'
  do i = 0, 255
    font = font//char(i)  ! todos los bytes, también el nulo
  end do
  call put('tema.css', CSS)
  call put('fuente.woff2', font)
  call put('.oculto.css', 'no')
  call put('secreto.env', 'PASSWORD=no')
  call put('LEEME', 'sin extension')
  config%assets_dir = directory
  call use_assets(app, config)

  call send('/_tf/assets/tema.css')
  call check('sirve css', response%status == 200)
  call check_text('con su tipo', response%content_type, 'text/css; charset=utf-8')
  call check_text('contenido exacto', response%body, CSS)
  etag = response%headers%get('ETag')
  call check('con ETag', len(etag) == 10 .and. etag(1:1) == '"')
  call check_text('y cache', response%headers%get('Cache-Control'), 'public, max-age=604800')
  call send('/_tf/assets/tema.css', etag)
  call check('If-None-Match con el mismo ETag: 304', response%status == 304)
  call send('/_tf/assets/fuente.woff2')
  call check('binario intacto, con bytes nulos', response%status == 200 .and. len(response%body) == len(font) .and. &
             response%body == font)
  call check_text('tipo de fuente', response%content_type, 'font/woff2')
  call send('/_tf/assets/fuente.woff2', etag)
  call check('otro archivo, otro ETag', response%status == 200)

  call send('/_tf/assets/.oculto.css')
  call check('los ocultos no existen', response%status == 404)
  call send('/_tf/assets/secreto.env')
  call check('extensiones no permitidas no existen', response%status == 404)
  call send('/_tf/assets/LEEME')
  call check('sin extension no existe', response%status == 404)
  call send('/_tf/assets/..%2Fsecreto.env')
  call check('barra codificada no sale del directorio', response%status == 404)
  call send('/_tf/assets/%2E%2E%2Fetc%2Fpasswd')
  call check('.. codificado no sale del directorio', response%status == 404)
  call send('/_tf/assets/..')
  call check('.. a secas', response%status == 404)
  call send('/_tf/assets/tema.css/x')
  call check('subrutas no existen', response%status == 404)
  call send('/_tf/assets/nada.css')
  call check('archivo inexistente', response%status == 404)
  call send_method('HEAD', '/_tf/assets/tema.css')
  call check('HEAD', response%status == 200)
  deallocate (directory, font, etag)
  call finish()

contains

  subroutine put(name, text)
    character(len=*), intent(in) :: name, text
    integer :: unit
    open (newunit=unit, file=directory//'/'//name, access='stream', form='unformatted', status='replace')
    write (unit) text
    close (unit)
  end subroutine put

  subroutine send(path, if_none_match)
    character(len=*), intent(in) :: path
    character(len=*), intent(in), optional :: if_none_match
    type(request_t) :: request
    request = new_request('GET', path)
    if (present(if_none_match)) call request%add_header('If-None-Match', if_none_match)
    call app%handle(request, response)
  end subroutine send

  subroutine send_method(method, path)
    character(len=*), intent(in) :: method, path
    type(request_t) :: request
    request = new_request(method, path)
    call app%handle(request, response)
  end subroutine send_method

end program test_assets
