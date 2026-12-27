program test_core
  use, intrinsic :: iso_c_binding, only: c_int, c_char, c_null_char
  use checks, only: check, check_text, finish
  use tendroforge_config, only: config_t, load_config
  use tendroforge_error, only: error_t
  use tendroforge_pairs, only: pair_list_t
  use tendroforge_text, only: html_escape, is_valid_utf8, json_string, to_lower, to_text
  use tendroforge_url, only: parse_form, percent_decode
  implicit none

  interface
    integer(c_int) function setenv(name, value, overwrite) bind(C)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: name(*), value(*)
      integer(c_int), value :: overwrite
    end function setenv
  end interface

  call test_text()
  call test_utf8()
  call test_percent_decode()
  call test_form()
  call test_pairs()
  call test_config()
  call finish()

contains

  subroutine test_text()
    call check_text('entero a texto', to_text(-42), '-42')
    call check_text('minusculas', to_lower('Content-TYPE'), 'content-type')
    call check_text('json escapa comillas y barras', json_string('a"b\c'), '"a\"b\\c"')
    call check_text('json escapa saltos', json_string('a'//achar(10)//'b'), '"a\u000Ab"')
    call check_text('json conserva utf-8', json_string('ñandú'), '"ñandú"')
    call check_text('json reemplaza bytes invalidos', json_string('a'//char(255)), '"a\uFFFD"')
    call check_text('json conserva espacios finales', json_string('a  '), '"a  "')
    call check_text('html neutraliza etiquetas', html_escape('<b a="1">&'''), &
                    '&lt;b a=&quot;1&quot;&gt;&amp;&#39;')
  end subroutine test_text

  subroutine test_utf8()
    call check('utf8 acepta ascii y vacio', is_valid_utf8('hola') .and. is_valid_utf8(''))
    call check('utf8 acepta 2, 3 y 4 bytes', is_valid_utf8('ñ€😀'))
    call check('utf8 rechaza secuencia cortada', .not. is_valid_utf8(char(195)))
    call check('utf8 rechaza sobrelarga', .not. is_valid_utf8(char(192)//char(175)))
    call check('utf8 rechaza sustitutos', .not. is_valid_utf8(char(237)//char(160)//char(128)))
    call check('utf8 rechaza fuera de rango', .not. is_valid_utf8(char(245)//char(128)//char(128)//char(128)))
  end subroutine test_utf8

  subroutine expect_decoded(text, expected)
    character(len=*), intent(in) :: text, expected
    character(len=:), allocatable :: decoded
    logical :: ok
    call percent_decode(text, decoded, ok)
    call check('decodifica '//text, ok)
    call check_text('valor de '//text, decoded, expected)
  end subroutine expect_decoded

  subroutine expect_rejected(text)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: decoded
    logical :: ok
    call percent_decode(text, decoded, ok)
    call check('rechaza '//text, .not. ok)
  end subroutine expect_rejected

  subroutine test_percent_decode()
    call expect_decoded('a%20b', 'a b')
    call expect_decoded('%C3%B1', 'ñ')
    call expect_decoded('a+b', 'a+b')
    call expect_decoded('', '')
    call expect_rejected('%')
    call expect_rejected('%2')
    call expect_rejected('%zz')
    call expect_rejected('%00')
    call expect_rejected('%FF')
  end subroutine test_percent_decode

  subroutine test_form()
    type(pair_list_t) :: form
    logical :: ok
    call parse_form('nombre=Ana+Mar%C3%ADa&vacio=&suelto&&a=1&a=2', form, ok)
    call check('formulario valido', ok)
    call check_text('mas es espacio', form%get('nombre'), 'Ana María')
    call check('valor vacio presente', form%has('vacio') .and. form%has('suelto'))
    call check('omite pares vacios', form%count() == 5)
    call check_text('repetido devuelve el primero', form%get('a'), '1')
    call parse_form('a=%', form, ok)
    call check('formulario mal codificado', .not. ok)
  end subroutine test_form

  subroutine test_pairs()
    type(pair_list_t) :: list
    integer :: i
    do i = 1, 100
      call list%add('n'//to_text(i), 'v'//to_text(i))
    end do
    call check('crece sin perder datos', list%count() == 100)
    call check_text('conserva valores al crecer', list%get('n3'), 'v3')
    call check('espacio final distingue nombres', .not. list%has('n3 '))
    call check_text('ausente es vacio', list%get('no'), '')
  end subroutine test_pairs

  subroutine set(name, value)
    character(len=*), intent(in) :: name, value
    if (setenv(name//c_null_char, value//c_null_char, 1_c_int) /= 0) error stop 'setenv'
  end subroutine set

  subroutine expect_config_error(name, value)
    character(len=*), intent(in) :: name, value
    type(config_t) :: config
    type(error_t), allocatable :: error
    call set(name, value)
    call load_config(config, error)
    call check('config rechaza '//name//'='//value, allocated(error))
    if (allocated(error)) call check('el error nombra la variable', index(error%message, name) > 0)
    call set(name, '')
  end subroutine expect_config_error

  subroutine test_config()
    type(config_t) :: config
    type(error_t), allocatable :: error
    call load_config(config, error)
    call check('config por defecto', .not. allocated(error) .and. config%port == 8080)
    call check_text('host por defecto', config%host, '0.0.0.0')
    call check('limite de cuerpo por defecto', config%max_body_bytes == 1048576)
    call set('TENDROFORGE_PORT', '9090')
    call load_config(config, error)
    call check('config lee entorno', config%port == 9090)
    call expect_config_error('TENDROFORGE_PORT', '70000')
    call expect_config_error('TENDROFORGE_PORT', '80 80')
    call expect_config_error('TENDROFORGE_PORT', 'abc')
    call expect_config_error('TENDROFORGE_MAX_BODY_BYTES', '-1')
    call expect_config_error('TENDROFORGE_MAX_BODY_BYTES', '99999999999')
    call test_cors_config()
  end subroutine test_config

  subroutine test_cors_config()
    type(config_t) :: config
    type(error_t), allocatable :: error
    call load_config(config, error)
    call check('CORS apagado por defecto', size(config%cors_origins) == 0 .and. .not. config%cors_credentials)
    call check('CORS max-age por defecto', config%cors_max_age_s == 600)
    call set('TENDROFORGE_CORS_ORIGINS', ' https://App.Example.com , http://localhost:5173,')
    call set('TENDROFORGE_CORS_CREDENTIALS', 'true')
    call load_config(config, error)
    call check('CORS lee origenes', .not. allocated(error) .and. size(config%cors_origins) == 2)
    if (size(config%cors_origins) == 2) then
      call check_text('origen normalizado', config%cors_origins(1)%text, 'https://app.example.com')
      call check_text('origen con puerto', config%cors_origins(2)%text, 'http://localhost:5173')
    end if
    call check('CORS lee credenciales', config%cors_credentials)
    call set('TENDROFORGE_CORS_ORIGINS', '*')
    call load_config(config, error)
    call check('comodin con credenciales no arranca', allocated(error))
    call set('TENDROFORGE_CORS_CREDENTIALS', '')
    call load_config(config, error)
    call check('comodin sin credenciales vale', .not. allocated(error))
    call set('TENDROFORGE_CORS_ORIGINS', '')
    call expect_config_error('TENDROFORGE_CORS_ORIGINS', 'https://a.com/')
    call expect_config_error('TENDROFORGE_CORS_ORIGINS', 'a.com')
    call expect_config_error('TENDROFORGE_CORS_ORIGINS', 'null')
    call expect_config_error('TENDROFORGE_CORS_ORIGINS', 'https://')
    call expect_config_error('TENDROFORGE_CORS_ORIGINS', 'https://a.com/x')
    call expect_config_error('TENDROFORGE_CORS_ORIGINS', 'https://user@a.com')
    call expect_config_error('TENDROFORGE_CORS_CREDENTIALS', 'yes')
    call expect_config_error('TENDROFORGE_CORS_HEADERS', 'Content-Type; X')
    call expect_config_error('TENDROFORGE_CORS_MAX_AGE_S', '90000')
  end subroutine test_cors_config

end program test_core
