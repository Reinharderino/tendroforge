!> Configuración por variables de entorno, la forma nativa en Kubernetes y ECS.
module tendroforge_config
  use, intrinsic :: iso_c_binding, only: c_int
  use tendroforge_error, only: error_t, fail
  use tendroforge_text, only: string_t, to_lower, to_text
  implicit none
  private
  public :: config_t, oidc_provider_t, load_config

  type :: oidc_provider_t
    character(len=:), allocatable :: name, issuer, client_id, client_secret
  end type oidc_provider_t

  type :: config_t
    character(len=:), allocatable :: bind_address
    integer :: port = 0
    integer :: max_body_bytes = 0
    integer :: max_connections = 0
    integer :: idle_timeout_s = 0
    integer :: shutdown_grace_s = 0
    integer :: workers = 0
    !> Procesos que ejecutan trabajos en segundo plano. -1 (sin JOB_WORKERS): uno si hay base de datos y la app registró
    !> trabajos, ninguno si no.
    integer :: job_workers = -1
    integer :: job_poll_ms = 1000       !< cada cuánto mira la cola un worker sin nada que hacer
    integer :: job_timeout_s = 300      !< plazo de un trabajo: pasado, se da por perdido y otro worker lo retoma
    integer :: job_backoff_s = 10       !< base del reintento: 10, 20, 40... segundos (tope: una hora)
    integer :: job_keep_days = 7        !< los terminados se borran pasado este tiempo
    type(string_t), allocatable :: cors_origins(:)  !< vacío: CORS apagado; '*' acepta cualquiera
    logical :: cors_credentials = .false.
    character(len=:), allocatable :: cors_headers
    integer :: cors_max_age_s = 0
    character(len=:), allocatable :: database_url  !< vacío: la app no usa base de datos
    integer :: database_connect_timeout_s = 0
    integer :: database_statement_timeout_ms = 0   !< 0: sin límite
    logical :: database_migrate = .true.
    character(len=:), allocatable :: migrations_dir
    integer :: session_idle_timeout_s = 0
    integer :: session_max_age_s = 0
    character(len=:), allocatable :: forwarded_ip_header  !< vacío: la IP es la del socket
    character(len=:), allocatable :: public_url           !< https://app.example.com, sin barra final
    type(oidc_provider_t), allocatable :: oidc(:)
    logical :: oidc_signup = .false.
    character(len=:), allocatable :: admin_email  !< recibe el rol admin al arrancar; vacío: nadie
    character(len=:), allocatable :: app_secret_key  !< 32 bytes ya decodificados; vacío: sin clave maestra
    character(len=:), allocatable :: assets_dir      !< archivos estáticos del framework (fuentes, tema)
  end type config_t

  integer, parameter :: MAX_WORKERS = 256
  character(len=*), parameter :: DEFAULT_CORS_HEADERS = 'Content-Type, Authorization, X-Request-Id'
  character(len=*), parameter :: LOWER_ALPHANUMERIC = 'abcdefghijklmnopqrstuvwxyz0123456789'
  character(len=*), parameter :: HEADER_LIST_CHARACTERS = &
    'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-, '

  interface
    integer(c_int) function tendroforge_cpu_count() bind(C)
      import :: c_int
    end function tendroforge_cpu_count
  end interface

contains

  !> Un valor inválido es un error: arrancar con otra configuración sería peor que no arrancar.
  subroutine load_config(config, error)
    type(config_t), intent(out) :: config
    type(error_t), allocatable, intent(out) :: error

    config%bind_address = read_text('BIND_ADDRESS', '0.0.0.0')
    call read_integer('PORT', 8080, 1, 65535, config%port, error)
    if (allocated(error)) return
    call read_integer('MAX_BODY_BYTES', 1048576, 0, 104857600, config%max_body_bytes, error)
    if (allocated(error)) return
    call read_integer('MAX_CONNECTIONS', 1000, 1, 60000, config%max_connections, error)
    if (allocated(error)) return
    call read_integer('IDLE_TIMEOUT_S', 30, 1, 3600, config%idle_timeout_s, error)
    if (allocated(error)) return
    call read_integer('SHUTDOWN_GRACE_S', 20, 0, 3600, config%shutdown_grace_s, error)
    if (allocated(error)) return
    call read_integer('WORKERS', min(int(tendroforge_cpu_count()), MAX_WORKERS), 1, MAX_WORKERS, &
                      config%workers, error)
    if (allocated(error)) return
    call read_integer('JOB_WORKERS', -1, -1, MAX_WORKERS, config%job_workers, error)
    if (allocated(error)) return
    call read_integer('JOB_POLL_MS', 1000, 50, 60000, config%job_poll_ms, error)
    if (allocated(error)) return
    call read_integer('JOB_TIMEOUT_S', 300, 5, 86400, config%job_timeout_s, error)
    if (allocated(error)) return
    call read_integer('JOB_BACKOFF_S', 10, 1, 3600, config%job_backoff_s, error)
    if (allocated(error)) return
    call read_integer('JOB_KEEP_DAYS', 7, 1, 3650, config%job_keep_days, error)
    if (allocated(error)) return
    call read_cors(config, error)
    if (allocated(error)) return
    ! Las variables PG* de libpq completan lo que la URL no diga (PGPASSWORD desde un secreto, por ejemplo).
    config%database_url = read_text('DATABASE_URL', '')
    ! Por debajo del timeout de las sondas de Kubernetes, para que /health/ready responda a tiempo.
    call read_integer('DATABASE_CONNECT_TIMEOUT_S', 2, 2, 60, config%database_connect_timeout_s, error)
    if (allocated(error)) return
    call read_integer('DATABASE_STATEMENT_TIMEOUT_MS', 5000, 0, 3600000, config%database_statement_timeout_ms, error)
    if (allocated(error)) return
    call read_flag('DATABASE_MIGRATE', .true., config%database_migrate, error)
    config%migrations_dir = read_text('MIGRATIONS_DIR', 'migrations')
    if (allocated(error)) return
    call read_integer('SESSION_IDLE_TIMEOUT_S', 3600, 60, 2592000, config%session_idle_timeout_s, error)
    if (allocated(error)) return
    call read_integer('SESSION_MAX_AGE_S', 43200, 60, 31536000, config%session_max_age_s, error)
    if (allocated(error)) return
    config%forwarded_ip_header = read_text('FORWARDED_IP_HEADER', '')
    if (verify(config%forwarded_ip_header, HEADER_LIST_CHARACTERS(:63)) /= 0 .or. &
        index(config%forwarded_ip_header, ',') > 0) then
      call fail(error, 'config.invalid', 'FORWARDED_IP_HEADER debe ser un nombre de cabecera, como X-Real-IP')
      return
    end if
    config%admin_email = read_text('ADMIN_EMAIL', '')
    config%assets_dir = read_text('ASSETS_DIR', 'assets')
    call read_secret_key(config, error)
    if (allocated(error)) return
    call read_oidc(config, error)
  end subroutine load_config

  !> APP_SECRET_KEY: 32 bytes en base64 o base64url (openssl rand -base64 32). Cifra los secretos que se
  !> guardan en la base, como los de los proveedores OIDC administrados desde el panel.
  subroutine read_secret_key(config, error)
    type(config_t), intent(inout) :: config
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: text, translated
    integer :: i, value, bits, accumulator, used, length

    config%app_secret_key = ''
    text = read_text('APP_SECRET_KEY', '')
    if (len(text) == 0) return
    ! base64 estándar o base64url, con o sin relleno: se normaliza al alfabeto url.
    translated = text
    do i = 1, len(text)
      if (text(i:i) == '+') translated(i:i) = '-'
      if (text(i:i) == '/') translated(i:i) = '_'
    end do
    length = len(translated)
    do while (length > 0)
      if (translated(length:length) /= '=') exit
      length = length - 1
    end do
    if (length /= 43 .or. verify(translated(:length), &
        'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_') /= 0) then
      call fail(error, 'config.invalid', 'APP_SECRET_KEY debe ser de 32 bytes en base64 (openssl rand -base64 32)')
      return
    end if
    deallocate (config%app_secret_key)
    allocate (character(len=32) :: config%app_secret_key)
    used = 0
    bits = 0
    accumulator = 0
    do i = 1, length
      value = index('ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_', translated(i:i)) - 1
      accumulator = ior(ishft(iand(accumulator, 65535), 6), value)
      bits = bits + 6
      if (bits >= 8) then
        bits = bits - 8
        used = used + 1
        config%app_secret_key(used:used) = char(iand(ishft(accumulator, -bits), 255))
      end if
    end do
  end subroutine read_secret_key

  !> OIDC_PROVIDERS=google,entra y, por cada uno, OIDC_GOOGLE_ISSUER, OIDC_GOOGLE_CLIENT_ID y
  !> OIDC_GOOGLE_CLIENT_SECRET (este último desde un secreto). Exige PUBLIC_URL para armar redirect_uri.
  subroutine read_oidc(config, error)
    type(config_t), intent(inout) :: config
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: names, name, prefix
    type(oidc_provider_t), allocatable :: grown(:)
    integer :: start, finish, i

    allocate (config%oidc(0))
    config%public_url = read_text('PUBLIC_URL', '')
    call read_flag('OIDC_SIGNUP', .false., config%oidc_signup, error)
    if (allocated(error)) return
    if (len(config%public_url) > 0) then
      if (.not. is_web_url(config%public_url) .or. config%public_url(len(config%public_url):) == '/') then
        call fail(error, 'config.invalid', 'PUBLIC_URL debe ser como https://app.example.com, sin barra final')
        return
      end if
    end if
    names = read_text('OIDC_PROVIDERS', '')
    start = 1
    do while (start <= len(names))
      finish = index(names(start:), ',')
      if (finish == 0) then
        finish = len(names) + 1
      else
        finish = start + finish - 1
      end if
      name = to_lower(trim(adjustl(names(start:finish - 1))))
      start = finish + 1
      if (len(name) == 0) cycle
      if (verify(name, 'abcdefghijklmnopqrstuvwxyz0123456789_') /= 0) then
        call fail(error, 'config.invalid', 'OIDC_PROVIDERS admite nombres como google o entra; se recibió "'//name//'"')
        return
      end if
      allocate (grown(size(config%oidc) + 1))
      do i = 1, size(config%oidc)
        call move_alloc(config%oidc(i)%name, grown(i)%name)
        call move_alloc(config%oidc(i)%issuer, grown(i)%issuer)
        call move_alloc(config%oidc(i)%client_id, grown(i)%client_id)
        call move_alloc(config%oidc(i)%client_secret, grown(i)%client_secret)
      end do
      prefix = 'OIDC_'//to_upper(name)//'_'
      grown(size(grown))%name = name
      grown(size(grown))%issuer = read_text(prefix//'ISSUER', '')
      grown(size(grown))%client_id = read_text(prefix//'CLIENT_ID', '')
      grown(size(grown))%client_secret = read_text(prefix//'CLIENT_SECRET', '')
      call move_alloc(grown, config%oidc)
      associate (provider => config%oidc(size(config%oidc)))
        if (.not. is_web_url(provider%issuer) .or. len(provider%client_id) == 0 .or. &
            len(provider%client_secret) == 0) then
          call fail(error, 'config.invalid', 'El proveedor OIDC '//name//' necesita '//prefix//'ISSUER (https), '// &
                    prefix//'CLIENT_ID y '//prefix//'CLIENT_SECRET')
          return
        end if
      end associate
    end do
    if (size(config%oidc) > 0 .and. len(config%public_url) == 0) then
      call fail(error, 'config.invalid', 'OIDC necesita PUBLIC_URL para armar la URL de retorno')
    end if
  end subroutine read_oidc

  !> https, o http solo hacia esta misma máquina (desarrollo y pruebas).
  pure logical function is_web_url(url)
    character(len=*), intent(in) :: url
    is_web_url = index(url, 'https://') == 1 .and. len(url) > 8
    if (is_web_url) return
    is_web_url = index(url, 'http://localhost') == 1 .or. index(url, 'http://127.0.0.1') == 1
  end function is_web_url

  pure function to_upper(text) result(upper)
    character(len=*), intent(in) :: text
    character(len=len(text)) :: upper
    integer :: i, code
    do i = 1, len(text)
      code = iachar(text(i:i))
      if (code >= iachar('a') .and. code <= iachar('z')) code = code - 32
      upper(i:i) = achar(code)
    end do
  end function to_upper

  subroutine read_cors(config, error)
    type(config_t), intent(inout) :: config
    type(error_t), allocatable, intent(out) :: error
    integer :: i

    call read_origins('CORS_ORIGINS', config%cors_origins, error)
    if (allocated(error)) return
    call read_flag('CORS_CREDENTIALS', .false., config%cors_credentials, error)
    if (allocated(error)) return
    config%cors_headers = read_text('CORS_HEADERS', DEFAULT_CORS_HEADERS)
    if (verify(config%cors_headers, HEADER_LIST_CHARACTERS) /= 0) then
      call fail(error, 'config.invalid', 'CORS_HEADERS debe ser una lista de nombres separados por comas')
      return
    end if
    call read_integer('CORS_MAX_AGE_S', 600, 0, 86400, config%cors_max_age_s, error)
    if (allocated(error)) return
    do i = 1, size(config%cors_origins)
      if (config%cors_origins(i)%text == '*' .and. config%cors_credentials) then
        call fail(error, 'config.invalid', 'CORS_ORIGINS="*" no se combina con '// &
                  'CORS_CREDENTIALS: daría a cualquier sitio acceso con la sesión del usuario')
        return
      end if
    end do
  end subroutine read_cors

  !> Lista separada por comas de orígenes exactos (`https://app.example.com`, con puerto si no es el
  !> estándar), o `*`. Se rechaza todo lo demás, incluido "null": lo envían iframes aislados y
  !> archivos locales, y permitirlo abre la API a cualquiera que los use.
  subroutine read_origins(name, origins, error)
    character(len=*), intent(in) :: name
    type(string_t), allocatable, intent(out) :: origins(:)
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: text, origin
    integer :: start, finish

    allocate (origins(0))
    text = read_text(name, '')
    start = 1
    do while (start <= len(text))
      finish = index(text(start:), ',')
      if (finish == 0) then
        finish = len(text) + 1
      else
        finish = start + finish - 1
      end if
      origin = to_lower(trim(adjustl(text(start:finish - 1))))
      start = finish + 1
      if (len(origin) == 0) cycle
      if (.not. is_origin(origin)) then
        call fail(error, 'config.invalid', name//' debe listar orígenes como https://app.example.com '// &
                  '(sin ruta ni barra final), o "*"; se recibió "'//origin//'"')
        return
      end if
      call append_origin(origins, origin)
    end do
  end subroutine read_origins

  !> Sin `[origins, string_t(origin)]`: gfortran pierde memoria con constructores de arreglos de tipos
  !> con componentes allocatable.
  subroutine append_origin(origins, origin)
    type(string_t), allocatable, intent(inout) :: origins(:)
    character(len=*), intent(in) :: origin
    type(string_t), allocatable :: grown(:)
    integer :: i

    allocate (grown(size(origins) + 1))
    do i = 1, size(origins)
      call move_alloc(origins(i)%text, grown(i)%text)
    end do
    grown(size(grown))%text = origin
    call move_alloc(grown, origins)
  end subroutine append_origin

  pure logical function is_origin(text)
    character(len=*), intent(in) :: text
    integer :: host

    is_origin = text == '*' .and. len(text) == 1
    if (is_origin) return
    host = 0
    if (index(text, 'http://') == 1) host = 8
    if (index(text, 'https://') == 1) host = 9
    if (host == 0 .or. host > len(text)) return
    ! Nombre o IPv4 con puerto opcional, o IPv6 entre corchetes. Sin usuario, ruta, query ni fragmento.
    is_origin = verify(text(host:), LOWER_ALPHANUMERIC//'.-:[]') == 0 .and. index(LOWER_ALPHANUMERIC//'[', text(host:host)) > 0
  end function is_origin

  subroutine read_flag(name, default, value, error)
    character(len=*), intent(in) :: name
    logical, intent(in) :: default
    logical, intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: text

    value = default
    text = read_text(name, '')
    if (len(text) == 0) return
    if (text == 'true' .and. len(text) == 4) then
      value = .true.
    else if (text == 'false' .and. len(text) == 5) then
      value = .false.
    else
      call fail(error, 'config.invalid', name//' debe ser true o false; se recibió "'//text//'"')
    end if
  end subroutine read_flag

  function read_text(name, default) result(value)
    character(len=*), intent(in) :: name, default
    character(len=:), allocatable :: value
    integer :: length

    call get_environment_variable(name, length=length)
    if (length == 0) then
      value = default
    else
      allocate (character(len=length) :: value)
      call get_environment_variable(name, value)
    end if
  end function read_text

  subroutine read_integer(name, default, minimum, maximum, value, error)
    character(len=*), intent(in) :: name
    integer, intent(in) :: default, minimum, maximum
    integer, intent(out) :: value
    type(error_t), allocatable, intent(out) :: error
    character(len=:), allocatable :: text
    integer :: status

    value = default
    text = read_text(name, '')
    if (len(text) == 0) return
    status = 1
    ! `read` acepta formas como "80 80" o "8*1": primero se exige que sean solo dígitos.
    if (verify(text, '0123456789') == 0) read (text, *, iostat=status) value
    if (status == 0) then
      if (value >= minimum .and. value <= maximum) return
    end if
    call fail(error, 'config.invalid', name//' debe ser un entero entre '// &
              to_text(minimum)//' y '//to_text(maximum)//'; se recibió "'//text//'"')
  end subroutine read_integer

end module tendroforge_config
