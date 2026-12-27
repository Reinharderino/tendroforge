!> Migraciones del propio framework: el esquema del sistema base (usuarios, roles, permisos, sesiones,
!> intentos de login e identidades OAuth). Van embebidas en el binario y se aplican antes que las de la
!> app, registradas aparte en `tendroforge_framework_migrations`.
!>
!> Igual que en una app: una migración publicada no se edita jamás (su checksum dejaría de coincidir en
!> todas las bases que ya la aplicaron). Los cambios van en una migración nueva al final de la lista.
!>
!> Las tablas llevan el prefijo `tf_` para no chocar con las de la app, que pueden referenciarlas
!> (por ejemplo, `user_id bigint REFERENCES tf_users`).
module tendroforge_schema
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: framework_migration_count, framework_migration

  character(len=*), parameter :: NL = achar(10)

contains

  pure integer function framework_migration_count()
    framework_migration_count = 2
  end function framework_migration_count

  subroutine framework_migration(position, version, name, script)
    integer, intent(in) :: position
    integer(int64), intent(out) :: version
    character(len=:), allocatable, intent(out) :: name, script

    select case (position)
    case (1)
      version = 1
      name = '0001_sistema_base'
      script = &
        '-- password_hash NULL: la cuenta solo entra con OAuth.'//NL// &
        'CREATE TABLE tf_users ('//NL// &
        '  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,'//NL// &
        '  email text NOT NULL CHECK (length(email) BETWEEN 3 AND 254),'//NL// &
        '  password_hash text,'//NL// &
        '  disabled boolean NOT NULL DEFAULT false,'//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now()'//NL// &
        ');'//NL// &
        'CREATE UNIQUE INDEX tf_users_email ON tf_users (lower(email));'//NL// &
        'CREATE TABLE tf_roles ('//NL// &
        '  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,'//NL// &
        '  name text NOT NULL UNIQUE'//NL// &
        ');'//NL// &
        'CREATE TABLE tf_role_permissions ('//NL// &
        '  role_id bigint NOT NULL REFERENCES tf_roles ON DELETE CASCADE,'//NL// &
        '  permission text NOT NULL,'//NL// &
        '  PRIMARY KEY (role_id, permission)'//NL// &
        ');'//NL// &
        'CREATE TABLE tf_user_roles ('//NL// &
        '  user_id bigint NOT NULL REFERENCES tf_users ON DELETE CASCADE,'//NL// &
        '  role_id bigint NOT NULL REFERENCES tf_roles ON DELETE CASCADE,'//NL// &
        '  PRIMARY KEY (user_id, role_id)'//NL// &
        ');'//NL// &
        '-- Se guarda el SHA-256 del token, nunca el token: una copia de la tabla no abre sesiones.'//NL// &
        'CREATE TABLE tf_sessions ('//NL// &
        '  token_hash text PRIMARY KEY,'//NL// &
        '  user_id bigint NOT NULL REFERENCES tf_users ON DELETE CASCADE,'//NL// &
        '  csrf_token text NOT NULL,'//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  last_seen_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  expires_at timestamptz NOT NULL'//NL// &
        ');'//NL// &
        'CREATE INDEX tf_sessions_user ON tf_sessions (user_id);'//NL// &
        'CREATE INDEX tf_sessions_expires ON tf_sessions (expires_at);'//NL// &
        '-- Intentos fallidos por cuenta y por IP, para frenar la fuerza bruta.'//NL// &
        'CREATE TABLE tf_login_failures ('//NL// &
        '  key text PRIMARY KEY,'//NL// &
        '  failures integer NOT NULL,'//NL// &
        '  window_start timestamptz NOT NULL,'//NL// &
        '  locked_until timestamptz'//NL// &
        ');'//NL// &
        'CREATE TABLE tf_identities ('//NL// &
        '  provider text NOT NULL,'//NL// &
        '  subject text NOT NULL,'//NL// &
        '  user_id bigint NOT NULL REFERENCES tf_users ON DELETE CASCADE,'//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  PRIMARY KEY (provider, subject)'//NL// &
        ');'//NL// &
        'CREATE INDEX tf_identities_user ON tf_identities (user_id);'//NL
    case (2)
      version = 2
      name = '0002_oidc_states'
      script = &
        '-- Un login OIDC en curso: el state se guarda hasheado, vale una vez y vence en minutos.'//NL// &
        'CREATE TABLE tf_oidc_states ('//NL// &
        '  state_hash text PRIMARY KEY,'//NL// &
        '  provider text NOT NULL,'//NL// &
        '  nonce text NOT NULL,'//NL// &
        '  code_verifier text NOT NULL,'//NL// &
        '  return_to text NOT NULL,'//NL// &
        '  expires_at timestamptz NOT NULL'//NL// &
        ');'//NL// &
        'CREATE INDEX tf_oidc_states_expires ON tf_oidc_states (expires_at);'//NL
    case default
      error stop 'tendroforge: migración del framework inexistente'
    end select
  end subroutine framework_migration

end module tendroforge_schema
