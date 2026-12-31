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
    framework_migration_count = 4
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
    case (3)
      version = 3
      name = '0003_administracion'
      script = &
        '-- Catálogo de permisos: los declara el código (declared) o se crean desde la administración.'//NL// &
        'CREATE TABLE tf_permissions ('//NL// &
        '  name text PRIMARY KEY CHECK (name ~ ''^[a-z0-9._:-]{1,100}$''),'//NL// &
        '  description text NOT NULL DEFAULT '''','//NL// &
        '  declared boolean NOT NULL DEFAULT false,'//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now()'//NL// &
        ');'//NL// &
        'INSERT INTO tf_permissions (name) SELECT DISTINCT permission FROM tf_role_permissions;'//NL// &
        'ALTER TABLE tf_role_permissions ADD CONSTRAINT tf_role_permissions_permission_fk'//NL// &
        '  FOREIGN KEY (permission) REFERENCES tf_permissions (name) ON DELETE CASCADE ON UPDATE CASCADE;'//NL// &
        'ALTER TABLE tf_roles ADD COLUMN description text NOT NULL DEFAULT '''';'//NL// &
        '-- Roles con vencimiento: expires_at NULL es permanente.'//NL// &
        'ALTER TABLE tf_user_roles ADD COLUMN expires_at timestamptz;'//NL// &
        'ALTER TABLE tf_user_roles ADD COLUMN granted_by bigint REFERENCES tf_users ON DELETE SET NULL;'//NL// &
        'ALTER TABLE tf_user_roles ADD COLUMN granted_at timestamptz NOT NULL DEFAULT now();'//NL// &
        '-- Clientes de API (OAuth2 client credentials): el secreto se guarda con Argon2id.'//NL// &
        'CREATE TABLE tf_api_clients ('//NL// &
        '  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,'//NL// &
        '  name text NOT NULL UNIQUE CHECK (length(name) BETWEEN 1 AND 100),'//NL// &
        '  client_id text NOT NULL UNIQUE,'//NL// &
        '  secret_hash text NOT NULL,'//NL// &
        '  disabled boolean NOT NULL DEFAULT false,'//NL// &
        '  created_by bigint REFERENCES tf_users ON DELETE SET NULL,'//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  last_used_at timestamptz'//NL// &
        ');'//NL// &
        'CREATE TABLE tf_api_client_roles ('//NL// &
        '  client_id bigint NOT NULL REFERENCES tf_api_clients ON DELETE CASCADE,'//NL// &
        '  role_id bigint NOT NULL REFERENCES tf_roles ON DELETE CASCADE,'//NL// &
        '  expires_at timestamptz,'//NL// &
        '  PRIMARY KEY (client_id, role_id)'//NL// &
        ');'//NL// &
        '-- Tokens Bearer de corta vida: como las sesiones, solo su SHA-256.'//NL// &
        'CREATE TABLE tf_api_tokens ('//NL// &
        '  token_hash text PRIMARY KEY,'//NL// &
        '  client_id bigint NOT NULL REFERENCES tf_api_clients ON DELETE CASCADE,'//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  expires_at timestamptz NOT NULL'//NL// &
        ');'//NL// &
        'CREATE INDEX tf_api_tokens_expires ON tf_api_tokens (expires_at);'//NL// &
        '-- Proveedores OIDC administrados desde el panel. El secreto va cifrado con AES-256-GCM y la clave'//NL// &
        '-- maestra (APP_SECRET_KEY), que nunca se guarda en la base.'//NL// &
        'CREATE TABLE tf_oidc_providers ('//NL// &
        '  name text PRIMARY KEY CHECK (name ~ ''^[a-z0-9_]{1,40}$''),'//NL// &
        '  issuer text NOT NULL,'//NL// &
        '  client_id text NOT NULL,'//NL// &
        '  client_secret_encrypted text NOT NULL,'//NL// &
        '  enabled boolean NOT NULL DEFAULT true,'//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  updated_at timestamptz NOT NULL DEFAULT now()'//NL// &
        ');'//NL// &
        '-- Auditoría: solo se agregan filas. actor_* NULL es el sistema (arranque, por ejemplo).'//NL// &
        'CREATE TABLE tf_audit_log ('//NL// &
        '  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,'//NL// &
        '  at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  actor_user_id bigint REFERENCES tf_users ON DELETE SET NULL,'//NL// &
        '  actor_client_id bigint REFERENCES tf_api_clients ON DELETE SET NULL,'//NL// &
        '  action text NOT NULL,'//NL// &
        '  target_type text NOT NULL DEFAULT '''','//NL// &
        '  target_id text NOT NULL DEFAULT '''','//NL// &
        '  details jsonb NOT NULL DEFAULT ''{}'','//NL// &
        '  ip text NOT NULL DEFAULT '''','//NL// &
        '  request_id text NOT NULL DEFAULT '''''//NL// &
        ');'//NL// &
        'CREATE INDEX tf_audit_log_at ON tf_audit_log (at DESC);'//NL// &
        'CREATE INDEX tf_audit_log_actor ON tf_audit_log (actor_user_id, at DESC);'//NL// &
        'CREATE INDEX tf_audit_log_target ON tf_audit_log (target_type, target_id, at DESC);'//NL
    case (4)
      version = 4
      name = '0004_trabajos'
      script = &
        '-- Cola de trabajos en segundo plano. Un worker reclama con FOR UPDATE SKIP LOCKED; un trabajo que no termina'//NL// &
        '-- antes de locked_until se da por perdido y otro lo retoma (al menos una vez). Los reintentos esperan run_at.'//NL// &
        'CREATE TABLE tf_jobs ('//NL// &
        '  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,'//NL// &
        '  kind text NOT NULL CHECK (length(kind) BETWEEN 1 AND 100),'//NL// &
        '  payload jsonb NOT NULL DEFAULT ''{}'','//NL// &
        '  status text NOT NULL DEFAULT ''pending'' CHECK (status IN (''pending'', ''running'', ''done'', ''dead'')),'//NL// &
        '  attempts integer NOT NULL DEFAULT 0,'//NL// &
        '  max_attempts integer NOT NULL DEFAULT 5 CHECK (max_attempts >= 1),'//NL// &
        '  run_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  locked_until timestamptz,'//NL// &
        '  locked_by text,'//NL// &
        '  last_error text NOT NULL DEFAULT '''','//NL// &
        '  created_at timestamptz NOT NULL DEFAULT now(),'//NL// &
        '  finished_at timestamptz'//NL// &
        ');'//NL// &
        'CREATE INDEX tf_jobs_due ON tf_jobs (run_at, id) WHERE status = ''pending'';'//NL// &
        'CREATE INDEX tf_jobs_running ON tf_jobs (locked_until) WHERE status = ''running'';'//NL// &
        'CREATE INDEX tf_jobs_kind ON tf_jobs (kind, created_at DESC);'//NL
    case default
      error stop 'tendroforge: migración del framework inexistente'
    end select
  end subroutine framework_migration

end module tendroforge_schema
