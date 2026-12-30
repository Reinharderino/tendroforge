-- Lo más incómodo que debe soportar `forge build`: clave uuid, columnas con nombres de table_t,
-- más de 16 columnas (límite de query%select), un tipo sin soporte y todos los ganchos.
CREATE TABLE gadgets (
  id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
  name text NOT NULL,
  init integer,
  "column" varchar(3),
  peso double precision,
  alto real,
  nivel smallint,
  fecha date,
  hecho_en timestamp,
  activo boolean,
  grande bigint,
  precio numeric(8, 2),
  revision integer NOT NULL DEFAULT 0,
  duplicado integer GENERATED ALWAYS AS (init * 2) STORED,
  datos jsonb,
  a text, b text, c text, d text, e text
);
CREATE TABLE piezas (
  id serial PRIMARY KEY,
  gadget_id uuid NOT NULL REFERENCES gadgets
);
