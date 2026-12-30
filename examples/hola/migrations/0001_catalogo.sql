-- Catálogo de ejemplo: de estas tablas `forge build` genera el CRUD (ver src/catalog).
CREATE TABLE categorias (
  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  nombre varchar(60) NOT NULL UNIQUE
);

CREATE TABLE productos (
  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  nombre varchar(80) NOT NULL,
  descripcion text,
  precio numeric(12, 2) NOT NULL CHECK (precio >= 0),
  stock integer NOT NULL DEFAULT 0,
  activo boolean NOT NULL DEFAULT true,
  categoria_id bigint REFERENCES categorias,
  creado_por bigint REFERENCES tf_users ON DELETE SET NULL,
  costo numeric(12, 2),
  creado_en timestamptz NOT NULL DEFAULT now()
);
