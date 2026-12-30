Cada app es una imagen que corre sin root y con disco de solo lectura. El TLS lo termina el balanceador: el contenedor habla HTTP.

```sh
docker build --build-arg APP=mi-app -t mi-app .
docker run --rm -p 8080:8080 -e DATABASE_URL=postgresql://app@db:5432/app -e PGPASSWORD=... mi-app
```

El [`Dockerfile`](https://github.com/Reinharderino/tendroforge/blob/main/Dockerfile) del repo construye la app que esté en `examples/<APP>`; por defecto, `hola`.

- **Kubernetes:** [`deploy/kubernetes.yaml`](https://github.com/Reinharderino/tendroforge/blob/main/deploy/kubernetes.yaml). Reemplaza `REGISTRY` y `TAG`.
- **ECS Fargate:** [`deploy/ecs-task-definition.json`](https://github.com/Reinharderino/tendroforge/blob/main/deploy/ecs-task-definition.json). Reemplaza `ACCOUNT_ID`, `REGION` y `TAG`.

Todavía no se han probado en un clúster real.

## Antes de publicar

- [ ] `PGPASSWORD`, `APP_SECRET_KEY` y los secretos de OIDC vienen de un Secret, no de la imagen ni de la URL.
- [ ] `WORKERS` está fijo si el contenedor tiene cuota de CPU: la cuota no reduce las CPUs visibles.
- [ ] Réplicas × `WORKERS` cabe en el `max_connections` de PostgreSQL. Cada worker abre una conexión.
- [ ] El balanceador consulta `/health/ready`, que responde 503 si la base no está.
- [ ] Detrás de un proxy, `FORWARDED_IP_HEADER` nombra una cabecera que el proxy **siempre** sobrescribe.
- [ ] La CI corre `forge build --check`, que falla si un `.f90` quedó desfasado.

Todas las variables están en el [README](https://github.com/Reinharderino/tendroforge/blob/main/README.md#configuración).

## Capacidad

Cada worker atiende una petición a la vez: con N workers, N peticiones lentas detienen al resto. Las consultas se cortan a los 5
segundos (`DATABASE_STATEMENT_TIMEOUT_MS`); el código Fortran de un handler no tiene límite.
