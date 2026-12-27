#!/usr/bin/env python3
"""Pruebas de extremo a extremo contra el binario real. Solo biblioteca estándar.

Uso: scripts/e2e.py <binario>
"""
import http.client, json, os, signal, socket, subprocess, sys, time

BINARY = sys.argv[1]
failures = []


def check(name, condition, detail=""):
    print(("ok     " if condition else "FALLA  ") + name + ("" if condition else f"  {detail}"))
    if not condition:
        failures.append(name)


def free_port():
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


class Server:
    def __init__(self, **env):
        self.port = free_port()
        self.process = subprocess.Popen(
            [BINARY], stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            env={**os.environ, "PORT": str(self.port), **env})
        for _ in range(100):
            try:
                socket.create_connection(("127.0.0.1", self.port), 1).close()
                return
            except OSError:
                time.sleep(0.05)
        raise SystemExit("el servidor no arrancó: " + self.process.communicate(timeout=5)[0].decode())

    def request(self, method, path, body=None, headers=None):
        c = http.client.HTTPConnection("127.0.0.1", self.port, timeout=5)
        c.request(method, path, body, headers or {})
        r = c.getresponse()
        return r, r.read()

    def raw(self, data):
        s = socket.create_connection(("127.0.0.1", self.port), 5)
        s.sendall(data)
        return s

    def stop(self):
        started = time.time()
        self.process.send_signal(signal.SIGTERM)
        out = self.process.communicate(timeout=30)[0].decode()
        return self.process.returncode, time.time() - started, out


FORM = {"Content-Type": "application/x-www-form-urlencoded"}


def read_all(s):
    data = b""
    try:
        while chunk := s.recv(65536):
            data += chunk
    except ConnectionResetError:
        pass
    return data


def test_requests():
    server = Server(MAX_BODY_BYTES="1000")
    r, body = server.request("GET", "/api/hello/Jos%C3%A9")
    check("JSON con UTF-8", r.status == 200 and json.loads(body) == {"message": "Hola, José"}, body)
    check("id generado", len(r.getheader("X-Request-Id")) == 32)
    r, _ = server.request("GET", "/", headers={"X-Request-Id": "abc-1"})
    check("id propagado", r.getheader("X-Request-Id") == "abc-1")
    r, _ = server.request("GET", "/", headers={"X-Request-Id": 'a"b c'})
    check("id sospechoso se reemplaza", len(r.getheader("X-Request-Id")) == 32)
    r, body = server.request("HEAD", "/")
    check("HEAD sin cuerpo", r.status == 200 and body == b"" and int(r.getheader("Content-Length")) > 0)
    for path in ("/health/live", "/health/ready"):
        check(path, server.request("GET", path)[0].status == 200)
    r, body = server.request("GET", "/nada?token=secreto")
    check("404 problem+json", r.status == 404 and json.loads(body)["status"] == 404)
    r, _ = server.request("DELETE", "/")
    check("405 con Allow", r.status == 405 and r.getheader("Allow") == "GET, HEAD, POST, OPTIONS", r.headers)
    r, body = server.request("OPTIONS", "/api/hello/Ana")
    check("OPTIONS 204 con Allow", r.status == 204 and body == b"" and r.getheader("Allow") == "GET, HEAD, OPTIONS", r.headers)
    check("URL mal codificada", server.request("GET", "/api/hello/%zz")[0].status == 400)
    check("byte nulo", server.request("GET", "/api/hello/a%00b")[0].status == 400)
    r, body = server.request("POST", "/", "name=%3Cscript%3E", FORM)
    check("formulario escapa HTML", r.status == 200 and b"&lt;script&gt;" in body and b"<script>" not in body, body)
    check("regla de dominio", server.request("POST", "/", "name=", FORM)[0].status == 422)
    check("tipo de contenido", server.request("POST", "/", "{}", {"Content-Type": "application/json"})[0].status == 415)
    JSON = {"Content-Type": "application/json"}
    r, body = server.request("POST", "/api/hello", '{"name": "Jos\\u00e9"}', JSON)
    check("POST JSON", r.status == 200 and json.loads(body) == {"message": "Hola, José"}, body)
    check("JSON sin Content-Type", server.request("POST", "/api/hello", '{"name": "Ana"}')[0].status == 415)
    check("JSON malformado", server.request("POST", "/api/hello", '{"name": ', JSON)[0].status == 400)
    check("JSON con clave duplicada", server.request("POST", "/api/hello", '{"name":"a","name":"b"}', JSON)[0].status == 400)
    check("JSON sin el campo", server.request("POST", "/api/hello", '{"nombre": "Ana"}', JSON)[0].status == 422)
    check("JSON con otro tipo", server.request("POST", "/api/hello", '{"name": 5}', JSON)[0].status == 422)
    check("JSON y regla de dominio", server.request("POST", "/api/hello", '{"name": "  "}', JSON)[0].status == 422)
    check("JSON demasiado profundo", server.request("POST", "/api/hello", "[" * 65 + "]" * 65, JSON)[0].status == 400)
    check("cuerpo en el limite", server.request("POST", "/", "name=" + "a" * 995, FORM)[0].status == 422)
    r, _ = server.request("POST", "/", "name=" + "a" * 996, FORM)
    check("413 por Content-Length", r.status == 413)
    r, _ = server.request("POST", "/", iter([b"a" * 600, b"a" * 600]), FORM)
    check("413 por chunked", r.status == 413)
    c = http.client.HTTPConnection("127.0.0.1", server.port, timeout=5)
    statuses = []
    for _ in range(3):
        c.request("GET", "/"); r = c.getresponse(); r.read(); statuses.append(r.status)
    check("keep-alive", statuses == [200] * 3)
    s = server.raw(b"basura\r\n\r\n"); s.shutdown(socket.SHUT_WR); read_all(s)
    check("sobrevive a basura", server.request("GET", "/")[0].status == 200)
    code, _, out = server.stop()
    check("SIGTERM termina con 0", code == 0, out)
    lines = [json.loads(line) for line in out.splitlines()]
    check("todos los logs son JSON", len(lines) > 10)
    check("los logs omiten la query", "secreto" not in out)
    check("las sondas no ensucian los logs", "/health/" not in out)


def test_drain():
    server = Server()
    idle = server.raw(b"")
    s = server.raw(b"POST / HTTP/1.1\r\nHost: x\r\nContent-Type: application/x-www-form-urlencoded\r\n"
                   b"Content-Length: 8\r\n\r\nname")
    time.sleep(0.3)
    server.process.send_signal(signal.SIGTERM)
    time.sleep(0.5)
    try:
        socket.create_connection(("127.0.0.1", server.port), 1).close()
        refused = False
    except OSError:
        refused = True
    check("al apagar rechaza conexiones nuevas", refused)
    s.sendall(b"=Ana")
    answer = read_all(s).decode()
    check("al apagar termina lo que estaba en curso", "Hola, Ana" in answer, answer)
    check("y pide cerrar la conexion", "connection: close" in answer.lower())
    started = time.time()
    server.process.communicate(timeout=10)
    check("sale sin esperar a conexiones ociosas", server.process.returncode == 0 and time.time() - started < 3)
    idle.close()


def test_grace():
    server = Server(SHUTDOWN_GRACE_S="1")
    s = server.raw(b"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 8\r\n\r\nname")
    time.sleep(0.3)
    code, elapsed, out = server.stop()
    check("respeta el plazo de gracia", code == 0 and 0.8 < elapsed < 4 and "grace period expired" in out, out)
    s.close()


def workers_of(pid):
    try:
        with open(f"/proc/{pid}/task/{pid}/children") as f:
            return [int(child) for child in f.read().split()]
    except FileNotFoundError:
        return []


def wait_for(condition, timeout=5):
    deadline = time.time() + timeout
    while time.time() < deadline:
        if condition():
            return True
        time.sleep(0.05)
    return False


def answers(server, timeout):
    try:
        c = http.client.HTTPConnection("127.0.0.1", server.port, timeout=timeout)
        c.request("GET", "/health/live")
        return c.getresponse().status == 200
    except OSError:
        return False


def test_workers():
    # Un worker detenido con SIGSTOP equivale a uno ocupado en un handler lento.
    single = Server(WORKERS="1")
    wait_for(lambda: len(workers_of(single.process.pid)) == 1)
    (only,) = workers_of(single.process.pid)
    os.kill(only, signal.SIGSTOP)
    check("con un worker, uno bloqueado detiene el servicio", not answers(single, 1))
    os.kill(only, signal.SIGCONT)
    single.stop()

    server = Server(WORKERS="3")
    master = server.process.pid
    check("lanza los workers pedidos", wait_for(lambda: len(workers_of(master)) == 3), workers_of(master))
    first = workers_of(master)
    os.kill(first[0], signal.SIGSTOP)
    check("un worker bloqueado no detiene a los demás", all(answers(server, 2) for _ in range(20)))
    os.kill(first[0], signal.SIGCONT)

    os.kill(first[1], signal.SIGKILL)
    replaced = wait_for(lambda: len(workers_of(master)) == 3 and first[1] not in workers_of(master))
    check("reemplaza al worker que muere", replaced, workers_of(master))
    check("y sigue atendiendo", answers(server, 2))

    current = workers_of(master)
    code, _, out = server.stop()
    check("SIGTERM apaga al maestro y a los workers", code == 0 and not any(os.path.exists(f"/proc/{p}") for p in current), out)
    lines = [json.loads(line) for line in out.splitlines()]
    check("los logs dicen qué proceso escribe", all("pid" in line for line in lines))
    check("informa la muerte del worker", any(line["message"].startswith(f"worker {first[1]} exited") for line in lines), out)

    orphaned = Server(WORKERS="2")
    wait_for(lambda: len(workers_of(orphaned.process.pid)) == 2)
    children = workers_of(orphaned.process.pid)
    orphaned.process.kill()
    orphaned.process.communicate(timeout=5)
    check("si el maestro muere, los workers también", wait_for(lambda: not any(os.path.exists(f"/proc/{p}") for p in children)))


def test_cors():
    front = "http://localhost:5173"
    server = Server(CORS_ORIGINS=front)
    r, _ = server.request("OPTIONS", "/api/hello/Ana", headers={
        "Origin": front, "Access-Control-Request-Method": "GET", "Access-Control-Request-Headers": "content-type"})
    check("preflight CORS", r.status == 204 and r.getheader("Access-Control-Allow-Origin") == front
          and r.getheader("Access-Control-Allow-Methods") == "GET, HEAD, OPTIONS", r.headers)
    r, _ = server.request("GET", "/api/hello/Ana", headers={"Origin": front})
    check("GET con CORS", r.getheader("Access-Control-Allow-Origin") == front
          and r.getheader("Access-Control-Expose-Headers") == "X-Request-Id", r.headers)
    r, _ = server.request("GET", "/api/hello/Ana", headers={"Origin": "https://evil.example"})
    check("origen ajeno sin permiso", r.status == 200 and r.getheader("Access-Control-Allow-Origin") is None)
    server.stop()
    bad = subprocess.run([BINARY], env={**os.environ, "CORS_ORIGINS": "*",
                                         "CORS_CREDENTIALS": "true"}, capture_output=True, timeout=5)
    check("comodin con credenciales no arranca", bad.returncode == 1 and b"CORS_ORIGINS" in bad.stdout, bad)


def test_database():
    dead = "postgresql://nadie@127.0.0.1:1/nada"
    refused = subprocess.run([BINARY], env={**os.environ, "DATABASE_URL": dead}, capture_output=True, timeout=10)
    check("sin base no arranca: no puede aplicar las migraciones",
          refused.returncode == 1 and b"db.unavailable" in refused.stdout, refused)
    down = Server(DATABASE_URL=dead, DATABASE_MIGRATE="false")
    check("sin base, live sigue en 200", down.request("GET", "/health/live")[0].status == 200)
    started = time.time()
    r, body = down.request("GET", "/health/ready")
    check("sin base, ready responde 503 a tiempo", r.status == 503 and time.time() - started < 3, body)
    down.stop()
    check("las pruebas necesitan DATABASE_URL", "DATABASE_URL" in os.environ)
    if "DATABASE_URL" in os.environ:
        up = Server()
        check("con base, ready responde 200", up.request("GET", "/health/ready")[0].status == 200)
        up.stop()


def isolated_database(schema):
    """URL que trabaja en un esquema propio y recién creado, para no ensuciar la base de pruebas."""
    url = os.environ["DATABASE_URL"]
    subprocess.run(["psql", url, "-q", "-v", "ON_ERROR_STOP=1", "-c",
                    f"drop schema if exists {schema} cascade; create schema {schema}"],
                   check=True, capture_output=True)
    return url + ("&" if "?" in url else "?") + "options=-csearch_path%3D" + schema


def test_migrations():
    if "DATABASE_URL" not in os.environ:
        check("las migraciones necesitan DATABASE_URL", False)
        return
    import tempfile
    url = isolated_database("tf_e2e_migraciones")
    with tempfile.TemporaryDirectory() as directory:
        with open(os.path.join(directory, "0001_saludos.sql"), "w") as f:
            # La pausa asegura que las dos réplicas migren a la vez: sin el lock, una chocaría.
            f.write("select pg_sleep(1);\n"
                    "create table saludos (nombre text primary key, veces int not null default 0);\n")
        from concurrent.futures import ThreadPoolExecutor
        with ThreadPoolExecutor(2) as pool:
            replicas = list(pool.map(lambda _: Server(DATABASE_URL=url, MIGRATIONS_DIR=directory), range(2)))
        check("dos replicas arrancan con las mismas migraciones",
              all(r.request("GET", "/health/ready")[0].status == 200 for r in replicas))
        outputs = [r.stop()[2] for r in replicas]
        check("el advisory lock aplica la migracion una sola vez",
              sum(out.count("applied migration 0001_saludos.sql") for out in outputs) == 1, outputs)

        with open(os.path.join(directory, "0002_rota.sql"), "w") as f:
            f.write("create table a_medias (id int);\nesto no es sql;\n")
        env = {**os.environ, "DATABASE_URL": url, "MIGRATIONS_DIR": directory}
        bad = subprocess.run([BINARY], env=env, capture_output=True, timeout=20)
        check("una migracion rota impide arrancar",
              bad.returncode == 1 and b"migrations.failed" in bad.stdout and b"0002_rota.sql" in bad.stdout, bad)
        skipped = Server(DATABASE_URL=url, MIGRATIONS_DIR=directory, DATABASE_MIGRATE="false")
        check("DATABASE_MIGRATE=false no las aplica", skipped.request("GET", "/health/live")[0].status == 200)
        skipped.stop()


def test_startup_errors():
    bad = subprocess.run([BINARY], env={**os.environ, "PORT": "abc"}, capture_output=True, timeout=5)
    check("config invalida no arranca", bad.returncode == 1 and b"PORT" in bad.stdout, bad)
    bad = subprocess.run([BINARY], env={**os.environ, "WORKERS": "0"}, capture_output=True, timeout=5)
    check("sin workers no arranca", bad.returncode == 1 and b"WORKERS" in bad.stdout, bad)
    server = Server()
    busy = subprocess.run([BINARY], env={**os.environ, "PORT": str(server.port)}, capture_output=True, timeout=5)
    check("puerto ocupado no arranca", busy.returncode == 1 and b"server.start" in busy.stdout, busy)
    server.stop()


for test in (test_requests, test_drain, test_grace, test_workers, test_cors, test_database, test_migrations,
             test_startup_errors):
    test()
print(f"\n{len(failures)} fallidas")
sys.exit(bool(failures))
