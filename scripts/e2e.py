#!/usr/bin/env python3
"""Pruebas de extremo a extremo contra el binario real. Solo biblioteca estándar.

Uso: scripts/e2e.py <binario>
"""
import base64, hashlib, http.client, http.server, json, os, signal, socket, subprocess, sys, threading, time
import urllib.parse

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
        env = {name: value.replace("{port}", str(self.port)) for name, value in env.items()}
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
        check("sin ALLOW_SIGNUP no hay registro abierto", up.request(
            "POST", "/api/users", '{"email":"x@example.com","password":"una contraseña larga"}',
            {"Content-Type": "application/json"})[0].status == 404)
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


def b64url(data):
    return base64.urlsafe_b64encode(data).rstrip(b"=").decode()


class FakeProvider:
    """Proveedor OIDC mínimo: discovery, /authorize simulado y /token que verifica PKCE de verdad."""

    def __init__(self, client_id, client_secret):
        self.client_id, self.client_secret = client_id, client_secret
        self.codes = {}
        self.email, self.verified, self.nonce_override = "ana@example.com", True, None
        provider = self

        class Handler(http.server.BaseHTTPRequestHandler):
            def log_message(self, *args):
                pass

            def reply(self, status, document):
                body = json.dumps(document).encode()
                self.send_response(status)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

            def do_GET(self):
                if self.path == "/.well-known/openid-configuration":
                    self.reply(200, {"issuer": provider.issuer, "authorization_endpoint": provider.issuer + "/authorize",
                                     "token_endpoint": provider.issuer + "/token"})
                else:
                    self.reply(404, {})

            def do_POST(self):
                form = urllib.parse.parse_qs(self.rfile.read(int(self.headers["Content-Length"])).decode())
                value = lambda name: form.get(name, [""])[0]
                grant = provider.codes.pop(value("code"), None)
                if (grant is None or value("client_id") != provider.client_id
                        or value("client_secret") != provider.client_secret
                        or b64url(hashlib.sha256(value("code_verifier").encode()).digest()) != grant["challenge"]
                        or value("redirect_uri") != grant["redirect_uri"]):
                    return self.reply(400, {"error": "invalid_grant"})
                now = int(time.time())
                claims = {"iss": provider.issuer, "sub": "fake-" + provider.email, "aud": provider.client_id,
                          "exp": now + 300, "iat": now, "nonce": provider.nonce_override or grant["nonce"],
                          "email": provider.email, "email_verified": provider.verified}
                token = b64url(b'{"alg":"RS256"}') + "." + b64url(json.dumps(claims).encode()) + ".firma"
                self.reply(200, {"id_token": token, "access_token": "x", "token_type": "Bearer"})

        self.server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        self.issuer = f"http://127.0.0.1:{self.server.server_address[1]}"
        threading.Thread(target=self.server.serve_forever, daemon=True).start()

    def authorize(self, location):
        """Lo que haría el usuario al aceptar en la pantalla del proveedor: devuelve la URL de retorno."""
        query = {k: v[0] for k, v in urllib.parse.parse_qs(urllib.parse.urlsplit(location).query).items()}
        code = b64url(os.urandom(16))
        self.codes[code] = {"challenge": query["code_challenge"], "nonce": query["nonce"],
                            "redirect_uri": query["redirect_uri"]}
        return query, query["redirect_uri"] + "?" + urllib.parse.urlencode({"code": code, "state": query["state"]})


def cookie_of(response):
    for name, value in response.getheaders():
        if name.lower() == "set-cookie" and value.startswith("__Host-tf_session="):
            return value.split(";")[0]
    return None


def test_auth():
    if "DATABASE_URL" not in os.environ:
        check("las sesiones necesitan DATABASE_URL", False)
        return
    provider = FakeProvider("hola", "secreto-de-prueba")
    server = Server(DATABASE_URL=isolated_database("tf_e2e_auth"), OIDC_PROVIDERS="fake",
                    OIDC_FAKE_ISSUER=provider.issuer, OIDC_FAKE_CLIENT_ID="hola",
                    OIDC_FAKE_CLIENT_SECRET="secreto-de-prueba", PUBLIC_URL="http://127.0.0.1:{port}",
                    ALLOW_SIGNUP="true")
    JSON = {"Content-Type": "application/json"}
    account = json.dumps({"email": "ana@example.com", "password": "una contraseña larga de verdad"})
    r, body = server.request("POST", "/api/users", account, JSON)
    check("registro", r.status == 201, body)
    ana = json.loads(body)["id"] if r.status == 201 else -1
    check("email repetido es 409", server.request("POST", "/api/users", account, JSON)[0].status == 409)
    weak = json.dumps({"email": "beto@example.com", "password": "corta"})
    check("contrasena corta es 422", server.request("POST", "/api/users", weak, JSON)[0].status == 422)

    wrong = json.dumps({"email": "ana@example.com", "password": "otra contraseña cualquiera"})
    check("login fallido es 401", server.request("POST", "/api/session", wrong, JSON)[0].status == 401)
    r, _ = server.request("POST", "/api/session", account, JSON)
    cookie = cookie_of(r)
    check("login con cookie de sesion", r.status == 204 and cookie is not None)
    header = next((v for n, v in r.getheaders() if n.lower() == "set-cookie"), "")
    check("cookie HttpOnly, Secure y SameSite=Lax", all(x in header for x in ("HttpOnly", "Secure", "SameSite=Lax")))
    check("sin sesion /api/me es 401", server.request("GET", "/api/me")[0].status == 401)
    r, body = server.request("GET", "/api/me", headers={"Cookie": cookie})
    me = json.loads(body) if r.status == 200 else {}
    check("con sesion /api/me responde", me.get("id") == ana and len(me.get("csrf", "")) == 43, body)
    check("logout sin token CSRF es 403",
          server.request("DELETE", "/api/session", headers={"Cookie": cookie})[0].status == 403)
    check("logout desde otro sitio es 403", server.request("DELETE", "/api/session", headers={
        "Cookie": cookie, "X-CSRF-Token": me.get("csrf", ""), "Origin": "https://evil.example"})[0].status == 403)
    r, _ = server.request("DELETE", "/api/session", headers={"Cookie": cookie, "X-CSRF-Token": me.get("csrf", "")})
    check("logout con token CSRF", r.status == 204)
    check("la sesion cerrada ya no vale", server.request("GET", "/api/me", headers={"Cookie": cookie})[0].status == 401)

    def oidc_login(return_to="/panel"):
        r, _ = server.request("GET", "/auth/oidc/fake/login?return_to=" + urllib.parse.quote(return_to))
        location = r.getheader("Location", "")
        query, callback = provider.authorize(location)
        path = urllib.parse.urlsplit(callback)
        return r, location, query, path.path + "?" + path.query

    r, location, query, callback = oidc_login()
    check("OIDC redirige al proveedor con PKCE S256", r.status == 303 and location.startswith(provider.issuer + "/authorize")
          and query.get("code_challenge_method") == "S256" and len(query.get("state", "")) == 43, location)
    r, _ = server.request("GET", callback)
    cookie = cookie_of(r)
    check("el retorno abre la sesion y vuelve a return_to", r.status == 303 and r.getheader("Location") == "/panel"
          and cookie is not None, r.headers)
    r, body = server.request("GET", "/api/me", headers={"Cookie": cookie or ""})
    check("la identidad se vinculo a la cuenta por email verificado",
          r.status == 200 and json.loads(body).get("id") == ana, body)
    check("repetir el retorno no vale (state de un solo uso)", server.request("GET", callback)[0].status == 400)
    forged = callback.replace("state=", "state=x")
    check("state falsificado", server.request("GET", forged)[0].status == 400)

    provider.nonce_override = "otro-nonce"
    _, _, _, callback = oidc_login()
    check("nonce distinto se rechaza", server.request("GET", callback)[0].status == 401)
    provider.nonce_override = None
    _, _, _, callback = oidc_login("https://evil.example/robar")
    check("return_to a otro sitio vuelve al inicio", server.request("GET", callback)[0].getheader("Location") == "/")
    provider.email = "nadie@example.com"
    _, _, _, callback = oidc_login()
    check("sin cuenta y sin OIDC_SIGNUP es 403", server.request("GET", callback)[0].status == 403)
    provider.email, provider.verified = "ana@example.com", False
    provider.codes.clear()
    check("proveedor desconocido es 404", server.request("GET", "/auth/oidc/otro/login")[0].status == 404)

    test_login_pages(server, ana)
    r, body = server.request("POST", "/oauth/token", "grant_type=client_credentials",
                             {**FORM, "Authorization": "Basic dGZjX25hZGllOnNlY3JldG8="})
    check("token de cliente inexistente: 401 invalid_client", r.status == 401
          and json.loads(body).get("error") == "invalid_client" and r.getheader("Cache-Control") == "no-store", body)
    r, _ = server.request("GET", "/api/me", headers={"Authorization": "Bearer inventado"})
    check("Bearer invalido: 401 con WWW-Authenticate", r.status == 401
          and "invalid_token" in (r.getheader("WWW-Authenticate") or ""))
    server.stop()

    proxied = Server(DATABASE_URL=isolated_database("tf_e2e_proxy"), FORWARDED_IP_HEADER="X-Real-IP")
    for i in range(20):
        attempt = json.dumps({"email": f"intento{i}@example.com", "password": "una contraseña larga de verdad"})
        proxied.request("POST", "/api/session", attempt, {**JSON, "X-Real-IP": "198.51.100.9"})
    late = json.dumps({"email": "otro@example.com", "password": "una contraseña larga de verdad"})
    check("20 fallos desde una IP la bloquean (X-Real-IP)",
          proxied.request("POST", "/api/session", late, {**JSON, "X-Real-IP": "198.51.100.9"})[0].status == 429)
    check("otra IP sigue pudiendo intentar",
          proxied.request("POST", "/api/session", late, {**JSON, "X-Real-IP": "198.51.100.10"})[0].status == 401)
    proxied.stop()


def csrf_in(html):
    import re
    found = re.search(rb'name="_csrf" value="([A-Za-z0-9_-]{43})"', html)
    return found.group(1).decode() if found else ""


def test_login_pages(server, ana):
    password = "una contraseña larga de verdad"
    r, body = server.request("GET", "/entrar")
    check("pagina de login", r.status == 200 and b'type="password"' in body and b"<form" in body)
    r, _ = server.request("GET", "/panel")
    check("el panel sin sesion manda al login", r.status == 303 and r.getheader("Location") == "/entrar")
    form = urllib.parse.urlencode({"email": "ana@example.com", "password": "equivocada pero larga"})
    r, body = server.request("POST", "/entrar", form, FORM)
    check("login HTML fallido muestra el error", r.status == 401 and b'role="alert"' in body
          and b'value="ana@example.com"' in body, body)
    form = urllib.parse.urlencode({"email": "<script>@x.com", "password": "x"})
    r, body = server.request("POST", "/entrar", form, FORM)
    check("el email devuelto va escapado", b"<script>" not in body and b"&lt;script&gt;" in body)
    form = urllib.parse.urlencode({"email": "ana@example.com", "password": password})
    r, _ = server.request("POST", "/entrar", form, FORM)
    cookie = cookie_of(r)
    check("login HTML abre la sesion y va al panel", r.status == 303 and r.getheader("Location") == "/panel"
          and cookie is not None)
    r, body = server.request("GET", "/panel", headers={"Cookie": cookie})
    csrf = csrf_in(body)
    check("el panel muestra la cuenta y trae el token CSRF", r.status == 200 and b"ana@example.com" in body
          and len(csrf) == 43, body[:300])
    check("el panel no muestra el formulario de clave", b'name="nueva"' not in body and b'href="/panel/clave"' in body)
    r, _ = server.request("GET", "/entrar", headers={"Cookie": cookie})
    check("con sesion, /entrar va al panel", r.status == 303 and r.getheader("Location") == "/panel")
    r, body = server.request("GET", "/panel/clave", headers={"Cookie": cookie})
    check("el formulario de clave tiene su pagina", r.status == 200 and b'name="nueva"' in body and csrf_in(body) == csrf)
    check("y sin sesion pide entrar", server.request("GET", "/panel/clave")[0].status == 303)

    new = "otra contraseña también larga"
    change = {"actual": password, "nueva": new, "repetida": new}
    r, _ = server.request("POST", "/panel/clave", urllib.parse.urlencode(change), {**FORM, "Cookie": cookie})
    check("cambiar la clave sin token CSRF es 403", r.status == 403)
    r, body = server.request("POST", "/panel/clave", urllib.parse.urlencode({**change, "repetida": "distinta pero larga",
                             "_csrf": csrf}), {**FORM, "Cookie": cookie})
    check("las nuevas deben coincidir", r.status == 422)
    r, _ = server.request("POST", "/panel/clave", urllib.parse.urlencode({**change, "_csrf": csrf}),
                          {**FORM, "Cookie": cookie})
    renewed = cookie_of(r)
    check("cambia la clave y renueva la sesion", r.status == 303 and renewed is not None and renewed != cookie
          and r.getheader("Location") == "/panel?clave=cambiada")
    r, body = server.request("GET", "/panel?clave=cambiada", headers={"Cookie": renewed or ""})
    check("el panel confirma el cambio", r.status == 200 and "Contraseña cambiada".encode() in body)
    check("la sesion anterior quedo cerrada", server.request("GET", "/panel", headers={"Cookie": cookie})[0].status == 303)
    old = urllib.parse.urlencode({"email": "ana@example.com", "password": password})
    check("la clave vieja ya no entra", server.request("POST", "/entrar", old, FORM)[0].status == 401)

    r, body = server.request("GET", "/panel", headers={"Cookie": renewed or ""})
    csrf = csrf_in(body)
    r, _ = server.request("POST", "/salir", "", {**FORM, "Cookie": renewed or ""})
    check("salir sin token CSRF es 403", r.status == 403)
    r, _ = server.request("POST", "/salir", urllib.parse.urlencode({"_csrf": csrf}), {**FORM, "Cookie": renewed or ""})
    check("salir cierra la sesion y vuelve al login", r.status == 303 and r.getheader("Location") == "/entrar")
    check("tras salir el panel pide entrar", server.request("GET", "/panel", headers={"Cookie": renewed or ""})[0].status == 303)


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
             test_auth, test_startup_errors):
    test()
print(f"\n{len(failures)} fallidas")
sys.exit(bool(failures))
