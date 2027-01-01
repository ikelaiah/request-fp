"""Run FPCUnit with disposable loopback HTTPS servers and a private CA."""

import base64
import os
import select
import socket
import ssl
import subprocess
import sys
import tempfile
import threading
from contextlib import ExitStack
from pathlib import Path

from http_fixture import FixtureServer, RequestHandler


class TLSHandler(RequestHandler):
    def setup(self):
        super().setup()
        peer = self.connection.getpeercert()
        self.client_name = ""
        if peer:
            self.server.received_client.set()
            subject = dict(item for group in peer["subject"] for item in group)
            self.client_name = subject["commonName"]

    def end_headers(self):
        self.send_header("X-Fixture-SNI", self.connection.sni or "")
        self.send_header("X-Fixture-Client", self.client_name)
        super().end_headers()

    def parse_request(self):
        self.server.received_http.set()
        return super().parse_request()


def record_sni(connection, name, context):
    connection.sni = name


class TunnelProxy(RequestHandler):
    """Only relay to this test run's disposable loopback servers."""

    def do_CONNECT(self):
        self.close_connection = True
        if self.headers.get("Host") != self.path or any(
            key.lower() not in ("host", "proxy-authorization") for key in self.headers
        ):
            self.send_error(400)
            return
        if self.headers.get("Proxy-Authorization") != self.server.authorization:
            self.send_error(407, "private proxy diagnostic")
            return
        if self.path == "malformed.invalid:443":
            self.wfile.write(b"HTTP/1.1 200oops\r\n\r\n")
            return
        if self.path == "bad-header.invalid:443":
            self.wfile.write(b"HTTP/1.1 200 OK\r\nmissing colon\r\n\r\n")
            return
        if self.path == "oversized.invalid:443":
            self.wfile.write(b"HTTP/1.1 200 OK\r\nX-Large: " + b"x" * 65536 + b"\r\n\r\n")
            return
        if self.path == "truncated.invalid:443":
            self.wfile.write(b"HTTP/1.1 200 OK\r\n")
            return
        port = self.server.targets.get(self.path)
        if port is None:
            self.send_error(403)
            return
        with socket.create_connection(("127.0.0.1", port), timeout=5) as upstream:
            if self.path.startswith("127.0.0.1:"):
                self.wfile.write(b"HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 201 Created\r\n")
            else:
                self.wfile.write(b"HTTP/1.1 200 Connection established\r\n")
            self.wfile.write(b"X-Proxy-Only: private\r\n\r\n")
            peers = {upstream: self.connection, self.connection: upstream}
            while True:
                ready, _, _ = select.select(list(peers), [], [], 15)
                if not ready:
                    return
                for source in ready:
                    data = source.recv(16384)
                    if not data:
                        return
                    peers[source].sendall(data)


def certificates(directory):
    # Supply our own config even on machines without an openssl.cnf.
    config = directory / "openssl.cnf"
    config.write_text(
        "[req]\ndistinguished_name=dn\n[dn]\n"
        "[ca]\nbasicConstraints=critical,CA:TRUE\n"
        "keyUsage=critical,keyCertSign,cRLSign\n"
        "subjectKeyIdentifier=hash\n", encoding="ascii"
    )

    def openssl(*args):
        result = subprocess.run(
            ["openssl", *args], cwd=directory,
            env=dict(os.environ, OPENSSL_CONF=str(config)),
            capture_output=True, text=True,
        )
        if result.returncode:
            raise RuntimeError(result.stderr)

    for name in ("root", "issuer", "server", "device"):
        openssl("req", "-new", "-newkey", "rsa:2048", "-nodes",
                "-subj", "/CN=" + ("localhost" if name == "server" else name),
                "-keyout", name + ".key", "-out", name + ".csr")

    openssl("x509", "-req", "-in", "root.csr", "-signkey", "root.key",
            "-days", "2", "-extfile", config.name, "-extensions", "ca",
            "-out", "root.pem")
    openssl("x509", "-req", "-in", "issuer.csr", "-CA", "root.pem",
            "-CAkey", "root.key", "-set_serial", "2", "-days", "2",
            "-extfile", config.name, "-extensions", "ca", "-out", "issuer.pem")

    # A separate key and a leaf that needs the intermediate CA for client auth.
    (directory / "device.ext").write_text(
        "basicConstraints=critical,CA:FALSE\nextendedKeyUsage=clientAuth\n",
        encoding="ascii",
    )
    openssl("x509", "-req", "-in", "device.csr", "-CA", "issuer.pem",
            "-CAkey", "issuer.key", "-set_serial", "20", "-days", "2",
            "-extfile", "device.ext", "-out", "device.pem")
    chain = (directory / "device.pem").read_bytes() + (directory / "issuer.pem").read_bytes()
    (directory / "chain.pem").write_bytes(chain)
    (directory / "combined.pem").write_bytes(chain + (directory / "device.key").read_bytes())
    openssl("pkey", "-in", "device.key", "-aes-256-cbc", "-passout",
            "pass:fixture-only", "-out", "encrypted.key")

    for serial, (name, san, usage, days) in enumerate([
        ("dns", "DNS:localhost,DNS:origin.invalid", "serverAuth", "1"),
        ("ip", "IP:127.0.0.1,IP:::1", "serverAuth", "1"),
        ("wrong", "DNS:other.invalid", "serverAuth", "1"),
        ("expired", "DNS:localhost", "serverAuth", "0"),
        ("client", "DNS:localhost", "clientAuth", "1"),
    ], start=3):
        extensions = directory / "server.ext"
        extensions.write_text(
            "basicConstraints=critical,CA:FALSE\n"
            f"subjectAltName={san}\nextendedKeyUsage={usage}\n",
            encoding="ascii",
        )
        openssl("x509", "-req", "-in", "server.csr", "-CA", "issuer.pem",
                "-CAkey", "issuer.key", "-set_serial", str(serial),
                "-days", days, "-extfile", extensions.name, "-out", name + ".pem")
        path = directory / (name + ".pem")
        path.write_bytes(path.read_bytes() + (directory / "issuer.pem").read_bytes())
        yield name, path
        if name == "dns":
            for site in ("mtls", "optional", "untrusted"):
                yield site, path


def start_server(stack, server):
    thread = threading.Thread(target=server.serve_forever, args=(0.05,), daemon=True)
    thread.start()
    stack.callback(thread.join)
    stack.callback(server.shutdown)


def run(command):
    with tempfile.TemporaryDirectory(prefix="request-fp-tls-") as temp, ExitStack() as stack:
        directory = Path(temp)
        env = dict(os.environ, REQUEST_FP_TEST_CA=str(directory / "root.pem"))
        env["REQUEST_FP_TEST_CLIENT_CERT"] = str(directory / "chain.pem")
        env["REQUEST_FP_TEST_CLIENT_KEY"] = str(directory / "device.key")
        env["REQUEST_FP_TEST_CLIENT_PEM"] = str(directory / "combined.pem")
        # Keep loopback tests independent of the developer's proxy settings.
        for name in list(env):
            if name.lower() in ("http_proxy", "https_proxy", "no_proxy", "request_method"):
                del env[name]
        invalid_servers = []
        untrusted_servers = []
        targets = {}
        for name, path in certificates(directory):
            context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
            context.sni_callback = record_sni
            context.load_cert_chain(path, directory / "server.key")
            if name in ("mtls", "optional", "wrong", "untrusted"):
                context.load_verify_locations(cafile=str(directory / "root.pem"))
                context.verify_mode = ssl.CERT_REQUIRED if name == "mtls" else ssl.CERT_OPTIONAL
            if name == "optional":
                context.maximum_version = ssl.TLSVersion.TLSv1_2
            server = stack.enter_context(FixtureServer(("127.0.0.1", 0), TLSHandler))
            server.received_http = threading.Event()
            server.received_client = threading.Event()
            if name in ("wrong", "untrusted"):
                untrusted_servers.append(server)
            if name in ("wrong", "expired", "client"):
                invalid_servers.append(server)
            server.socket = context.wrap_socket(server.socket, server_side=True)
            start_server(stack, server)
            for host in ("localhost", "origin.invalid", "127.0.0.1", "[::1]"):
                targets[f"{host}:{server.server_port}"] = server.server_port
            env["REQUEST_FP_TEST_TLS_" + name.upper()] = str(server.server_port)
        auth = "Basic " + base64.b64encode(b"proxyuser:proxypass").decode("ascii")
        for key, authorization in (("PROXY", None), ("AUTH_PROXY", auth)):
            proxy = stack.enter_context(FixtureServer(("127.0.0.1", 0), TunnelProxy))
            proxy.targets = targets
            proxy.authorization = authorization
            start_server(stack, proxy)
            env["REQUEST_FP_TEST_" + key] = str(proxy.server_port)
        status = subprocess.call(command, env=env)
        if any(server.received_http.is_set() for server in invalid_servers):
            raise RuntimeError("HTTP data reached a server with an invalid certificate")
        if any(server.received_client.is_set() for server in untrusted_servers):
            raise RuntimeError("An unverified server received the client certificate")
        return status


if __name__ == "__main__":
    sys.exit(run(sys.argv[1:]))
