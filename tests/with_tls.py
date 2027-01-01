"""Run FPCUnit with disposable loopback HTTPS servers and a private CA."""

import os
import ssl
import subprocess
import sys
import tempfile
import threading
from contextlib import ExitStack
from pathlib import Path

from http_fixture import FixtureServer, RequestHandler


class TLSHandler(RequestHandler):
    def parse_request(self):
        self.server.received_http.set()
        return super().parse_request()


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

    for name in ("root", "issuer", "server"):
        openssl("req", "-new", "-newkey", "rsa:2048", "-nodes",
                "-subj", "/CN=" + ("localhost" if name == "server" else name),
                "-keyout", name + ".key", "-out", name + ".csr")

    openssl("x509", "-req", "-in", "root.csr", "-signkey", "root.key",
            "-days", "2", "-extfile", config.name, "-extensions", "ca",
            "-out", "root.pem")
    openssl("x509", "-req", "-in", "issuer.csr", "-CA", "root.pem",
            "-CAkey", "root.key", "-set_serial", "2", "-days", "2",
            "-extfile", config.name, "-extensions", "ca", "-out", "issuer.pem")

    for serial, (name, san, usage, days) in enumerate([
        ("dns", "DNS:localhost", "serverAuth", "1"),
        ("ip", "IP:127.0.0.1", "serverAuth", "1"),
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


def run(command):
    with tempfile.TemporaryDirectory(prefix="request-fp-tls-") as temp, ExitStack() as stack:
        directory = Path(temp)
        env = dict(os.environ, REQUEST_FP_TEST_CA=str(directory / "root.pem"))
        invalid_servers = []
        for name, path in certificates(directory):
            context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
            context.load_cert_chain(path, directory / "server.key")
            server = stack.enter_context(FixtureServer(("127.0.0.1", 0), TLSHandler))
            server.received_http = threading.Event()
            if name in ("wrong", "expired", "client"):
                invalid_servers.append(server)
            server.socket = context.wrap_socket(server.socket, server_side=True)
            thread = threading.Thread(target=server.serve_forever, args=(0.05,), daemon=True)
            thread.start()
            stack.callback(thread.join)
            stack.callback(server.shutdown)
            env["REQUEST_FP_TEST_TLS_" + name.upper()] = str(server.server_port)
        status = subprocess.call(command, env=env)
        if any(server.received_http.is_set() for server in invalid_servers):
            raise RuntimeError("HTTP data reached a server with an invalid certificate")
        return status


if __name__ == "__main__":
    sys.exit(run(sys.argv[1:]))
