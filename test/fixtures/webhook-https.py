"""Temporary dual-stack HTTPS receiver for the reserved .localhost test origin."""
import base64
import hashlib
import hmac
import json
from pathlib import Path
import socket
import socketserver
import ssl
import subprocess
import sys
from threading import Thread

KEY = bytes(range(24))
first_event = None


class Handler(socketserver.BaseRequestHandler):
    def handle(self):
        global first_event
        self.request.settimeout(12)
        assert self.request.getsockname()[:2] == self.server.server_address[:2]
        try:
            tls = self.server.tls.wrap_socket(self.request, server_side=True)
        except (ssl.SSLError, ConnectionResetError):
            return
        with tls, tls.makefile("rb") as inp:
            start = inp.readline(4096)
            if not start:
                return
            method, path, _ = start.strip().split()
            fields = headers(inp)
            if (method, path) == (b"GET", b"/pin"):
                address, port = tls.getsockname()[:2]
                assert fields[b"host"] == tls.sni + b":" + str(port).encode()
                respond(tls, b"200 OK", address.encode())
                return
            raw = inp.read(int(fields[b"content-length"]))
            signed = b".".join([fields[b"webhook-id"], fields[b"webhook-timestamp"], raw])
            expected = b"v1," + base64.b64encode(hmac.digest(KEY, signed, hashlib.sha256))
            assert method == b"POST" and fields[b"host"] == tls.sni == b"callback.localhost"
            assert hmac.compare_digest(fields[b"webhook-signature"], expected)
            if path == b"/redirect":
                tls.sendall(b"HTTP/1.1 302 Found\r\nLocation: https://denied.localhost/\r\n"
                            b"Content-Length: 0\r\n\r\n")
            elif path == b"/large":
                tls.sendall(b"HTTP/1.1 200 OK\r\nConnection: close\r\n\r\n" + b"x" * 8192)
            elif path == b"/gone":
                respond(tls, b"410 Gone", b"x" * 8192)
            elif path == b"/stall":
                print("waiting", flush=True)
                # Wait for cancellation or the client's deadline to close the real connection.
                try:
                    assert not tls.recv(1)
                except (ssl.SSLError, ConnectionResetError):
                    pass
                print("closed", flush=True)
            else:
                body = json.loads(raw)
                if body.get("type") == "verification":
                    assert fields[b"webhook-id"] == b"msg_verification_" + body["challenge"].encode()
                    if path == b"/verify?q=%2F":
                        print("verified resource", flush=True)
                    echo = json.dumps({"challenge": body["challenge"]}).encode()
                    respond(tls, b"200 OK", echo.ljust(8192) if path == b"/oversized-echo" else echo)
                else:
                    assert fields[b"webhook-id"] == body["eventId"].encode()
                    assert fields[b"x-mcp-subscription-id"].startswith(b"sub_")
                    event = fields[b"webhook-id"], raw
                    if first_event is None:
                        first_event = event
                        print("lost response", flush=True)
                        return
                    assert event == first_event
                    respond(tls, b"200 OK", b"")
                    print("same signed event", flush=True)


def headers(inp):
    fields = {}
    for line in iter(lambda: inp.readline(4096), b""):
        line = line.strip()
        if not line:
            break
        name, value = line.split(b":", 1)
        fields[name.lower()] = value.strip()
    return fields


def respond(tls, status, body):
    tls.sendall(b"HTTP/1.1 " + status + b"\r\nContent-Length: "
                + str(len(body)).encode() + b"\r\n\r\n" + body)


def certificate(directory):
    conf = directory / "openssl.conf"
    conf.write_text("[req]\ndistinguished_name=dn\nx509_extensions=ext\nprompt=no\n"
                    "[dn]\nCN=fixture certificate\n"
                    "[ext]\nbasicConstraints=critical,CA:TRUE\nsubjectAltName=DNS:callback.localhost\n")
    subprocess.run(["openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                    "-config", conf, "-keyout", directory / "key.pem", "-out", directory / "ca.pem"],
                   check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain(directory / "ca.pem", directory / "key.pem")
    def record_sni(peer, name, _):
        peer.sni = name.lower().encode("ascii")
        print("SNI " + name, flush=True)

    context.set_servername_callback(record_sni)
    return context


class Origin(socketserver.ThreadingTCPServer):
    daemon_threads = True


class IPv6Origin(Origin):
    address_family = socket.AF_INET6


context = certificate(Path(sys.argv[1]))
with Origin(("127.0.0.1", 0), Handler) as ipv4:
    port = ipv4.server_address[1]
    with IPv6Origin(("::1", port), Handler) as ipv6:
        ipv4.tls = ipv6.tls = context
        Thread(target=ipv6.serve_forever, daemon=True).start()
        print(port, flush=True)
        ipv4.serve_forever()
