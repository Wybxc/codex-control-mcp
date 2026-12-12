"""Loopback CONNECT and TLS fixture. It never resolves or forwards a target."""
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
import time
from threading import Thread

EXPECTED = {b"1.1.1.1:443", b"[2606:4700::1111]:443"}
KEY = bytes(range(24))


class Handler(socketserver.BaseRequestHandler):
    def handle(self):
        sock = self.request
        sock.settimeout(10)
        if self.server.connect:
            with sock.makefile("rb", buffering=0) as inp:
                method, authority, _ = inp.readline(4096).strip().split()
                headers(inp)
            print(authority.decode("ascii"), flush=True)
            if method != b"CONNECT" or authority not in EXPECTED:
                sock.sendall(b"HTTP/1.1 403 Forbidden\r\nContent-Length: 0\r\n\r\n")
                return
            sock.sendall(b"HTTP/1.1 200 Connection Established\r\n\r\n")
        try:
            tls = self.server.tls.wrap_socket(sock, server_side=True)
        except (ssl.SSLError, ConnectionResetError):
            # The hostname or trust store mismatch cases stop at TLS.
            return
        with tls, tls.makefile("rb") as inp:
            start = inp.readline(4096)
            if not start:
                return
            method, path, _ = start.strip().split()
            fields = headers(inp)
            if not self.server.connect:
                tls.sendall(b"HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\npinned")
                return
            raw = inp.read(int(fields[b"content-length"]))
            signed = b".".join([fields[b"webhook-id"], fields[b"webhook-timestamp"], raw])
            expected = b"v1," + base64.b64encode(hmac.digest(KEY, signed, hashlib.sha256))
            assert method == b"POST" and fields[b"host"].lower() == b"callback.test"
            assert fields[b"x-mcp-subscription-id"] == b"sub-test"
            assert hmac.compare_digest(fields[b"webhook-signature"], expected)
            if path == b"/redirect":
                tls.sendall(b"HTTP/1.1 302 Found\r\nLocation: https://redirect.test/\r\n"
                            b"Content-Length: 0\r\n\r\n")
            elif path == b"/large":
                # Omit Content-Length so the Bridge also exercises its own read cap.
                tls.sendall(b"HTTP/1.1 200 OK\r\nConnection: close\r\n\r\n" + b"x" * 8192)
            elif path == b"/slow":
                time.sleep(10)
            else:
                response = json.dumps({"challenge": json.loads(raw)["challenge"]}).encode()
                tls.sendall(b"HTTP/1.1 200 OK\r\nContent-Length: " + str(len(response)).encode()
                            + b"\r\n\r\n" + response)


def headers(inp):
    fields = {}
    for line in iter(lambda: inp.readline(4096), b""):
        line = line.strip()
        if not line:
            break
        name, value = line.split(b":", 1)
        fields[name.lower()] = value.strip()
    return fields


def certificate(directory):
    conf = directory / "openssl.conf"
    conf.write_text("[req]\ndistinguished_name=dn\nx509_extensions=ext\nprompt=no\n"
                    "[dn]\nCN=fixture certificate\n"
                    "[ext]\nbasicConstraints=critical,CA:TRUE\nsubjectAltName=DNS:callback.test\n")
    subprocess.run(["openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                    "-config", conf, "-keyout", directory / "key.pem", "-out", directory / "ca.pem"],
                   check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain(directory / "ca.pem", directory / "key.pem")
    context.set_servername_callback(lambda _, name, __: print("SNI " + str(name), flush=True))
    return context


class Fixture(socketserver.ThreadingTCPServer):
    daemon_threads = True


context = certificate(Path(sys.argv[1]))
with Fixture(("127.0.0.1", 0), Handler) as proxy, Fixture(("127.0.0.1", 0), Handler) as direct:
    for server, connect in [(proxy, True), (direct, False)]:
        server.tls = context
        server.connect = connect
        print(server.server_address[1], flush=True)
    Thread(target=direct.serve_forever, daemon=True).start()
    proxy.serve_forever()
