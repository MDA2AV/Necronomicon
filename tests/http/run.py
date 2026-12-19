#!/usr/bin/env python3
"""HTTP/1.1 tests for Necronomicon, against examples/hello over raw sockets.

Usage: python3 tests/http/run.py <path to the built hello example>
Starts it with one worker on NEC_PORT (default 18080) and reports each check.
"""
import functools, os, socket, subprocess, sys, time, threading
print = functools.partial(print, flush=True)

BIN = sys.argv[1] if len(sys.argv) > 1 else "build/hello"
PORT = int(os.environ.get("NEC_PORT", "18080"))
PASS = FAIL = 0


def check(name, ok, detail=""):
    global PASS, FAIL
    if ok:
        PASS += 1
        print(f"  PASS {name}")
    else:
        FAIL += 1
        print(f"  FAIL {name}: {detail}")


def conn():
    s = socket.create_connection(("127.0.0.1", PORT), timeout=5)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
    return s


def read_response(s, buf=b"", head_only=False):
    """One response from s: (status, headers dict, body, rest of buf)."""
    while b"\r\n\r\n" not in buf:
        d = s.recv(65536)
        if not d:
            raise EOFError("closed before a response")
        buf += d
    head, buf = buf.split(b"\r\n\r\n", 1)
    lines = head.decode("latin-1").split("\r\n")
    status = int(lines[0].split(" ")[1])
    hdrs = {}
    for l in lines[1:]:
        k, v = l.split(":", 1)
        hdrs[k.strip().lower()] = v.strip()
    n = 0 if head_only else int(hdrs.get("content-length", "0"))
    while len(buf) < n:
        d = s.recv(65536)
        if not d:
            raise EOFError("closed inside a body")
        buf += d
    return status, hdrs, buf[:n], buf[n:]


def ask(raw, head_only=False):
    s = conn()
    s.sendall(raw)
    try:
        st, h, b, _ = read_response(s, head_only=head_only)
    finally:
        s.close()
    return st, h, b


def closed_after(s):
    """True when the peer closes s within a second."""
    s.settimeout(1)
    try:
        return s.recv(1) == b""
    except (socket.timeout, ConnectionResetError):
        return False


def get(path, extra=b""):
    return ask(b"GET " + path + b" HTTP/1.1\r\nHost: t\r\n" + extra + b"\r\n")


def main():
    env = dict(os.environ, NEC_WORKERS="1", NEC_PORT=str(PORT))
    proc = subprocess.Popen([BIN], env=env, stderr=subprocess.DEVNULL, start_new_session=True)
    try:
        for _ in range(100):
            try:
                socket.create_connection(("127.0.0.1", PORT), timeout=1).close()
                break
            except OSError:
                time.sleep(0.05)
        run()
    finally:
        proc.terminate()
        proc.wait(5)
    print(f"=== {PASS} passed, {FAIL} failed ===")
    sys.exit(1 if FAIL else 0)


def run():
    print("[routes]")
    st, h, b = get(b"/")
    check("GET / is 200 text/plain", st == 200 and h.get("content-type") == "text/plain" and b.startswith(b"Ph'nglui"), (st, h, b))
    check("Server and Date headers", h.get("server") == "Necronomicon" and h.get("date", "").endswith("GMT"), h)
    st, h, b = get(b"/sum?a=13&b=42")
    check("query parameters bound", (st, b) == (200, b"55"), (st, b))
    st, h, b = get(b"/sum?b=42&x=1&a=-50")
    check("in any order, negative, among others", (st, b) == (200, b"-8"), (st, b))
    st, h, b = get(b"/sum?a=7")
    check("a missing parameter is zero", (st, b) == (200, b"7"), (st, b))
    st, h, b = get(b"/nope")
    check("no route: 404", st == 404 and b == b"", (st, b))
    st, h, b = ask(b"DELETE /sum HTTP/1.1\r\nHost: t\r\n\r\n")
    check("a route for another method: 405", st == 405, st)
    st, h, b = ask(b"GET http://example.com/sum?a=1&b=2 HTTP/1.1\r\nHost: t\r\n\r\n")
    check("absolute-form target", (st, b) == (200, b"3"), (st, b))
    st, h, b = ask(b"HEAD / HTTP/1.1\r\nHost: t\r\n\r\n", head_only=True)
    check("HEAD: GET's headers, no body", st == 200 and h.get("content-length") == "51", (st, h))

    print("[bodies]")
    st, h, b = ask(b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 5\r\n\r\nhello")
    check("Content-Length body", b == b"hello", b)
    st, h, b = ask(b"POST /echo HTTP/1.1\r\nhost: t\r\ncontent-length: 3\r\n\r\nabc")
    check("lower-case header names", b == b"abc", b)
    st, h, b = ask(b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\n\r\n"
                   b"3;ext=1\r\nabc\r\n1A\r\nabcdefghijklmnopqrstuvwxyz\r\n0\r\nX-Trailer: 1\r\n\r\n")
    check("chunked, with extensions and trailers", b == b"abc" + b"abcdefghijklmnopqrstuvwxyz", b)
    st, h, b = ask(b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 0\r\n\r\n")
    check("empty body", (st, b) == (200, b""), (st, b))
    big = os.urandom(1 << 20)
    st, h, b = ask(b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: %d\r\n\r\n" % len(big) + big)
    check("1 MiB body echoed", b == big, len(b))
    chunks = b"".join(b"%x\r\n" % len(big[i:i + 70000]) + big[i:i + 70000] + b"\r\n" for i in range(0, len(big), 70000))
    st, h, b = ask(b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\n\r\n" + chunks + b"0\r\n\r\n")
    check("1 MiB chunked body echoed", b == big, len(b))
    s = conn()
    s.sendall(b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 4\r\nExpect: 100-continue\r\n\r\n")
    s.settimeout(2)
    first = s.recv(100)
    s.sendall(b"ping")
    st, h, b, _ = read_response(s)
    s.close()
    check("Expect: 100-continue", first == b"HTTP/1.1 100 Continue\r\n\r\n" and b == b"ping", (first, b))

    print("[connections]")
    s = conn()
    s.sendall(b"".join(b"GET /sum?a=%d&b=1 HTTP/1.1\r\nHost: t\r\n\r\n" % i for i in range(50)))
    buf, got = b"", []
    for _ in range(50):
        st, h, b, buf = read_response(s, buf)
        got.append(int(b))
    s.close()
    check("50 pipelined requests, in order", got == list(range(1, 51)), got[:5])
    req = b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nab\r\n0\r\n\r\n"
    s = conn()
    for i in range(len(req)):
        s.sendall(req[i:i + 1])
        time.sleep(0.002)
    st, h, b, _ = read_response(s)
    s.close()
    check("a chunked request a byte at a time", b == b"ab", b)
    s = conn()
    s.sendall(b"GET / HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n")
    st, h, b, _ = read_response(s)
    check("Connection: close is answered, then closed", h.get("connection") == "close" and closed_after(s), h)
    s.close()
    s = conn()
    s.sendall(b"GET / HTTP/1.0\r\n\r\n")
    st, h, b, _ = read_response(s)
    check("HTTP/1.0 closes by default", closed_after(s), h)
    s.close()
    s = conn()
    s.sendall(b"GET / HTTP/1.0\r\nConnection: keep-alive\r\n\r\n")
    st, h, b, rest = read_response(s)
    s.sendall(b"GET /sum?a=1&b=1 HTTP/1.0\r\nConnection: keep-alive\r\n\r\n")
    st2, h2, b2, _ = read_response(s, rest)
    s.close()
    check("HTTP/1.0 keep-alive", h.get("connection") == "keep-alive" and b2 == b"2", (h, b2))

    print("[refusals]")
    for name, raw, want in [
        ("no Host in HTTP/1.1", b"GET / HTTP/1.1\r\n\r\n", 400),
        ("two Hosts", b"GET / HTTP/1.1\r\nHost: a\r\nHost: b\r\n\r\n", 400),
        ("space before the colon", b"GET / HTTP/1.1\r\nHost : t\r\n\r\n", 400),
        ("a folded header", b"GET / HTTP/1.1\r\nHost: t\r\n x\r\n\r\n", 400),
        ("Content-Length and chunked", b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 3\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n", 400),
        ("a bad Content-Length", b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 1x\r\n\r\n", 400),
        ("a bad chunk size", b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n", 400),
        ("an unknown coding", b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: gzip\r\n\r\n", 501),
        ("an unknown method", b"BREW / HTTP/1.1\r\nHost: t\r\n\r\n", 501),
        ("HTTP/2.0", b"GET / HTTP/2.0\r\nHost: t\r\n\r\n", 505),
        ("a body over the limit", b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 999999999\r\n\r\n", 413),
        ("65 headers", b"GET / HTTP/1.1\r\nHost: t\r\n" + b"".join(b"X-%d: 1\r\n" % i for i in range(64)) + b"\r\n", 431),
        ("a head over 64 KiB", b"GET / HTTP/1.1\r\nHost: t\r\nX-Big: " + b"a" * 70000 + b"\r\n\r\n", 431),
    ]:
        s = conn()
        try:
            s.sendall(raw)
            st, h, b, _ = read_response(s)
            check(f"{name}: {want}, then closed", st == want and closed_after(s), (st, h))
        except (EOFError, ConnectionResetError, BrokenPipeError) as e:
            check(f"{name}: {want}, then closed", False, repr(e))
        finally:
            s.close()

    print("[answering later]")
    t = time.monotonic()
    st, h, b = get(b"/wait/120")
    dt = time.monotonic() - t
    check("/wait/120 waits 120 ms", b == b"120" and 0.12 <= dt < 0.5, (b, dt))
    st, h, b = get(b"/wait/0")
    check("/wait/0 answers at once", b == b"0", b)
    results = {}

    def one(ms):
        t0 = time.monotonic()
        _, _, body = get(b"/wait/%d" % ms)
        results[ms] = (body, time.monotonic() - t0)
    threads = [threading.Thread(target=one, args=(ms,)) for ms in range(50, 450, 25)]
    [x.start() for x in threads]
    [x.join() for x in threads]
    ok = all(results[ms][0] == str(ms).encode() and results[ms][1] >= ms / 1000 for ms in results)
    check("16 overlapping waits, each its own", ok and len(results) == 16, results)
    s = conn()
    s.sendall(b"GET /wait/100 HTTP/1.1\r\nHost: t\r\n\r\nGET /sum?a=2&b=2 HTTP/1.1\r\nHost: t\r\n\r\n")
    st, h, b, rest = read_response(s)
    st2, h2, b2, _ = read_response(s, rest)
    s.close()
    check("a request pipelined behind a wait comes after it", (b, b2) == (b"100", b"4"), (b, b2))
    s = conn()
    s.sendall(b"GET /wait/200 HTTP/1.1\r\nHost: t\r\n\r\n")
    s.close()
    time.sleep(0.3)
    st, h, b = get(b"/sum?a=1&b=1")
    check("a connection gone while it waited", b == b"2", b)


if __name__ == "__main__":
    main()
