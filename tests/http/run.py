#!/usr/bin/env python3
"""HTTP/1.1 tests for Necronomicon, against tests/http/testapp over raw sockets.

Usage: python3 tests/http/run.py <path to the built test app>
Starts it with one worker on NEC_PORT (default 18080), and TLS on 18443 with a
throwaway certificate when openssl is there, and reports each check.
"""
import functools, os, socket, subprocess, sys, time, threading
print = functools.partial(print, flush=True)

BIN = sys.argv[1] if len(sys.argv) > 1 else "build/testapp"
PORT = int(os.environ.get("NEC_PORT", "18080"))
TLS_PORT = PORT + 363
TLS_DIR = "/tmp/necro-tests-tls"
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


def make_cert():
    """A throwaway certificate, or None without openssl."""
    os.makedirs(TLS_DIR, exist_ok=True)
    crt, key = TLS_DIR + "/server.crt", TLS_DIR + "/server.key"
    try:
        subprocess.run(["openssl", "req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:prime256v1",
                        "-nodes", "-keyout", key, "-out", crt, "-days", "1", "-subj", "/CN=localhost"],
                       check=True, capture_output=True)
    except (OSError, subprocess.CalledProcessError):
        return None
    return crt, key


def main():
    env = dict(os.environ, NEC_WORKERS="1", NEC_PORT=str(PORT))
    cert = make_cert()
    if cert:
        env.update(NEC_TLS_PORT=str(TLS_PORT), NEC_TLS_CERT=cert[0], NEC_TLS_KEY=cert[1])
    proc = subprocess.Popen([BIN], env=env, stderr=subprocess.DEVNULL, start_new_session=True)
    try:
        for _ in range(100):
            try:
                socket.create_connection(("127.0.0.1", PORT), timeout=1).close()
                break
            except OSError:
                time.sleep(0.05)
        run()
        run_gzip()
        if cert:
            run_tls()
        else:
            print("[tls] skipped: no openssl")
    finally:
        proc.terminate()
        proc.wait(5)
    print(f"=== {PASS} passed, {FAIL} failed ===")
    sys.exit(1 if FAIL else 0)


def run():
    print("[routes]")
    st, h, b = get(b"/")
    check("GET / is 200 text/plain", st == 200 and h.get("content-type") == "text/plain" and b.startswith(b"Ph'nglui"), (st, h, b))
    check("a Date header, no Server header", h.get("server") is None and h.get("date", "").endswith("GMT"), h)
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

    print("[middleware]")
    st, h, b = get(b"/")
    check("an after-middleware adds its header", h.get("x-stamp") == "after", h)
    st, h, b = get(b"/blocked")
    check("a before-middleware answers, and no route runs", st == 403 and h.get("x-stamp") is None, (st, h))

    print("[bodies]")
    with open("/tmp/necro-test-file.txt", "wb") as f:
        f.write(b"From the Necronomicon\n" * 5000)
    st, h, b = get(b"/file")
    check("a file as the body", st == 200 and b == b"From the Necronomicon\n" * 5000, (st, len(b)))
    os.unlink("/tmp/necro-test-file.txt")
    st, h, b = get(b"/file")
    check("a file that is not there: 404", st == 404, st)
    doc = b'{"a":[1,2.5,"x\\n"],"b":{"c":null,"d":true}}'
    st, h, b = ask(b"POST /json HTTP/1.1\r\nHost: t\r\nContent-Length: %d\r\n\r\n" % len(doc) + doc)
    import json as _json
    check("a JSON body, parsed and written back", st == 200 and _json.loads(b) == _json.loads(doc), (st, b))
    st, h, b = ask(b"POST /json HTTP/1.1\r\nHost: t\r\nContent-Length: 5\r\n\r\n{nope")
    check("a body that is not JSON: 400", st == 400, st)
    st, h, b = get(b"/shape")
    want = {"id": -12345, "big": 9007199254740991, 'na"me': 'say "hi"\n\\ end', "ok": True, "no": False,
            "tags": ["a", "bb", ""], "inner": {"a": 0, "deeper": {"b": 99999}},
            "kids": [{"n": 7, "s": "xy"}, {"n": 2147483647, "s": "zzzz"}], "last": 42}
    try:
        got = _json.loads(b)
    except ValueError:
        got = b
    check("a record written by its shape", st == 200 and got == want, (st, b[:300]))
    st, h, b = get(b"/shape2")
    want = {"i1": 0, "i2": 9, "i3": 10, "i4": 9999, "i5": 10000, "i6": 99999999, "i7": 100000000,
            "i8": 2147483647, "i9": -2147483648, "i10": -1, "i11": -10000,
            "l1": 2147483648, "l2": -2147483649, "l3": -9223372036854775808, "l4": 5, "l5": -5,
            "none": [], "after": 3, "k\x01x": 9, "a-key-of-forty-bytes-0123456789-abcdefgh": 10,
            "o": {"long": "abcdefghijklmnopqrstuvwxyz0123456789ABCD"},
            "pm": "plain words", "pms": ["x", 'q"'],
            "short": "12345678", "empty": "", "nokids": [],
            "kids": [{"name": "kid", "grand": [{"g": 1}, {"g": 11}], "words": ["w", 'a"b']},
                     {"name": "kid", "grand": [], "words": ["w"]},
                     {"name": "kid", "grand": [{"g": 3}], "words": []}],
            "tail": "end"}
    try:
        got = _json.loads(b)
    except ValueError:
        got = b
    check("a shape's edges: numbers, empty arrays, records in records", st == 200 and got == want,
          (st, b[:400]))
    # nec-url-decode: a path parameter, percent-decoded
    for raw, want in ((b"abc", (200, b"abc")), (b"%41%62%63", (200, b"Abc")), (b"%e2%82%AC", (200, b"\xe2\x82\xac")),
                      (b"a+b", (200, b"a+b")), (b"%2F%00x", (200, b"/\x00x")), (b"a%2", (400, b"")),
                      (b"a%zz", (400, b"")), (b"%%41", (400, b"")), (b"%", (400, b""))):
        st, h, b = get(b"/decode/" + raw)
        check(f"/decode/{raw.decode()} -> {want}", (st, b) == want, (st, b))
    for raw, want in ((b"a%41b", (200, b"aAb")), (b"%e2%82%AC%2", (400, b"")), (b"plain", (200, b"plain"))):
        st, h, b = get(b"/decode-here/" + raw)
        check(f"decoded in place, one length: /decode-here/{raw.decode()} -> {want}", (st, b) == want, (st, b))
    # nec-query-next: every pair, in order, repeated names and all
    for q, want in ((b"?a=1&b=2", b"[a]=[1]\n[b]=[2]\n"), (b"?seed=x&%73eed=y", b"[seed]=[x]\n[seed]=[y]\n"),
                    (b"?a&b=", b"[a]\n[b]=[]\n"), (b"?&&a=1&&", b"[a]=[1]\n"), (b"?", b""), (b"", b""),
                    (b"?a=%zz&%=b", b"[a]=[!]\n[!]=[b]\n"), (b"?x=a=b", b"[x]=[a=b]\n")):
        st, h, b = get(b"/pairs" + q)
        check(f"query pairs of {q.decode() or '(none)'}", (st, b) == (200, want), (st, b))
    st, h, b = get(b"/pairs?a=" + b"x" * 5000 + b"&b=1")
    check("a 5,000-byte query value, and the pair after it", (st, b) == (200, b"[a]=[!]\n[b]=[1]\n"), (st, b[:80]))
    # nec-form-parse
    def form(body, ctype=b"multipart/form-data; boundary=XyZ", chunked=False):
        head = b"POST /form HTTP/1.1\r\nHost: t\r\n"
        if ctype is not None:
            head += b"Content-Type: " + ctype + b"\r\n"
        if chunked:
            framed = b"".join(b"%x\r\n" % len(body[i:i + 5000]) + body[i:i + 5000] + b"\r\n"
                             for i in range(0, len(body), 5000)) + b"0\r\n\r\n"
            st, h, b = ask(head + b"Transfer-Encoding: chunked\r\n\r\n" + framed)
        else:
            st, h, b = ask(head + b"Content-Length: %d\r\n\r\n" % len(body) + body)
        if st != 200:
            return st, b
        parts, i = [], 0
        while i < len(b):
            e = b.index(b"\n", i)
            nl, flag, fl, tl, dl = b[i:e].split(b" ")
            nl, fl, tl, dl = int(nl), int(fl), int(tl), int(dl)
            i = e + 1
            name, i = b[i:i + nl], i + nl
            fname, i = b[i:i + fl], i + fl
            ptype, i = b[i:i + tl], i + tl
            data, i = b[i:i + dl], i + dl
            parts.append((name, flag == b"Y", fname, ptype, data))
        return st, parts

    def part(name, data, filename=None, ptype=None, extra=b""):
        d = b'Content-Disposition: form-data; name="' + name + b'"'
        if filename is not None:
            d += b'; filename="' + filename + b'"'
        lines = [d] + ([b"Content-Type: " + ptype] if ptype else []) + ([extra] if extra else [])
        return b"\r\n".join(lines) + b"\r\n\r\n" + data

    def body_of(*parts_, boundary=b"XyZ", preamble=b"", epilogue=b"\r\n"):
        out = preamble
        for p_ in parts_:
            out += b"--" + boundary + b"\r\n" + p_ + b"\r\n"
        return out + b"--" + boundary + b"--" + epilogue

    every = bytes(range(256)) * 4
    st, got = form(body_of(part(b"file", every, b"a.bin", b"application/octet-stream"), part(b"note", b"hi")))
    check("a file and a field", st == 200 and got == [(b"file", True, b"a.bin", b"application/octet-stream", every),
                                                     (b"note", False, b"", b"", b"hi")], (st, got))
    big = os.urandom(262144)
    st, got = form(body_of(part(b"file", big, b"x"), boundary=b"q:b"), b'multipart/form-data; boundary="q:b"', True)
    check("256 KiB chunked, a quoted boundary", st == 200 and len(got) == 1 and got[0][4] == big, (st, str(got)[:200]))
    st, got = form(body_of(part(b"file", b"\r\nhello\r\n--XyZ-not\r\n", b"n.txt"), part(b"e", b"", b"")))
    check("line ends and a boundary-like line in the data; filename=\"\"",
          st == 200 and got == [(b"file", True, b"n.txt", b"", b"\r\nhello\r\n--XyZ-not\r\n"), (b"e", True, b"", b"", b"")],
          (st, got))
    st, got = form(body_of(part(b"a", b"1"), preamble=b"ignore me\r\n", epilogue=b"\r\ntrailing junk"),
                   b"Multipart/Form-Data ;  Boundary=XyZ ; charset=x")
    check("a preamble, an epilogue, any case, spaces", st == 200 and got == [(b"a", False, b"", b"", b"1")], (st, got))
    st, got = form(b"--XyZ  \t\r\n" + part(b"a", b"1") + b"\r\n--XyZ--")
    check("transport padding after a delimiter", st == 200 and got == [(b"a", False, b"", b"", b"1")], (st, got))
    st, got = form(b"--XyZ--\r\n")
    check("no parts at all", (st, got) == (200, []), (st, got))
    for ctype, want in ((None, 415), (b"application/json", 415), (b"multipart/mixed; boundary=XyZ", 415),
                        (b"multipart/form-datax; boundary=XyZ", 415), (b"multipart/form-data", 400),
                        (b"multipart/form-data; boundary=", 400), (b'multipart/form-data; boundary=""', 400),
                        (b"multipart/form-data; boundary=" + b"b" * 71, 400),
                        (b"multipart/form-data; boundary=a; boundary=b", 400),
                        (b'multipart/form-data; boundary="XyZ', 400)):
        st, got = form(body_of(part(b"a", b"1")), ctype)
        check(f"Content-Type {ctype} -> {want}", st == want, (st, got))
    for bad, why in ((b"", "an empty body"), (b"{", "no delimiter"), (b"--XyZ\r\n", "a delimiter and nothing"),
                     (b"--XyZ\r\nContent-Disposition: form-data; name=\"file\"", "headers that never end"),
                     (b"--XyZ\r\n" + part(b"a", b"1"), "no closing delimiter"),
                     (b"--wrong--\r\n", "another boundary"),
                     (b"--XyZ\r\nContent-Type: text/plain\r\n\r\nx\r\n--XyZ--", "no Content-Disposition"),
                     (b"--XyZ\r\nContent-Disposition: attachment; name=\"a\"\r\n\r\nx\r\n--XyZ--", "not form-data"),
                     (b"--XyZ\r\nContent-Disposition: form-data\r\n\r\nx\r\n--XyZ--", "no name"),
                     (b"--XyZ\r\nno colon here\r\n\r\nx\r\n--XyZ--", "a line that is no header"),
                     (b"--XyZ\nContent-Disposition: form-data; name=\"a\"\n\nx\n--XyZ--", "bare LF lines"),
                     (b"--XyZjunk\r\n" + part(b"a", b"1") + b"\r\n--XyZ--", "junk after a boundary")):
        st, got = form(bad)
        check(f"malformed: {why} -> 400", st == 400 and got == b"error 3", (st, got))
    st, got = form(body_of(*[part(b"f%d" % i, b"x") for i in range(257)]))
    check("257 parts: 400, error 4", (st, got) == (400, b"error 4"), (st, got))
    st, got = form(body_of(*[part(b"f%d" % i, b"x") for i in range(256)]))
    check("256 parts taken", st == 200 and len(got) == 256, (st, len(got)))
    # RFC 2046's body-part without the optional CRLF *OCTET: headers, then the delimiter
    empty_a = b'--XyZ\r\nContent-Disposition: form-data; name="a"\r\n'
    st, got = form(empty_a + b"\r\n--XyZ--")
    check("a part with no data line, last", (st, got) == (200, [(b"a", False, b"", b"", b"")]), (st, got))
    st, got = form(empty_a + b'\r\n--XyZ\r\nContent-Disposition: form-data; name="b"\r\n\r\n2\r\n--XyZ--')
    check("a part with no data line, then another",
          (st, got) == (200, [(b"a", False, b"", b"", b""), (b"b", False, b"", b"", b"2")]), (st, got))
    st, got = form(b'--XyZ\r\ncontent-DISPOSITION: Form-Data; NAME=a; FileName="x"\r\nCONTENT-type: t/x\r\n\r\n1\r\n--XyZ--')
    check("header and parameter names in any case, a token name",
          (st, got) == (200, [(b"a", True, b"x", b"t/x", b"1")]), (st, got))
    st, got = form(body_of(part(b"file", b"1", b'C:\\dir\\')))
    check("a filename ending in a backslash, as browsers send it",
          (st, got) == (200, [(b"file", True, b"C:\\dir\\", b"", b"1")]), (st, got))
    st, got = form(body_of(part(b"file", b"1", b'a\\"b.bin')))
    check("an escaped quote in a filename, as Go sends it",
          (st, got) == (200, [(b"file", True, b'a\\"b.bin', b"", b"1")]), (st, got))
    st, got = form(b'--XyZ\r\nContent-Disposition: form-data; name="file"; filename="n.txt"; '
                   b"filename*=utf-8''na%C3%AFve.txt\r\n\r\n1\r\n--XyZ--")
    check("filename* beside filename is passed over", (st, got) == (200, [(b"file", True, b"n.txt", b"", b"1")]), (st, got))
    st, got = form(body_of(part(b"a", b"1")), b"multipart/form-data;; boundary=XyZ;")
    check("empty parameters in the Content-Type", (st, got) == (200, [(b"a", False, b"", b"", b"1")]), (st, got))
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


    print("[edges]")
    for name, fn in EDGES:
        try:
            fn()
        except Exception as e:  # noqa: BLE001
            check(name, False, f"{type(e).__name__}: {e}")


def blocked_then_deferred(size):
    """A response of `size` bytes the socket cannot take at once, with a request
    whose handler answers later pipelined behind it, and another behind that."""
    s = socket.socket()
    s.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
    s.connect(("127.0.0.1", PORT))
    s.sendall(b"GET /big/%d HTTP/1.1\r\nHost: t\r\n\r\nGET /wait/300 HTTP/1.1\r\nHost: t\r\n\r\n"
              b"GET /sum?a=1&b=2 HTTP/1.1\r\nHost: t\r\n\r\n" % size)
    time.sleep(0.6)
    s.settimeout(10)
    st, h, b, rest = read_response(s)
    st2, h2, b2, rest = read_response(s, rest)
    st3, h3, b3, _ = read_response(s, rest)
    s.close()
    check(f"a blocked {size}-byte response, a deferred one behind it, then another: whole, in order",
          len(b) == size and b[:12] == b"necronomicon" and b2 == b"300" and b3 == b"3", (len(b), b2[:20], b3[:20]))


def many_chunks():
    t = time.monotonic()
    s = conn()
    s.sendall(b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\n\r\n")
    piece = b"1\r\na\r\n" * 170
    for _ in range(2000):
        s.sendall(piece)
        time.sleep(0.0002)                      # many reads, not a few large ones
    s.sendall(b"0\r\n\r\n")
    s.settimeout(30)
    st, h, b, _ = read_response(s)
    s.close()
    dt = time.monotonic() - t
    print(f"    ({dt:.2f} s)")
    check("340,000 one-byte chunks in 1 KiB writes, walked once", len(b) == 340000 and dt < 3.0, (len(b), dt))


def long_connection():
    s = conn()
    s.sendall(b"GET / HTTP/1.1\r\nHost: t\r\nConnection: " + b"upgrade-ish, " * 40 + b"close\r\n\r\n")
    st, h, b, _ = read_response(s)
    check("a close token past 256 bytes of Connection", h.get("connection") == "close" and closed_after(s), h)
    s.close()


def leading_zeros():
    st, h, b = ask(b"POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 0000000005\r\n\r\nhello")
    check("Content-Length with leading zeros", (st, b) == (200, b"hello"), (st, b))


def refused(name, raw):
    def go():
        s = conn()
        s.sendall(raw)
        try:
            st, h, b, _ = read_response(s)
            check(f"{name}: 400", st == 400, st)
        finally:
            s.close()
    return go


def http10_chunked():
    s = conn()
    s.sendall(b"POST /echo HTTP/1.0\r\nConnection: keep-alive\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nhi\r\n0\r\n\r\n")
    st, h, b, _ = read_response(s)
    check("HTTP/1.0 with chunked: answered, then closed", b == b"hi" and closed_after(s), (b, h))
    s.close()


def half_close():
    s = conn()
    s.sendall(b"GET /wait/150 HTTP/1.1\r\nHost: t\r\n\r\n")
    s.shutdown(socket.SHUT_WR)
    st, h, b, _ = read_response(s)
    check("a peer that stops sending still gets its deferred answer", b == b"150" and closed_after(s), b)
    s.close()


EDGES = [
    ("blocked 60,000 bytes", lambda: blocked_then_deferred(60000)),
    ("blocked 12,000,000 bytes", lambda: blocked_then_deferred(12000000)),
    ("many chunks", many_chunks),
    ("long Connection", long_connection),
    ("leading zeros", leading_zeros),
    ("a NUL in a header name", refused("a NUL in a header name", b"GET / HTTP/1.1\r\nHost: t\r\nX-\x00: 1\r\n\r\n")),
    ("a CR inside a value", refused("a CR inside a value", b"GET / HTTP/1.1\r\nHost: t\r\nX-A: 1\r2\r\n\r\n")),
    ("chunked then CR CR LF", refused("chunked then CR CR LF",
        b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\r\n\r\n0\r\n\r\n")),
    ("a lone CR in a chunk line", refused("a lone CR in a chunk line",
        b"POST /echo HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\n\r\n3\rzz\n")),
    ("HTTP/1.0 chunked", http10_chunked),
    ("half-close", half_close),
]


def run_gzip():
    import gzip as _gzip, random as _random
    print("[gzip]")
    chunk = (b"necronomicon" * 5462)[:65536]  # test-big writes this chunk again and again

    def big(n):
        return (chunk * (n // 65536 + 1))[:n]

    def gunzip(b):
        try:
            return _gzip.decompress(b)
        except Exception as e:  # noqa: BLE001
            return repr(e).encode()

    st, h, b = get(b"/big/5000", b"Accept-Encoding: gzip, br\r\n")
    check("gzip for a client that accepts it, with Vary",
          st == 200 and h.get("content-encoding") == "gzip" and h.get("vary") == "Accept-Encoding"
          and len(b) < 5000 and gunzip(b) == big(5000), (st, h, len(b)))
    st, h, b = get(b"/big/5000")
    check("no Accept-Encoding: the body as it is, with Vary",
          st == 200 and "content-encoding" not in h and h.get("vary") == "Accept-Encoding" and b == big(5000),
          (st, h, len(b)))
    st, h, b = get(b"/big/100", b"Accept-Encoding: gzip\r\n")
    check("under 256 bytes: not compressed", st == 200 and "content-encoding" not in h and b == big(100), (st, h, b))
    st, h, b = get(b"/big/1000000", b"Accept-Encoding: gzip\r\n")
    check("a body larger than the output buffer, gzipped", st == 200 and h.get("content-encoding") == "gzip"
          and gunzip(b) == big(1000000), (st, h, len(b)))
    noise = _random.Random(5).randbytes(4000)
    with open("/tmp/necro-test-file.txt", "wb") as f:
        f.write(noise)
    st, h, b = get(b"/file", b"Accept-Encoding: gzip\r\n")
    os.unlink("/tmp/necro-test-file.txt")
    check("a body gzip would not make smaller goes as it is", st == 200 and "content-encoding" not in h
          and h.get("vary") == "Accept-Encoding" and b == noise, (st, h, len(b)))


def tls_client():
    import ssl
    ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
    ctx.check_hostname = False
    ctx.verify_mode = ssl.CERT_NONE
    ctx.options &= ~getattr(ssl, "OP_ENABLE_KTLS", 0)  # the client decrypts in Python's OpenSSL
    return ctx


def tls_stat():
    with open("/proc/net/tls_stat") as f:
        return {k: int(v) for k, v in (line.split() for line in f if line.strip())}


def tls_kernel_tx():
    # with the kernel's tls module loaded: the server's sends are encrypted by the
    # kernel, and its reads stay in OpenSSL
    if not os.path.exists("/proc/net/tls_stat"):
        print("  SKIP kTLS: no tls module here (/proc/net/tls_stat)")
        return
    before = tls_stat()
    s = tls_client().wrap_socket(socket.create_connection(("127.0.0.1", TLS_PORT), timeout=5),
                                 server_hostname="localhost")
    s.sendall(b"GET /sum?a=40&b=2 HTTP/1.1\r\nHost: t\r\n\r\n")
    st, h, b, _ = read_response(s)
    after = tls_stat()
    s.close()
    print(f"  tls_stat: TlsTxSw {before.get('TlsTxSw')}->{after.get('TlsTxSw')}, "
          f"TlsRxSw {before.get('TlsRxSw')}->{after.get('TlsRxSw')}")
    check("kTLS: the kernel encrypts what the server sends, OpenSSL decrypts what it reads",
          (st, b) == (200, b"42") and after["TlsTxSw"] > before["TlsTxSw"] and after["TlsRxSw"] == before["TlsRxSw"],
          (st, b, before, after))


def tls_records(requests):
    """A TLS connection's socket, handshake done, and the bytes that carry `requests`."""
    import ssl
    inc, out = ssl.MemoryBIO(), ssl.MemoryBIO()
    obj = tls_client().wrap_bio(inc, out, server_hostname="localhost")
    s = socket.create_connection(("127.0.0.1", TLS_PORT), timeout=5)
    while True:
        try:
            obj.do_handshake()
            break
        except ssl.SSLWantReadError:
            data = out.read()
            if data:
                s.sendall(data)
            inc.write(s.recv(65536))
    data = out.read()
    if data:
        s.sendall(data)
    for r in requests:
        obj.write(r)
    return s, obj, inc, out.read()


def tls_read(s, obj, inc, n):
    """n responses' bodies, read through obj."""
    import ssl
    buf, bodies = b"", []
    while len(bodies) < n:
        try:
            buf += obj.read(65536)
        except ssl.SSLWantReadError:
            d = s.recv(65536)
            if not d:
                break
            inc.write(d)
            continue
        while b"\r\n\r\n" in buf:
            head, rest = buf.split(b"\r\n\r\n", 1)
            cl = int([l for l in head.split(b"\r\n") if l.lower().startswith(b"content-length:")][0].split(b":")[1])
            if len(rest) < cl:
                break
            bodies.append(rest[:cl])
            buf = rest[cl:]
    return bodies


def run_tls():
    print("[tls]")
    for name, fn in [("tls after a failed handshake", tls_split_record), ("tls read ahead", tls_read_ahead),
                     ("tls large", tls_large), ("tls kernel sends", tls_kernel_tx),
                     ("tls kernel close", tls_close_after_large)]:
        try:
            fn()
        except Exception as e:  # noqa: BLE001
            check(name, False, f"{type(e).__name__}: {e}")


def tls_split_record():
    # a connection already open, then a handshake that fails: the errors it leaves
    # in OpenSSL's queue must not fail the open connection, whose next record
    # comes in two segments
    s, obj, inc, rec = tls_records([b"GET /sum?a=20&b=22 HTTP/1.1\r\nHost: t\r\n\r\n"])
    bad = socket.create_connection(("127.0.0.1", TLS_PORT), timeout=5)
    bad.sendall(b"GET / HTTP/1.1\r\nHost: t\r\n\r\n")
    closed_after(bad)
    bad.close()
    s.sendall(rec[:7])
    time.sleep(0.1)
    s.sendall(rec[7:])
    got = tls_read(s, obj, inc, 1)
    s.close()
    check("after another connection's handshake fails, a record split in two is still served", got == [b"42"], got)


def tls_read_ahead():
    # requests behind a deferred one, already read ahead by OpenSSL
    s, obj, inc, rec = tls_records([b"GET /wait/200 HTTP/1.1\r\nHost: t\r\n\r\n",
                                    b"GET /sum?a=1&b=1 HTTP/1.1\r\nHost: t\r\n\r\n",
                                    b"GET /sum?a=2&b=2 HTTP/1.1\r\nHost: t\r\n\r\n"])
    s.sendall(rec)
    got = tls_read(s, obj, inc, 3)
    s.close()
    check("TLS records read ahead behind a deferred answer are served", got == [b"200", b"2", b"4"], got)


def tls_large():
    s, obj, inc, rec = tls_records([b"GET /big/3000000 HTTP/1.1\r\nHost: t\r\n\r\n",
                                    b"GET /sum?a=3&b=3 HTTP/1.1\r\nHost: t\r\n\r\n"])
    s.sendall(rec)
    got = tls_read(s, obj, inc, 2)
    s.close()
    check("a large TLS response, then the request behind it", len(got) == 2 and len(got[0]) == 3000000 and got[1] == b"6",
          [len(x) for x in got])


def tls_close_after_large():
    # a large response with Connection: close to a client that reads slowly: the
    # server must not shut the socket while the kernel still holds the end of it
    import ssl
    if not os.path.exists("/proc/net/tls_stat"):
        print("  SKIP kTLS close: no tls module here (/proc/net/tls_stat)")
        return
    raw = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    raw.setsockopt(socket.IPPROTO_TCP, socket.TCP_MAXSEG, 536)
    raw.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 16384)
    raw.settimeout(10)
    raw.connect(("127.0.0.1", TLS_PORT))
    s = tls_client().wrap_socket(raw, server_hostname="localhost")
    s.sendall(b"GET /big/3000000 HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n")
    time.sleep(0.3)
    data = b""
    clean = False
    try:
        while True:
            time.sleep(0.001)                   # slow, so the server's last send finds TCP full
            c = s.recv(4096)
            if not c:
                clean = True                    # close_notify: recv returned b""
                break
            data += c
    except (ssl.SSLError, OSError):
        pass
    s.close()
    head, _, body = data.partition(b"\r\n\r\n")
    check("kTLS: a large response before the server's close arrives whole, then close_notify",
          len(body) == 3000000 and clean, (len(body), clean))


if __name__ == "__main__":
    main()
