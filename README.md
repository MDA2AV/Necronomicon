# Necronomicon

An HTTP/1.1 server framework in COBOL. Routes, handlers, middleware, timers, TLS and
gzip, on one epoll loop per CPU, with every system call made from COBOL.

```cobol
IDENTIFICATION DIVISION.
PROGRAM-ID. app.
PROCEDURE DIVISION.
    CALL "nec-route" USING "GET" "/sum?a&b" "sum"
    CALL "nec-run"
    STOP RUN.
END PROGRAM app.

IDENTIFICATION DIVISION.
PROGRAM-ID. sum.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 TOTAL BINARY-LONG.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    MOVE NEC-ARG-INT(1) TO TOTAL
    ADD NEC-ARG-INT(2) TO TOTAL
    SET NEC-TYPE-TEXT TO TRUE
    CALL "nec-write-int" USING NEC-CTX TOTAL
    GOBACK.
END PROGRAM sum.
```

`GET /sum?a=13&b=42` answers `55`. [examples/hello](examples/hello/hello.cob) also has an echo and an answer that waits.

## How it works

- **Workers.** One process per CPU the process may run on (its affinity mask, so a
  container's cpuset), or `NEC_WORKERS`. Each opens its own listening sockets with
  `SO_REUSEPORT`, so the kernel spreads connections over them, and runs an epoll loop
  of its own. Nothing is shared between workers. The parent only waits for a signal,
  or for a worker that died; workers die with it.
- **Connections.** A table indexed by descriptor, 56 bytes a row. A connection holds a
  buffer only while part of a request, or of a response, is waiting: requests are read
  into the worker's own buffer, so an idle connection costs its row and the kernel's
  socket. A listener hands over one connection per wait; the rest stay in the kernel's
  queue, where any worker may take them.
- **HTTP/1.1.** A request is parsed in one pass. An LF placed after the last byte read
  stops every scan for a line's end, so no scan tests for the buffer's end. Keep-alive,
  pipelining, `Content-Length` and chunked bodies, `Expect: 100-continue`, `HEAD`,
  absolute-form targets, bare LF line ends; 400, 413, 431, 501 and 505 where the
  request calls for them.
- **Routing.** A route is a method and a path pattern: literal runs and `{params}`,
  each taking one segment, then the `?names` of query parameters to bind. The first
  route with the method and path wins; a path with no route for its method gets 405,
  no route at all 404. `HEAD` takes a `GET` route.
- **Middleware.** Programs before the route (`nec-use`), which may answer and end the
  request there, and after the handler (`nec-use-after`), which may change the
  response; gzip is one of the latter, built in.
- **Answering later.** A handler that calls `nec-sleep` returns at once; the
  connection waits, and so do requests pipelined behind it, and the handler is called
  again when the time is up. Deadlines sit in a pairing heap, and the loop's wait
  (`epoll_pwait2`) lasts until the earliest. Nothing ticks while there is nothing to do.
- **Responses.** `Date` (written once a second), `Content-Type`, `Content-Length`,
  then the handler's own headers; no `Server` header unless the handler adds one. Responses to a connection's
  pipelined requests go out in one `send`.
- **gzip.** `nec-gzip` compresses text, JSON and HTML responses of 256 bytes or more
  with ISA-L's igzip, one stateless deflate a response, for requests whose
  `Accept-Encoding` allows gzip, and adds `Vary: Accept-Encoding`. A body that
  gzip would not make smaller goes as it is.
- **TLS.** `nec-listen-tls` opens a second port where OpenSSL does the handshake and
  the records: TLS 1.2 and 1.3, the 1.2 suites limited to ECDHE with an AEAD cipher.
  Over TLS 1.3, when the kernel's `tls` module is there, the kernel encrypts what is
  sent (kTLS) and responses go to the socket as they are; OpenSSL keeps decrypting
  what is read, which costs less than the kernel's receive side.
- **JSON.** A document model: a strict RFC 8259 parser into a table of nodes, a writer
  back to text, and calls to build and change documents. Keys and strings are copies
  the document owns, unescaped; numbers are integers, or reals held as exact decimals.
  And COBOL records written as JSON, the way `JSON GENERATE` writes them, from a
  shape described once.

## Building

GnuCOBOL 3.2, OpenSSL and ISA-L. `make` builds `build/libnecronomicon.a`; an
application links it:

```sh
make
cobc -x -free -O2 -fstatic-call -I copy -A -fno-tree-slp-vectorize -o hello \
     examples/hello/hello.cob build/libnecronomicon.a -lisal -lssl -lcrypto
./hello
```

`-fstatic-call` makes each `CALL` a plain C call. `-A -fno-tree-slp-vectorize` keeps
gcc from vectorizing the stores cobc makes before every `CALL` and sinking them into
the jump every `PERFORM` returns through: with it, a request costs 15-20% fewer
instructions. On Debian 13: `gnucobol3`, `libssl-dev`, `libisal-dev`.

## API

Starting, before `nec-run`:

| Call | |
|---|---|
| `nec-route` method pattern handler | `GET`, `HEAD`, `POST`, `PUT`, `DELETE`, `PATCH`, `OPTIONS` or `*`; a pattern such as `/users/{id}/posts?page&size`; a program's name |
| `nec-use` handler | a program called with `NEC-CTX` before any route; setting `NEC-ANSWERED` ends the request there |
| `nec-use-after` handler | a program called with `NEC-CTX` after the handler, before the response is written |
| `nec-listen` port | the plain port: 8080 unless set, 0 for none |
| `nec-listen-tls` port cert key | a TLS port, with PEM files |
| `nec-gzip` level | ISA-L's level, 1 to 3: 2 is the one to use (as fast as 1 on JSON, smaller); 0 is off |
| `nec-max-body` bytes | the largest body taken, 16 MiB unless set |
| `nec-workers` count | worker processes, one per CPU unless set |
| `nec-run` | serve; it does not return |

A handler is a program called with `NEC-CTX` (`copy/necronomicon.cpy`):

- **The request:** `NEC-METHOD` (88s `NEC-GET`, `NEC-POST`, ...), the path and query
  as offsets into the request's bytes, the headers likewise, the body as a pointer and
  length (`copy/nec-views.cpy` maps both). The route's parameters, path ones first:
  `NEC-ARG-NUM(n)` and, for up to nine digits, `NEC-ARG-INT(n)`, with `NEC-ARG-KIND(n)`
  saying which holds; their text at `NEC-ARG-AT(n)`, `NEC-ARG-LEN(n)`.
- **The response:** `NEC-STATUS` (200 unless set), `NEC-TYPE` (88s
  `NEC-TYPE-TEXT`, `-JSON`, `-HTML`, `-OCTETS`, or `-OWN` with `NEC-OWN-TYPE`),
  `NEC-CLOSE`, and the body through these calls:

| Call | |
|---|---|
| `nec-write` ctx data len | bytes to the body |
| `nec-write-text` ctx text | a literal or field, whole |
| `nec-write-int` ctx int | a `BINARY-LONG`, in decimal |
| `nec-write-num` ctx num | a `BINARY-DOUBLE`, in decimal |
| `nec-write-file` ctx path | a file's bytes; 404 when it cannot be read |
| `nec-json-body` ctx doc | the body, parsed into a JSON document |
| `nec-header` ctx name value | a response header |
| `nec-find-header` ctx name at len | a request header's value, in any case of its name |
| `nec-to-int` text len int ok | a whole number from bytes, into a `BINARY-LONG` |
| `nec-to-num` text len num ok | the same, into a `BINARY-DOUBLE` |
| `nec-sleep` ctx ms | answer later: the handler is called again with `NEC-RESUMED`, `NEC-STATE` as it left it |
| `nec-query-next` ctx pos found name-at name-len value-at value-len | the query's pairs one at a time, every one - a name twice is two pairs - as offsets, not decoded: `pos` 0 to begin, then as the call before left it; `found` N at the end; `value-at` 0 for a pair with no `=` |
| `nec-url-decode` text len out out-len ok | each `%XY` turned into its byte, into `out`, which needs room for `len` bytes (it may be `text` itself); `ok` N, `out-len` 0, for a `%` without two hex digits; `+` stays `+` |
| `nec-form-parse` ctx form | a `multipart/form-data` body's parts, below |

Route parameters and query values arrive as they came, percent-encoded:
`nec-url-decode` decodes them. What it gives back may hold any byte - `/`, `..`,
NUL - so a decoded parameter is no safe file name. A route's `?names` take each
name's first value; `nec-query-next` sees them all, for a handler that must refuse
a repeated or an unknown parameter.

### Forms

`nec-form-parse` takes a `multipart/form-data` body (RFC 7578) apart, into an 01 of
your own with `COPY "nec-form.cpy"`: for each part, its `name`, whether it is a file
(`NF-FILE`: it has a `filename`, empty for a file input left empty), the filename,
its `Content-Type` and its bytes, as offsets into the body (`NEC-BODY-BYTES`).
Nothing is copied and no file is written: the body, uploads with it, is in memory,
up to `nec-max-body`. `NF-ERROR` says why a body was not taken: 1 not
`multipart/form-data` (answer 415); 2 a boundary missing, empty, past 70 bytes or
given twice, or malformed parameters; 3 not a multipart body in that boundary (CR LF
lines, as RFC 2046 has them), or a part without a `form-data` disposition and a
name, or with a name or filename given twice; 4 more than 256 parts.

Quoted names and filenames are not unescaped. A quote ends one unless a `\` comes
before it and more of the value after it: browsers send `"` as `%22` and leave `\`
alone, Go and `curl --form-escape` send `\"`, and both are read. `filename*` is
passed over.

## JSON

A document is declared under an 01 of your own, `COPY "nec-json.cpy"`; its nodes,
child slots and bytes are mapped with `nec-json-nodes.cpy`:

| Call | |
|---|---|
| `nec-json-parse` doc text len | the text, parsed: `NJ-ROOT`, or `NJ-ERROR` (1 ended early, 2 a byte out of place, 3 a bad number, 4 a bad string, 5 nested past 1,024, 6 more after the value, 7 out of memory) and `NJ-ERROR-AT` |
| `nec-json-write` doc node sink | the node as JSON, added to a sink such as `NEC-OUT` |
| `nec-json-new` doc type node | a node of its own: `n f t i r s a o` |
| `nec-json-add` doc parent key key-len type node | a new last child of an array or object |
| `nec-json-set-string` doc node text len | a string's bytes |
| `nec-json-find` doc object key key-len node | a member by key, 0 when absent |
| `nec-json-free` doc | its memory back |

A node is 24 bytes: `NJ-TYPE`, a member's key (`NJ-KEY-AT`, `NJ-KEY-LEN`), `NJ-LEN`
and `NJ-INT-VALUE`. An array's or object's `NJ-LEN` children are `NJ-SLOT(NJ-AT)`
onwards, so reordering them is moving slots; a real is `NJ-INT-VALUE` times ten to
the power `NJ-LEN`. A handler changes values in place; the writer writes what is
there.

### Records

A record is written as JSON from its shape: its members - their keys, kinds and
fields - described once, on the record itself (or a table's first element), under
an 01 of your own with `COPY "nec-json-shape.cpy"`. Keys and punctuation are
encoded then; `nec-json-generate` writes a record of that layout as a fragment and a
value per member.

| Call | |
|---|---|
| `nec-shape` shape record | a new shape, for records laid out like record |
| `nec-shape-int` shape key field | a `BINARY-LONG` member |
| `nec-shape-long` shape key field | a `BINARY-DOUBLE` member |
| `nec-shape-bool` shape key field | a `PIC X` member: true when `Y` |
| `nec-shape-text` shape key field length | the first length bytes of a `PIC X` field |
| `nec-shape-texts` shape key element text length count | an array of texts: a table's first element, its text and length fields, and the count |
| `nec-shape-records` shape key element-shape element count | an array of records: a table's first element, written with element-shape (begun on that element), and the count |
| `nec-shape-object` shape key ... `nec-shape-end` shape | the members between go in an object under key |
| `nec-shape-plain-text`, `nec-shape-plain-texts` | the same, with a plain mark beside each text: `P` when it has nothing JSON escapes |
| `nec-json-generate` shape record sink | the record as JSON, added to a sink such as `NEC-OUT` |

A text is looked at byte by byte for what JSON escapes, unless its plain mark says
there is nothing to - as `nec-json` marks the strings it parses (`NJ-STR-PLAIN`):
the record can carry that mark along with the string.

Numbers are native binary fields (`BINARY-LONG`, `BINARY-DOUBLE`). Keys are up to
64 bytes; a shape has up to 63 steps (a member whose key and punctuation pass 32
bytes takes two). An array's count is trusted: keep it within the table. Arrays of
records nest up to 32 deep; deeper ones are written empty.

## Tests

```sh
python3 tests/http/run.py build/testapp                     # HTTP/1.1 and TLS, 59 checks
sh tests/json/build.sh && python3 tests/json/run.py --httparena ../HttpArena
```

The JSON checks are HttpArena's json profile: JSONTestSuite, its documents, and the
special cases of its validator, 59 in all.

## Writing fast COBOL for GnuCOBOL

The framework keeps its hot path to what cobc compiles to plain C, and a handler can
too:

- `ADD` and `SUBTRACT` on `BINARY-LONG` items, or of a `BINARY-LONG` or literal into
  a `BINARY-DOUBLE`, are plain C. Adding a `BINARY-DOUBLE` field goes through libcob,
  about 450 instructions. That is why the API has `-int` variants.
- `COMPUTE`, `MULTIPLY`, `DIVIDE` and `... GIVING` use GMP decimals. A program that
  has any of them, anywhere, also allocates its decimals on every call.
- A `MOVE` between binary items of different sizes, or of a numeric literal other
  than `ZERO`, goes through `cob_move`; constants in `WORKING-STORAGE` do not.
- A `CALL` from COBOL to COBOL costs about 120 instructions
  (`cob_module_global_enter`); a `CALL` into C, a few.
- `INSPECT` and intrinsic functions go through libcob too: an `INSPECT ... TALLYING`
  of a 256-byte field compares at every position, for every pattern.
- Build with `-A -fno-tree-slp-vectorize` (see Building).

## Limits

- HTTP/1.1 only, over IPv4.
- No idle or request timeouts yet.
- The request is gone once a handler that slept is called again: what it needs later
  goes in `NEC-STATE`.
- Query values and route parameters are passed as they came: `nec-url-decode`
  decodes them.
- Linux on x86-64: system calls are made by number, and `epoll_event` is laid out
  as x86-64 packs it. `make` stops anywhere else.

## License

MIT.
