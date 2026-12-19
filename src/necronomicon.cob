>>SOURCE FORMAT FREE
*> Necronomicon - an HTTP/1.1 server framework in COBOL.
*>
*> One worker process per CPU the process may run on. Each opens listening sockets
*> of its own with SO_REUSEPORT, so that the kernel spreads connections over the
*> workers, and runs an epoll loop of its own: nothing is shared between workers.
*> A worker reads requests into a buffer it owns, parses each in one pass, finds
*> its route, binds the route's parameters, calls the application's handler with
*> NEC-CTX and writes the response the handler built.
*>
*> An application registers its routes, then starts the server:
*>
*>     CALL "nec-route" USING "GET" "/hello/{name}?lang" "hello-handler"
*>     CALL "nec-listen" USING PORT
*>     CALL "nec-run"
*>
*> Written for what GnuCOBOL compiles to plain C. What runs for every request keeps
*> to ADD and SUBTRACT on binary items, MOVEs between items of one size, comparisons
*> with literals, reference modification and SET. No MULTIPLY, DIVIDE or COMPUTE
*> there (they go through GMP), no intrinsic functions, and every CALL of the C
*> library RETURNs into a POINTER: a binary item would go through cob_set_int.
IDENTIFICATION DIVISION.
PROGRAM-ID. necronomicon.

DATA DIVISION.
WORKING-STORAGE SECTION.

*> ── Linux on x86-64 ─────────────────────────────────────────────────────────
78 AF-INET             VALUE 2.
78 SOCK-STREAM-NBC     VALUE 526337.        *> SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC
78 SOCK-NBC            VALUE 526336.        *> SOCK_NONBLOCK | SOCK_CLOEXEC
78 SOL-SOCKET          VALUE 1.
78 SO-REUSEADDR        VALUE 2.
78 SO-REUSEPORT        VALUE 15.
78 IPPROTO-TCP         VALUE 6.
78 TCP-NODELAY         VALUE 1.
78 EPOLL-CLOEXEC       VALUE 524288.
78 EPOLL-CTL-ADD       VALUE 1.
78 EPOLL-CTL-MOD       VALUE 3.
78 MSG-NOSIGNAL        VALUE 16384.
78 E-INTR              VALUE 4.
78 E-AGAIN             VALUE 11.
78 E-NFILE             VALUE 23.
78 E-MFILE             VALUE 24.
78 O-RDONLY-CLOEXEC    VALUE 524288.
78 SYS-SENDTO          VALUE 44.            *> recvfrom, sendto and the epoll waits go
78 SYS-RECVFROM        VALUE 45.            *> through syscall(): glibc's own wrappers add
78 SYS-EPOLL-WAIT      VALUE 232.           *> a cancellation point to every call
78 SYS-EPOLL-PWAIT2    VALUE 441.           *> a timeout to the nanosecond (Linux 5.11)
78 CLOCK-MONOTONIC     VALUE 1.
78 SIG-INT             VALUE 2.
78 SIG-KILL            VALUE 9.
78 SIG-PIPE            VALUE 13.
78 SIG-TERM            VALUE 15.
78 SIG-CHLD            VALUE 17.
78 SIG-BLOCK           VALUE 0.
78 SIG-SETMASK         VALUE 2.
78 PR-SET-PDEATHSIG    VALUE 1.
78 PR-SET-TIMERSLACK   VALUE 29.           *> a timed wait wakes when it is due, not up
                                           *> to 50 us later, as Linux lets it by default
*> OpenSSL
78 SSL-CTRL-MODE       VALUE 33.
78 SSL-CTRL-READ-AHEAD VALUE 41.
78 SSL-CTRL-MIN-PROTO  VALUE 123.
78 TLS1-2-VERSION      VALUE 771.
78 SSL-MODES           VALUE 3.             *> ENABLE_PARTIAL_WRITE | ACCEPT_MOVING_WRITE_BUFFER
78 SSL-FILETYPE-PEM    VALUE 1.
78 SSL-WANT-READ       VALUE 2.
78 SSL-WANT-WRITE      VALUE 3.
78 SSL-ZERO-RETURN     VALUE 6.
78 BIO-GET-KTLS-SEND   VALUE 73.            *> BIO_CTRL_GET_KTLS_SEND

*> ── Sizes ───────────────────────────────────────────────────────────────────
78 MAX-EVENTS          VALUE 512.           *> events taken in one wait
78 MAX-HEAD            VALUE 65536.         *> a request's line and headers
78 MAX-ROUTES          VALUE 64.
78 MAX-USES            VALUE 8.
78 MAX-PIECES          VALUE 16.            *> literal runs and {params} in a route's path
78 MAX-QNAMES          VALUE 8.
78 MAX-HEADERS         VALUE 64.
78 OUT-FLUSH           VALUE 65536.         *> responses past this go out before the next
78 GZIP-MIN            VALUE 256.           *> smaller bodies are not worth compressing
78 SLACK               VALUE 16.            *> bytes past a buffer's end the scans may read

*> ── Calls ───────────────────────────────────────────────────────────────────
01 CALL-RESULT         USAGE POINTER.       *> what a CALL returns, all 64 bits of it
01 CALL-RESULT-PARTS REDEFINES CALL-RESULT.
   05 RESULT           BINARY-LONG.         *> the low half: the C function's int
   05 FILLER           BINARY-LONG.
01 CALL-RESULT-64 REDEFINES CALL-RESULT BINARY-DOUBLE.
01 ERRNO-PTR           USAGE POINTER.
01 ONE                 BINARY-LONG VALUE 1. *> a loop's start: a MOVE of a literal goes
01 MINUS-ONE           BINARY-LONG VALUE -1.  *> through libcob
01 TWO                 BINARY-LONG VALUE 2.
01 THREE               BINARY-LONG VALUE 3.
01 FOUR                BINARY-LONG VALUE 4.
01 MINUS-ONE-64        BINARY-DOUBLE VALUE -1.
01 MINUS-TWO           BINARY-LONG VALUE -2.
01 RBUF-SIZE           BINARY-LONG VALUE 65536.
01 SIZE-4096           BINARY-LONG VALUE 4096.
01 ST-400              BINARY-SHORT UNSIGNED VALUE 400.
01 ST-413              BINARY-SHORT UNSIGNED VALUE 413.
01 ST-431              BINARY-SHORT UNSIGNED VALUE 431.
01 ST-501              BINARY-SHORT UNSIGNED VALUE 501.
01 ST-505              BINARY-SHORT UNSIGNED VALUE 505.
01 INT-ONE             BINARY-LONG VALUE 1. *> setsockopt's "on"
01 STATUS-200          BINARY-SHORT UNSIGNED VALUE 200.
01 STATUS-404          BINARY-SHORT UNSIGNED VALUE 404.
01 STATUS-405          BINARY-SHORT UNSIGNED VALUE 405.

*> ── Configuration, set before nec-run ──────────────────────────────────────
01 CFG-PORT            BINARY-LONG VALUE 8080.
01 CFG-TLS-PORT        BINARY-LONG VALUE 0.
01 CFG-CERT            PIC X(512) VALUE LOW-VALUES.     *> NUL-terminated paths
01 CFG-KEY             PIC X(512) VALUE LOW-VALUES.
01 CFG-GZIP-LEVEL      BINARY-LONG VALUE 0.
01 CFG-MAX-BODY        BINARY-LONG VALUE 16777216.
01 CFG-WORKERS         BINARY-LONG VALUE 0.
01 ENV-VALUE           PIC X(32).

*> ── Routes ──────────────────────────────────────────────────────────────────
*> A route's path is cut into pieces: runs of literal bytes, and {params}, each
*> of which takes one segment of the request's path.
01 ROUTE-COUNT         BINARY-LONG VALUE 0.
01 ROUTES.
   05 RT OCCURS 64.
      10 RT-METHOD     PIC X.               *> as NEC-METHOD; "*" for any
      10 RT-HANDLER    USAGE PROGRAM-POINTER.
      10 RT-PATH       PIC X(256).
      10 RT-PIECE-COUNT BINARY-LONG.
      10 RT-PIECE OCCURS 16.
         15 RT-PIECE-KIND PIC X.            *> L: literal, P: a parameter
         15 RT-PIECE-AT   BINARY-LONG.      *> a literal's bytes, in RT-PATH
         15 RT-PIECE-LEN  BINARY-LONG.
      10 RT-PARAM-COUNT BINARY-LONG.
      10 RT-QCOUNT     BINARY-LONG.
      10 RT-QNAME      PIC X(32) OCCURS 8.
      10 RT-QNAME-LEN  BINARY-LONG OCCURS 8.
01 RX                  BINARY-LONG.
01 RX-FOUND            BINARY-LONG.
01 PIECE-I             BINARY-LONG.
01 PATH-SEEN           PIC X.               *> Y: a route had the path, not the method
01 MATCHED             PIC X.
01 CUR-HANDLER         USAGE PROGRAM-POINTER.
01 HANDLER-NAME        PIC X(64).
01 PAT                 PIC X(512).
01 PAT-LEN             BINARY-LONG.
01 PAT-PATH-LEN        BINARY-LONG.
01 PAT-I               BINARY-LONG.
01 PAT-J               BINARY-LONG.
01 METHOD-TEXT         PIC X(16).
01 MW-COUNT            BINARY-LONG VALUE 0.
01 MW-HANDLER          USAGE PROGRAM-POINTER OCCURS 8.
01 AFTER-COUNT         BINARY-LONG VALUE 0.
01 AFTER-HANDLER       USAGE PROGRAM-POINTER OCCURS 8.
01 MW-I                BINARY-LONG.
*> the path's {params} as the match found them
01 CAP-COUNT           BINARY-LONG.
01 CAP-AT              BINARY-LONG OCCURS 16.
01 CAP-LEN             BINARY-LONG OCCURS 16.
01 QN-I                BINARY-LONG.
01 ARG-I               BINARY-LONG.
01 QS                  BINARY-LONG.
01 QUERY-END           BINARY-LONG.

*> ── Workers ─────────────────────────────────────────────────────────────────
01 WORKERS             BINARY-LONG VALUE 0.
01 WORKERS-SHOWN       PIC Z(4)9.
01 PORT-SHOWN          PIC Z(4)9.
01 TLS-PORT-SHOWN      PIC Z(4)9.
01 WORKER-I            BINARY-LONG.
01 WORKER-PIDS.
   05 WORKER-PID       BINARY-LONG OCCURS 1024.
01 WORKER-STARTS.
   05 WORKER-STARTED   BINARY-DOUBLE OCCURS 1024.
01 WAIT-STATUS         BINARY-LONG.
01 DEAD-PID            BINARY-LONG.
01 PID-SHOWN           PIC Z(9)9.
01 QUICK-STOPS         BINARY-LONG VALUE 0.
01 PARENT-PID          BINARY-LONG.
01 CPU-MASK            PIC X(128).          *> cpu_set_t: 1,024 CPUs
01 PIN-MASK            PIC X(128).          *> the one CPU a worker runs on
01 PIN-COUNT           BINARY-LONG.
01 PIN-TARGET          BINARY-LONG.
01 PIN-SEEN            BINARY-LONG.
01 PIN-BIT-VALUE       BINARY-LONG.
01 MASK-I              BINARY-LONG.
01 MASK-BYTE           BINARY-LONG.
01 MASK-BIT            BINARY-LONG.
01 SIG-SET             PIC X(128).          *> sigset_t
01 EMPTY-SET           PIC X(128).

*> ── Sockets and events ──────────────────────────────────────────────────────
01 LISTEN-ADDR.                             *> struct sockaddr_in: 0.0.0.0:port
   05 LA-FAMILY        BINARY-SHORT UNSIGNED VALUE 2.
   05 LA-PORT-HI       BINARY-CHAR UNSIGNED.    *> the port in network order: high
   05 LA-PORT-LO       BINARY-CHAR UNSIGNED.    *> byte first
   05 LA-ADDR          PIC X(4) VALUE LOW-VALUES.
   05 FILLER           PIC X(8) VALUE LOW-VALUES.
01 LISTEN-FD           BINARY-LONG.
01 EPOLL-FD            BINARY-LONG.
*> struct epoll_event is packed on x86-64: the mask, then 64 bits of data whose
*> low half - the first four bytes - carries the descriptor
01 NO-EVENT.                                *> no events but a reset or an error
   05 FILLER           BINARY-LONG UNSIGNED VALUE 0.
   05 NO-EVENT-FD      BINARY-LONG.
   05 FILLER           BINARY-LONG VALUE 0.
01 IN-EVENT.
   05 FILLER           BINARY-LONG UNSIGNED VALUE 1.     *> EPOLLIN
   05 IN-EVENT-FD      BINARY-LONG.
   05 FILLER           BINARY-LONG VALUE 0.
01 OUT-EVENT.
   05 FILLER           BINARY-LONG UNSIGNED VALUE 4.     *> EPOLLOUT
   05 OUT-EVENT-FD     BINARY-LONG.
   05 FILLER           BINARY-LONG VALUE 0.
01 EVENT-LIST.
   05 EV OCCURS 512.
      10 EV-MASK       BINARY-LONG UNSIGNED.
      10 EV-FD         BINARY-LONG.
      10 EV-PAD        BINARY-LONG.
01 EVENT-COUNT         BINARY-LONG.
01 EVENT-I             BINARY-LONG.
01 SINCE-TIMERS        BINARY-LONG VALUE 0.   *> events served since timers last ran
01 EMPTY-BYTE          PIC X VALUE SPACE.     *> an empty SSL_write's buffer
01 SOCK                  BINARY-LONG.         *> the connection at hand
01 CX                  BINARY-LONG.         *> its row in CONNS: SOCK + 1
01 NEW-FD              BINARY-LONG.
01 SPARE-FD            BINARY-LONG VALUE -1. *> given up when the descriptors run out
01 DEV-NULL            PIC X(10) VALUE Z"/dev/null".
01 CONN-PTR            USAGE POINTER.
01 CONN-CAP            BINARY-LONG.         *> rows in CONNS
01 CONN-BYTES          BINARY-DOUBLE.       *> CONN-CAP rows of 64 bytes
01 OLD-BYTES           BINARY-DOUBLE.
01 GROW-BYTES          BINARY-DOUBLE.

*> ── Reading ─────────────────────────────────────────────────────────────────
*> BUF is where the requests at hand are: the worker's RBUF, or the buffer of a
*> connection that holds the start of a request from an earlier read. It always
*> has a byte more than its capacity: an LF put after the last byte read stops
*> every scan for a line's end, which then needs no other test to stay in BUF.
01 RBUF                PIC X(65552).
01 BUF-PTR             USAGE POINTER.
01 BUF-PTR-PARTS REDEFINES BUF-PTR.
   05 BUF-PTR-LOW      BINARY-LONG.         *> what memchr finds, less this, is
   05 FILLER           BINARY-LONG.         *> where in BUF: in 32 bits, plain C
01 BUF-OWNED           PIC X.               *> Y: the connection's own buffer, N: RBUF
01 BLEN                BINARY-LONG.         *> bytes in BUF
01 BCAP                BINARY-LONG.
01 BEND                BINARY-LONG.         *> BLEN + 1: where the scans' stop is
01 P0                  BINARY-LONG.         *> where the request at hand starts
01 IO-LEN              BINARY-LONG.
01 IO-N                BINARY-LONG.         *> bytes, 0 at the end, -1 would block, -2 failed
01 KEEP-FROM           BINARY-LONG.
01 KEEP-LEN            BINARY-LONG.
01 NEW-CAP             BINARY-LONG.
01 DEAD                PIC X.               *> Y: the connection failed
01 BLOCKED             PIC X.               *> Y: the socket took only part of the output
01 CLOSE-AFTER         PIC X.               *> Y: close once the output is out
01 PARKED              PIC X.               *> Y: the handler answers later

*> ── Writing ─────────────────────────────────────────────────────────────────
01 OUT-PTR             USAGE POINTER.       *> the responses to the requests at hand
01 OUT-LEN             BINARY-LONG.
01 OUT-CAP             BINARY-LONG.
01 OUT-NEED            BINARY-LONG.
01 SENT                BINARY-LONG.
01 SRC-PTR             USAGE POINTER.
01 W                   BINARY-LONG.         *> where in OUTB the next byte goes

*> ── The request at hand ─────────────────────────────────────────────────────
01 R-STATE             PIC X.               *> I: not all here yet, C: complete
01 R-STATUS            BINARY-SHORT UNSIGNED.   *> 0, or the error to answer with
01 R-LEN               BINARY-LONG.         *> bytes of it: line, headers, body framing
01 R-NEED              BINARY-LONG.         *> when not all here: its whole size, if known
01 R-BODY-LEN          BINARY-LONG.         *> Content-Length; -1 when none
01 R-CLOSE             PIC X.
01 R-KEEP              PIC X.               *> Y: Connection: keep-alive
01 R-CHUNKED           PIC X.
01 R-EXPECT            PIC X.               *> Y: Expect: 100-continue
01 R-HOSTS             BINARY-LONG.
01 P                   BINARY-LONG.         *> where the parser is
01 Q                   BINARY-LONG.
01 NAME-AT             BINARY-LONG.
01 NAME-LEN            BINARY-LONG.
01 VALUE-AT            BINARY-LONG.
01 VALUE-END           BINARY-LONG.
01 VALUE-LEN           BINARY-LONG.
01 NAME-LC             PIC X(32).
01 VALUE-LC            PIC X(256).
01 LC-I                BINARY-LONG.
01 TOK-AT              BINARY-LONG.
01 TOK-LEN             BINARY-LONG.
01 TOK-I               BINARY-LONG.
01 TOK-LC              PIC X(16).
01 NUM                 BINARY-DOUBLE.
01 NUM-OK              PIC X.
01 NUM32               BINARY-LONG.         *> a length: 9 digits at most
01 NUM32-COPY          BINARY-LONG.
01 NUM-NEG             PIC X.
01 DIGITS-SEEN         BINARY-LONG.
01 CH-X                PIC X.
01 CH-N REDEFINES CH-X BINARY-CHAR UNSIGNED.     *> a byte's code
01 HEX-VAL             BINARY-CHAR UNSIGNED.
01 CHUNK-SIZE          BINARY-LONG.
01 BODY-TOTAL          BINARY-LONG.
01 BODY-AT             BINARY-LONG.
01 FRAME-END           BINARY-LONG.
01 CHUNK-AT            BINARY-LONG.
01 SIGNIFICANT         BINARY-LONG.
01 EXT-LEN             BINARY-LONG.
01 COPY-TO             BINARY-LONG.
01 LF-CHAR             PIC X VALUE X"0A".
*> a byte, lower-cased; and a hex digit's value, 16 for none
01 LOWER-TABLE         PIC X(256).
01 HEX-TABLE.
   05 HEX-OF           BINARY-CHAR UNSIGNED OCCURS 256.
01 TABLE-I             BINARY-LONG.
01 UPPER-LETTERS       PIC X(26) VALUE "ABCDEFGHIJKLMNOPQRSTUVWXYZ".
01 LOWER-LETTERS       PIC X(26) VALUE "abcdefghijklmnopqrstuvwxyz".

*> ── The response ────────────────────────────────────────────────────────────
01 SL-200              PIC X(17) VALUE "HTTP/1.1 200 OK" & X"0D0A".
01 SERVER-DATE.                             *> refreshed when the second changes
   05 FILLER           PIC X(6)  VALUE "Date: ".
   05 SD-DATE          PIC X(29) VALUE "Thu, 01 Jan 1970 00:00:00 GMT".
   05 FILLER           PIC X(2)  VALUE X"0D0A".
01 CT-TEXT             PIC X(26) VALUE "Content-Type: text/plain" & X"0D0A".
01 CT-JSON             PIC X(32) VALUE "Content-Type: application/json" & X"0D0A".
01 CT-HTML             PIC X(40) VALUE "Content-Type: text/html; charset=utf-8" & X"0D0A".
01 CT-OCTETS           PIC X(40) VALUE "Content-Type: application/octet-stream" & X"0D0A".
01 CT-NAME             PIC X(14) VALUE "Content-Type: ".
01 CL-NAME             PIC X(16) VALUE "Content-Length: ".
01 GZIP-LINES          PIC X(47) VALUE "Content-Encoding: gzip" & X"0D0A"
                                     & "Vary: Accept-Encoding" & X"0D0A".
01 VARY-LINE           PIC X(23) VALUE "Vary: Accept-Encoding" & X"0D0A".
01 CLOSE-LINE          PIC X(19) VALUE "Connection: close" & X"0D0A".
01 KEEP-LINE           PIC X(24) VALUE "Connection: keep-alive" & X"0D0A".
01 CRLF                PIC X(2)  VALUE X"0D0A".
01 CONTINUE-LINE       PIC X(25) VALUE "HTTP/1.1 100 Continue" & X"0D0A0D0A".
01 DIGIT-CHARS         PIC X(10) VALUE "0123456789".
01 STATUS-LINE         PIC X(64).
01 STATUS-LEN          BINARY-LONG.
01 STATUS-NUM          PIC 9(3).
01 OWN-TYPE-LEN        BINARY-LONG.
01 BODY-PTR            USAGE POINTER.
01 BODY-LEN            BINARY-LONG.
01 NO-BODY             PIC X.               *> Y: 1xx, 204, 304: no body, no length
01 COMPRESSIBLE        PIC X.
01 HEAD-ONLY           PIC X.               *> Y: a HEAD request
*> powers of ten, for writing numbers without dividing
01 POWERS-LIST.
   05 FILLER BINARY-LONG VALUE 1000000000.
   05 FILLER BINARY-LONG VALUE 100000000.
   05 FILLER BINARY-LONG VALUE 10000000.
   05 FILLER BINARY-LONG VALUE 1000000.
   05 FILLER BINARY-LONG VALUE 100000.
   05 FILLER BINARY-LONG VALUE 10000.
   05 FILLER BINARY-LONG VALUE 1000.
   05 FILLER BINARY-LONG VALUE 100.
   05 FILLER BINARY-LONG VALUE 10.
   05 FILLER BINARY-LONG VALUE 1.
01 POWERS REDEFINES POWERS-LIST.
   05 POWER32          BINARY-LONG OCCURS 10.
01 POWER-I             BINARY-LONG.
01 DIGIT               BINARY-LONG.
01 STARTED             PIC X.
01 QUAD-TABLE.
   05 QUAD             PIC X(4) OCCURS 10000.
01 ND                  BINARY-LONG.
01 D1                  BINARY-LONG.
01 D2                  BINARY-LONG.
01 D3                  BINARY-LONG.
01 D4                  BINARY-LONG.

*> ── The clock ───────────────────────────────────────────────────────────────
*> struct timespec, 64 bits a field; seconds since boot and nanoseconds both fit
*> the low half, where the arithmetic is done in 32 bits
01 NOW-TS.
   05 NOW-SEC          BINARY-LONG.
   05 FILLER           BINARY-LONG.
   05 NOW-NSEC         BINARY-LONG.
   05 FILLER           BINARY-LONG.
01 WAIT-TS.
   05 WAIT-SEC-64      BINARY-DOUBLE.
   05 WAIT-NSEC-64     BINARY-DOUBLE.
01 WAIT-SEC            BINARY-LONG.
01 WAIT-NSEC           BINARY-LONG.
01 WALL-SECONDS        BINARY-DOUBLE.
01 SHOWN-SECONDS       BINARY-DOUBLE VALUE -1.
01 TM-STRUCT           PIC X(64).           *> struct tm
01 DATE-TEXT           PIC X(64).
01 DATE-FORMAT         PIC X(32) VALUE Z"%a, %d %b %Y %H:%M:%S GMT".
*> a millisecond count under 1,000, in nanoseconds
01 MS-NS-TABLE.
   05 MS-NS            BINARY-LONG OCCURS 1000.
01 MS-LEFT             BINARY-DOUBLE.
01 MS-LEFT-PARTS REDEFINES MS-LEFT.
   05 MS-LEFT-LOW      BINARY-LONG.         *> MS-LEFT, once under 1,000
   05 FILLER           BINARY-LONG.
01 MS-LEFT32           BINARY-LONG.
01 MAX-SLEEP-MS        BINARY-DOUBLE VALUE 2000000000.
01 PASS-SEC            BINARY-LONG.
01 PASS-NSEC           BINARY-LONG.
01 MS-SECONDS          BINARY-LONG.

*> ── Timers: a pairing heap of deadlines ────────────────────────────────────
01 TM-PTR              USAGE POINTER.
01 PAIRS-PTR           USAGE POINTER.
01 TM-CAP              BINARY-LONG.
01 TM-BYTES            BINARY-DOUBLE.       *> TM-CAP rows of 48 bytes
01 PAIRS-BYTES         BINARY-DOUBLE.       *> TM-CAP entries of 4
01 TM-ROOT             BINARY-LONG VALUE 0.
01 TM-FREE             BINARY-LONG VALUE 0.
01 TI                  BINARY-LONG.
01 TX                  BINARY-LONG.
01 MA                  BINARY-LONG.
01 MB                  BINARY-LONG.
01 MR                  BINARY-LONG.
01 PAIR-COUNT          BINARY-LONG.
01 PAIR-I              BINARY-LONG.
01 SAVED-HANDLER       USAGE PROGRAM-POINTER.
01 SAVED-STATE         BINARY-DOUBLE.
01 SAVED-METHOD        PIC X.
01 SAVED-VERSION       PIC X.
01 SAVED-GZIP          PIC X.
01 SAVED-CLOSE         PIC X.
01 SAVED-FD            BINARY-LONG.
01 SAVED-GEN           BINARY-LONG.

*> ── TLS ─────────────────────────────────────────────────────────────────────
01 TLS-LISTEN-FD       BINARY-LONG VALUE -1.
01 SSL-CTX             USAGE POINTER.
01 SSL-METHOD          USAGE POINTER.
01 SSL                 USAGE POINTER.
01 TLS-CIPHERS         PIC X(32) VALUE Z"ECDHE+AESGCM:ECDHE+CHACHA20".
01 KTLS-OPTION         BINARY-DOUBLE VALUE 8.    *> SSL_OP_ENABLE_KTLS
01 TLS-INFO-CB         USAGE PROGRAM-POINTER.    *> nec-tls-info
01 WBIO                USAGE POINTER.

*> ── gzip: ISA-L's igzip, one stateless deflate a response ───────────────────
01 ZS-PTR              USAGE POINTER.       *> its stream, ZS below
01 ZS-BYTES            BINARY-LONG VALUE 131072.  *> struct isal_zstream: 82,384 in 2.31
01 ZLEVEL-PTR          USAGE POINTER.       *> the level's buffer, and its size
01 ZLEVEL-SIZE         BINARY-LONG.
01 ZBUF-PTR            USAGE POINTER.       *> the output
01 ZBUF-CAP            BINARY-LONG.
01 Z-USED              PIC X.
01 GZIP-WRAPPER        BINARY-SHORT VALUE 1.      *> IGZIP_GZIP
01 STREAM-ENDS         BINARY-SHORT VALUE 1.      *> end_of_stream: all the input is there

*> the record handlers are given
COPY "necronomicon.cpy".

LINKAGE SECTION.
*> nec-setup's copies of what the application passed, space-padded
01 ARG-METHOD          PIC X(16).
01 ARG-PATTERN         PIC X(512).
01 ARG-LEN             BINARY-LONG.
01 ARG-HANDLER         PIC X(64).
01 ARG-CERT            PIC X(512).
01 ARG-KEY             PIC X(512).
01 ARG-NUM             BINARY-LONG.
01 SYS-ERRNO           BINARY-LONG.
01 BUF                 PIC X(268435456).
01 OUTB                PIC X(268435456).
01 HOLD                PIC X(268435456).    *> a connection's kept input or output
*> the connections, by descriptor
01 CONNS.
   05 CN OCCURS 16777216.
      10 CN-KIND       PIC X.               *> low-value: free, L: listener, S: TLS
                                            *> listener, C: connection, T: TLS one,
                                            *> K: TLS one whose sends the kernel
                                            *> encrypts (kTLS): written as they are
      10 CN-STATE      PIC X.               *> R: reading, P: its handler answers
                                            *> later, H: TLS handshake
      10 CN-CLOSING    PIC X.               *> Y: close once the output is out
      10 CN-CONTINUED  PIC X.               *> Y: 100 Continue sent for the request coming
      10 CN-GEN        BINARY-LONG.         *> one more for every connection on the descriptor
      10 CN-NEED       BINARY-LONG.         *> what the request coming needs, when known
      10 CN-SCAN-OFF   BINARY-LONG.         *> a chunked body still coming: where its
      10 CN-SCAN-TOTAL BINARY-LONG.         *> walk got to, and the data seen so far
      10 CN-IN-LEN     BINARY-LONG.
      10 CN-IN-CAP     BINARY-LONG.
      10 CN-OUT-LEN    BINARY-LONG.
      10 CN-OUT-OFF    BINARY-LONG.
      10 CN-OUT-CAP    BINARY-LONG.
      10 CN-IN-PTR     USAGE POINTER.
      10 CN-OUT-PTR    USAGE POINTER.
      10 CN-SSL        USAGE POINTER.
*> the timers
01 TIMERS.
   05 TM OCCURS 16777216.
      10 TM-SEC        BINARY-LONG.         *> the deadline, on CLOCK_MONOTONIC
      10 TM-NSEC       BINARY-LONG.
      10 TM-STATE      BINARY-DOUBLE.
      10 TM-HANDLER    USAGE PROGRAM-POINTER.
      10 TM-CHILD      BINARY-LONG.
      10 TM-SIB        BINARY-LONG.         *> the next sibling; the next free row
      10 TM-FD         BINARY-LONG.
      10 TM-GEN        BINARY-LONG.
      10 TM-METHOD     PIC X.
      10 TM-VERSION    PIC X.
      10 TM-GZIP       PIC X.
      10 TM-CLOSE      PIC X.
      10 FILLER        PIC X(4).
01 PAIRS.
   05 PR               BINARY-LONG OCCURS 16777216.
*> ISA-L's struct isal_zstream (igzip_lib.h, 2.31; offsets checked with offsetof):
*> what a stateless deflate is given and gives back. Its internal state follows.
01 ZS.
   05 ZS-NEXT-IN       USAGE POINTER.       *> 0
   05 ZS-AVAIL-IN      BINARY-LONG.         *> 8
   05 ZS-TOTAL-IN      BINARY-LONG.         *> 12
   05 ZS-NEXT-OUT      USAGE POINTER.       *> 16
   05 ZS-AVAIL-OUT     BINARY-LONG.         *> 24
   05 ZS-TOTAL-OUT     BINARY-LONG.         *> 28
   05 ZS-HUFFTABLES    USAGE POINTER.       *> 32
   05 ZS-LEVEL         BINARY-LONG.         *> 40
   05 ZS-LEVEL-BUF-SIZE BINARY-LONG.        *> 44
   05 ZS-LEVEL-BUF     USAGE POINTER.       *> 48
   05 ZS-END-OF-STREAM BINARY-SHORT.        *> 56
   05 ZS-FLUSH         BINARY-SHORT.        *> 58
   05 ZS-GZIP-FLAG     BINARY-SHORT.        *> 60
   05 ZS-HIST-BITS     BINARY-SHORT.        *> 62

PROCEDURE DIVISION.
NEC-ENTRIES.
    GOBACK.

*> nec-route, nec-use and nec-listen-tls are in nec-setup.cob, which passes
*> them on here with their text in fields of a fixed size.
ENTRY "nec-core-route" USING ARG-METHOD ARG-PATTERN ARG-LEN ARG-HANDLER.
    PERFORM ADD-ROUTE
    GOBACK.

ENTRY "nec-core-use-after" USING ARG-HANDLER.
    IF AFTER-COUNT >= MAX-USES
        DISPLAY "necronomicon: more than 8 middlewares after" UPON SYSERR
        STOP RUN
    END-IF
    ADD 1 TO AFTER-COUNT
    MOVE ARG-HANDLER TO HANDLER-NAME
    SET AFTER-HANDLER(AFTER-COUNT) TO ENTRY HANDLER-NAME
    GOBACK.

ENTRY "nec-core-use" USING ARG-HANDLER.
    IF MW-COUNT >= MAX-USES
        DISPLAY "necronomicon: more than 8 middlewares" UPON SYSERR
        STOP RUN
    END-IF
    ADD 1 TO MW-COUNT
    MOVE ARG-HANDLER TO HANDLER-NAME
    SET MW-HANDLER(MW-COUNT) TO ENTRY HANDLER-NAME
    GOBACK.

*> nec-listen port: the plain HTTP/1.1 port, 8080 unless set; 0 for none.
ENTRY "nec-listen" USING ARG-NUM.
    MOVE ARG-NUM TO CFG-PORT
    GOBACK.

ENTRY "nec-core-tls" USING ARG-NUM ARG-CERT ARG-KEY.
    MOVE ARG-NUM TO CFG-TLS-PORT
    MOVE ARG-CERT TO CFG-CERT                   *> NUL-terminated by nec-setup
    MOVE ARG-KEY TO CFG-KEY
    GOBACK.

*> nec-gzip level: gzip text, JSON and HTML responses for clients that accept it,
*> with ISA-L's igzip at its level 1 to 3 (more is 3); 0 turns it off.
ENTRY "nec-gzip" USING ARG-NUM.
    MOVE ARG-NUM TO CFG-GZIP-LEVEL
    IF CFG-GZIP-LEVEL > 3
        MOVE 3 TO CFG-GZIP-LEVEL
    END-IF
    IF CFG-GZIP-LEVEL < 0
        MOVE 0 TO CFG-GZIP-LEVEL
    END-IF
    GOBACK.

*> nec-max-body bytes: the largest request body taken; 16 MiB unless set.
ENTRY "nec-max-body" USING ARG-NUM.
    MOVE ARG-NUM TO CFG-MAX-BODY
    GOBACK.

*> nec-workers count: worker processes; one per CPU unless set (or NEC_WORKERS).
ENTRY "nec-workers" USING ARG-NUM.
    MOVE ARG-NUM TO CFG-WORKERS
    GOBACK.

*> nec-run: start the workers and serve. It does not return.
ENTRY "nec-run".
    PERFORM RUN-SERVER
    GOBACK.

*> ── Routes ──────────────────────────────────────────────────────────────────

ADD-ROUTE.
    IF ROUTE-COUNT >= MAX-ROUTES
        DISPLAY "necronomicon: more than 64 routes" UPON SYSERR
        STOP RUN
    END-IF
    ADD 1 TO ROUTE-COUNT
    MOVE ROUTE-COUNT TO RX
    MOVE ARG-METHOD TO METHOD-TEXT
    EVALUATE METHOD-TEXT
        WHEN "GET"     MOVE "G" TO RT-METHOD(RX)
        WHEN "HEAD"    MOVE "H" TO RT-METHOD(RX)
        WHEN "POST"    MOVE "P" TO RT-METHOD(RX)
        WHEN "PUT"     MOVE "U" TO RT-METHOD(RX)
        WHEN "DELETE"  MOVE "D" TO RT-METHOD(RX)
        WHEN "PATCH"   MOVE "A" TO RT-METHOD(RX)
        WHEN "OPTIONS" MOVE "O" TO RT-METHOD(RX)
        WHEN "*"       MOVE "*" TO RT-METHOD(RX)
        WHEN OTHER
            DISPLAY "necronomicon: unknown method " METHOD-TEXT UPON SYSERR
            STOP RUN
    END-EVALUATE
    MOVE ARG-HANDLER TO HANDLER-NAME
    SET RT-HANDLER(RX) TO ENTRY HANDLER-NAME
    MOVE ARG-PATTERN TO PAT
    MOVE ARG-LEN TO PAT-LEN
    *> the path, to the "?"
    MOVE PAT-LEN TO PAT-PATH-LEN
    PERFORM VARYING PAT-I FROM 1 BY 1 UNTIL PAT-I > PAT-LEN
        IF PAT(PAT-I:1) = "?"
            COMPUTE PAT-PATH-LEN = PAT-I - 1
            EXIT PERFORM
        END-IF
    END-PERFORM
    MOVE SPACES TO RT-PATH(RX)
    MOVE PAT(1:PAT-PATH-LEN) TO RT-PATH(RX)
    MOVE 0 TO RT-PIECE-COUNT(RX) RT-PARAM-COUNT(RX) RT-QCOUNT(RX)
    MOVE 1 TO PAT-I
    PERFORM UNTIL PAT-I > PAT-PATH-LEN
        ADD 1 TO RT-PIECE-COUNT(RX)
        MOVE RT-PIECE-COUNT(RX) TO PIECE-I
        IF PIECE-I > MAX-PIECES
            DISPLAY "necronomicon: too many parts in " PAT(1:PAT-LEN) UPON SYSERR
            STOP RUN
        END-IF
        IF PAT(PAT-I:1) = "{"
            MOVE "P" TO RT-PIECE-KIND(RX, PIECE-I)
            ADD 1 TO RT-PARAM-COUNT(RX)
            PERFORM UNTIL PAT-I > PAT-PATH-LEN OR PAT(PAT-I:1) = "}"
                ADD 1 TO PAT-I
            END-PERFORM
            ADD 1 TO PAT-I
        ELSE
            MOVE "L" TO RT-PIECE-KIND(RX, PIECE-I)
            MOVE PAT-I TO RT-PIECE-AT(RX, PIECE-I)
            PERFORM UNTIL PAT-I > PAT-PATH-LEN OR PAT(PAT-I:1) = "{"
                ADD 1 TO PAT-I
            END-PERFORM
            COMPUTE RT-PIECE-LEN(RX, PIECE-I) = PAT-I - RT-PIECE-AT(RX, PIECE-I)
        END-IF
    END-PERFORM
    *> the query's names, & between them
    COMPUTE PAT-I = PAT-PATH-LEN + 2
    PERFORM UNTIL PAT-I > PAT-LEN
        MOVE PAT-I TO PAT-J
        PERFORM UNTIL PAT-J > PAT-LEN OR PAT(PAT-J:1) = "&"
            ADD 1 TO PAT-J
        END-PERFORM
        IF PAT-J > PAT-I AND RT-QCOUNT(RX) < MAX-QNAMES
            ADD 1 TO RT-QCOUNT(RX)
            MOVE SPACES TO RT-QNAME(RX, RT-QCOUNT(RX))
            MOVE PAT(PAT-I:PAT-J - PAT-I) TO RT-QNAME(RX, RT-QCOUNT(RX))
            COMPUTE RT-QNAME-LEN(RX, RT-QCOUNT(RX)) = PAT-J - PAT-I
        END-IF
        COMPUTE PAT-I = PAT-J + 1
    END-PERFORM
    IF RT-PARAM-COUNT(RX) + RT-QCOUNT(RX) > 8
        DISPLAY "necronomicon: more than 8 parameters in " PAT(1:PAT-LEN) UPON SYSERR
        STOP RUN
    END-IF.

*> ── Starting ────────────────────────────────────────────────────────────────

RUN-SERVER.
    PERFORM PREPARE-TABLES
    PERFORM COUNT-WORKERS
    CALL "getpid" RETURNING CALL-RESULT
    MOVE RESULT TO PARENT-PID
    *> the parent only waits: for a signal to stop, or a worker that died
    CALL "sigemptyset" USING BY REFERENCE SIG-SET RETURNING CALL-RESULT
    CALL "sigaddset" USING BY REFERENCE SIG-SET BY VALUE SIG-TERM RETURNING CALL-RESULT
    CALL "sigaddset" USING BY REFERENCE SIG-SET BY VALUE SIG-INT RETURNING CALL-RESULT
    CALL "sigaddset" USING BY REFERENCE SIG-SET BY VALUE SIG-CHLD RETURNING CALL-RESULT
    CALL "sigprocmask" USING BY VALUE SIG-BLOCK BY REFERENCE SIG-SET BY VALUE 0
        RETURNING CALL-RESULT
    IF WORKERS > 1024
        MOVE 1024 TO WORKERS
    END-IF
    PERFORM VARYING WORKER-I FROM 1 BY 1 UNTIL WORKER-I > WORKERS
        PERFORM START-WORKER
    END-PERFORM
    MOVE WORKERS TO WORKERS-SHOWN
    MOVE CFG-PORT TO PORT-SHOWN
    IF CFG-TLS-PORT > 0
        MOVE CFG-TLS-PORT TO TLS-PORT-SHOWN
        DISPLAY "necronomicon: " FUNCTION TRIM(WORKERS-SHOWN) " workers on :"
            FUNCTION TRIM(PORT-SHOWN) " and :" FUNCTION TRIM(TLS-PORT-SHOWN) " (TLS)"
            UPON SYSERR
    ELSE
        DISPLAY "necronomicon: " FUNCTION TRIM(WORKERS-SHOWN) " workers on :"
            FUNCTION TRIM(PORT-SHOWN) UPON SYSERR
    END-IF
    PERFORM SUPERVISE.

SUPERVISE.
    *> SIGTERM or SIGINT stops the workers, and then the parent. A worker that
    *> stops on its own is started again; ten in a row that last under a second
    *> each - a port taken, say - stop everything.
    PERFORM FOREVER
        CALL "sigwaitinfo" USING BY REFERENCE SIG-SET BY VALUE 0 RETURNING CALL-RESULT
        EVALUATE RESULT
            WHEN SIG-CHLD
                PERFORM REPLACE-WORKERS
            WHEN SIG-TERM
            WHEN SIG-INT
                PERFORM STOP-WORKERS
                MOVE 0 TO RETURN-CODE
                STOP RUN
        END-EVALUATE
    END-PERFORM.

REPLACE-WORKERS.
    PERFORM FOREVER
        CALL "waitpid" USING BY VALUE -1 BY REFERENCE WAIT-STATUS BY VALUE 1
            RETURNING CALL-RESULT                *> WNOHANG
        IF RESULT <= 0
            EXIT PERFORM
        END-IF
        MOVE RESULT TO DEAD-PID
        PERFORM VARYING WORKER-I FROM 1 BY 1 UNTIL WORKER-I > WORKERS
            IF WORKER-PID(WORKER-I) = DEAD-PID
                EXIT PERFORM
            END-IF
        END-PERFORM
        IF WORKER-I > WORKERS
            EXIT PERFORM
        END-IF
        CALL "time" USING BY VALUE 0 RETURNING CALL-RESULT
        MOVE CALL-RESULT-64 TO WALL-SECONDS
        SUBTRACT WORKER-STARTED(WORKER-I) FROM WALL-SECONDS
        IF WALL-SECONDS < 1
            ADD 1 TO QUICK-STOPS
        ELSE
            MOVE ZERO TO QUICK-STOPS
        END-IF
        IF QUICK-STOPS >= 10
            DISPLAY "necronomicon: workers keep stopping at once; stopping" UPON SYSERR
            PERFORM STOP-WORKERS
            MOVE 1 TO RETURN-CODE
            STOP RUN
        END-IF
        MOVE DEAD-PID TO PID-SHOWN
        DISPLAY "necronomicon: worker " FUNCTION TRIM(PID-SHOWN)
            " stopped; starting another" UPON SYSERR
        PERFORM START-WORKER
    END-PERFORM.

START-WORKER.
    *> worker WORKER-I, forked: the child serves, the parent notes its pid
    CALL "time" USING BY VALUE 0 RETURNING CALL-RESULT
    MOVE CALL-RESULT-64 TO WORKER-STARTED(WORKER-I)
    CALL "fork" RETURNING CALL-RESULT
    IF RESULT = 0
        PERFORM WORKER-MAIN
    END-IF
    IF RESULT < 0
        DISPLAY "necronomicon: fork failed" UPON SYSERR
        MOVE ZERO TO WORKER-PID(WORKER-I)
    ELSE
        MOVE RESULT TO WORKER-PID(WORKER-I)
    END-IF.

STOP-WORKERS.
    PERFORM VARYING WORKER-I FROM 1 BY 1 UNTIL WORKER-I > WORKERS
        IF WORKER-PID(WORKER-I) > 0
            CALL "kill" USING BY VALUE WORKER-PID(WORKER-I) BY VALUE SIG-TERM
                RETURNING CALL-RESULT
        END-IF
    END-PERFORM.

PREPARE-TABLES.
    *> bytes lower-cased, hex digits' values
    PERFORM VARYING TABLE-I FROM 1 BY 1 UNTIL TABLE-I > 256
        MOVE FUNCTION CHAR(TABLE-I) TO LOWER-TABLE(TABLE-I:1)
        MOVE 16 TO HEX-OF(TABLE-I)
    END-PERFORM
    INSPECT LOWER-TABLE CONVERTING UPPER-LETTERS TO LOWER-LETTERS
    MOVE ZERO TO TABLE-I
    PERFORM VARYING D1 FROM 1 BY 1 UNTIL D1 > 10
      PERFORM VARYING D2 FROM 1 BY 1 UNTIL D2 > 10
        PERFORM VARYING D3 FROM 1 BY 1 UNTIL D3 > 10
          PERFORM VARYING D4 FROM 1 BY 1 UNTIL D4 > 10
            ADD 1 TO TABLE-I
            MOVE DIGIT-CHARS(D1:1) TO QUAD(TABLE-I)(1:1)
            MOVE DIGIT-CHARS(D2:1) TO QUAD(TABLE-I)(2:1)
            MOVE DIGIT-CHARS(D3:1) TO QUAD(TABLE-I)(3:1)
            MOVE DIGIT-CHARS(D4:1) TO QUAD(TABLE-I)(4:1)
          END-PERFORM
        END-PERFORM
      END-PERFORM
    END-PERFORM
    PERFORM VARYING TABLE-I FROM 0 BY 1 UNTIL TABLE-I > 9
        MOVE TABLE-I TO HEX-OF(TABLE-I + 49)
    END-PERFORM
    PERFORM VARYING TABLE-I FROM 0 BY 1 UNTIL TABLE-I > 5
        COMPUTE HEX-OF(TABLE-I + 66) = TABLE-I + 10
        COMPUTE HEX-OF(TABLE-I + 98) = TABLE-I + 10
    END-PERFORM
    PERFORM VARYING TABLE-I FROM 0 BY 1 UNTIL TABLE-I > 999
        COMPUTE MS-NS(TABLE-I + 1) = TABLE-I * 1000000
    END-PERFORM.

COUNT-WORKERS.
    *> NEC_PORT, when set, is the plain port whatever nec-listen said
    MOVE SPACES TO ENV-VALUE
    ACCEPT ENV-VALUE FROM ENVIRONMENT "NEC_PORT"
    IF ENV-VALUE NOT = SPACES
        MOVE FUNCTION NUMVAL(ENV-VALUE) TO CFG-PORT
    END-IF
    *> one worker for every CPU this process may run on - the container's cpuset -
    *> unless NEC_WORKERS or nec-workers says otherwise
    MOVE CFG-WORKERS TO WORKERS
    MOVE SPACES TO ENV-VALUE
    ACCEPT ENV-VALUE FROM ENVIRONMENT "NEC_WORKERS"
    IF ENV-VALUE NOT = SPACES
        MOVE FUNCTION NUMVAL(ENV-VALUE) TO WORKERS
    END-IF
    IF WORKERS > 0
        EXIT PARAGRAPH
    END-IF
    MOVE LOW-VALUES TO CPU-MASK
    CALL "sched_getaffinity" USING BY VALUE 0 BY VALUE 128 BY REFERENCE CPU-MASK
        RETURNING CALL-RESULT
    PERFORM VARYING MASK-I FROM 1 BY 1 UNTIL MASK-I > 128
        COMPUTE MASK-BYTE = FUNCTION ORD(CPU-MASK(MASK-I:1)) - 1
        PERFORM UNTIL MASK-BYTE = 0
            DIVIDE MASK-BYTE BY 2 GIVING MASK-BYTE REMAINDER MASK-BIT
            ADD MASK-BIT TO WORKERS
        END-PERFORM
    END-PERFORM
    IF WORKERS < 1
        MOVE 1 TO WORKERS
    END-IF.

PIN-WORKER.
    *> a worker on a CPU of its own: the WORKER-Ith the process may run on, round
    *> again past the last. Woken, it is where its memory and caches already are.
    MOVE LOW-VALUES TO CPU-MASK
    CALL "sched_getaffinity" USING BY VALUE 0 BY VALUE 128 BY REFERENCE CPU-MASK
        RETURNING CALL-RESULT
    IF RESULT NOT = 0
        EXIT PARAGRAPH
    END-IF
    MOVE ZERO TO PIN-COUNT
    PERFORM VARYING MASK-I FROM 1 BY 1 UNTIL MASK-I > 128
        COMPUTE MASK-BYTE = FUNCTION ORD(CPU-MASK(MASK-I:1)) - 1
        PERFORM UNTIL MASK-BYTE = 0
            DIVIDE MASK-BYTE BY 2 GIVING MASK-BYTE REMAINDER MASK-BIT
            ADD MASK-BIT TO PIN-COUNT
        END-PERFORM
    END-PERFORM
    IF PIN-COUNT < 2
        EXIT PARAGRAPH
    END-IF
    COMPUTE PIN-TARGET = FUNCTION MOD(WORKER-I - 1, PIN-COUNT)
    MOVE ZERO TO PIN-SEEN
    PERFORM VARYING MASK-I FROM 1 BY 1 UNTIL MASK-I > 128
        COMPUTE MASK-BYTE = FUNCTION ORD(CPU-MASK(MASK-I:1)) - 1
        MOVE 1 TO PIN-BIT-VALUE
        PERFORM UNTIL MASK-BYTE = 0
            DIVIDE MASK-BYTE BY 2 GIVING MASK-BYTE REMAINDER MASK-BIT
            IF MASK-BIT = 1
                IF PIN-SEEN = PIN-TARGET
                    MOVE LOW-VALUES TO PIN-MASK
                    MOVE FUNCTION CHAR(PIN-BIT-VALUE + 1) TO PIN-MASK(MASK-I:1)
                    CALL "sched_setaffinity" USING BY VALUE 0 BY VALUE 128
                        BY REFERENCE PIN-MASK RETURNING CALL-RESULT
                    EXIT PARAGRAPH
                END-IF
                ADD 1 TO PIN-SEEN
            END-IF
            ADD PIN-BIT-VALUE TO PIN-BIT-VALUE
        END-PERFORM
    END-PERFORM.

WORKER-MAIN.
    *> a worker: signals back to normal, gone when the parent is
    CALL "sigemptyset" USING BY REFERENCE EMPTY-SET RETURNING CALL-RESULT
    CALL "sigprocmask" USING BY VALUE SIG-SETMASK BY REFERENCE EMPTY-SET BY VALUE 0
        RETURNING CALL-RESULT
    CALL "prctl" USING BY VALUE PR-SET-PDEATHSIG BY VALUE SIG-KILL BY VALUE 0 BY VALUE 0
        BY VALUE 0 RETURNING CALL-RESULT
    CALL "prctl" USING BY VALUE PR-SET-TIMERSLACK BY VALUE 1 BY VALUE 0 BY VALUE 0
        BY VALUE 0 RETURNING CALL-RESULT
    PERFORM PIN-WORKER
    CALL "getppid" RETURNING CALL-RESULT
    IF RESULT NOT = PARENT-PID
        STOP RUN
    END-IF
    *> SIGPIPE ignored: a peer that is gone is an error from send, not a signal.
    *> SIGTERM and SIGINT stop a worker quietly, not through libcob's handler.
    CALL "signal" USING BY VALUE SIG-PIPE BY VALUE 1 RETURNING CALL-RESULT
    CALL "signal" USING BY VALUE SIG-TERM BY VALUE 0 RETURNING CALL-RESULT
    CALL "signal" USING BY VALUE SIG-INT BY VALUE 0 RETURNING CALL-RESULT
    CALL "__errno_location" RETURNING ERRNO-PTR
    SET ADDRESS OF SYS-ERRNO TO ERRNO-PTR
    CALL "epoll_create1" USING BY VALUE EPOLL-CLOEXEC RETURNING CALL-RESULT
    MOVE RESULT TO EPOLL-FD
    CALL "open" USING BY REFERENCE DEV-NULL BY VALUE O-RDONLY-CLOEXEC RETURNING CALL-RESULT
    MOVE RESULT TO SPARE-FD
    *> the connections' table, the output, the body handlers write, the timers
    MOVE 4096 TO CONN-CAP
    MOVE 262144 TO CONN-BYTES
    CALL "calloc" USING BY VALUE CONN-BYTES BY VALUE 1 RETURNING CALL-RESULT
    SET CONN-PTR TO CALL-RESULT
    SET ADDRESS OF CONNS TO CONN-PTR
    MOVE 262144 TO OUT-CAP
    COMPUTE IO-LEN = OUT-CAP + SLACK
    CALL "malloc" USING BY VALUE IO-LEN RETURNING CALL-RESULT
    SET OUT-PTR TO CALL-RESULT
    SET ADDRESS OF OUTB TO OUT-PTR
    MOVE 65536 TO NS-CAP OF NEC-OUT
    CALL "malloc" USING BY VALUE NS-CAP OF NEC-OUT RETURNING CALL-RESULT
    SET NS-PTR OF NEC-OUT TO CALL-RESULT
    MOVE 1024 TO TM-CAP
    MOVE 49152 TO TM-BYTES
    MOVE 4096 TO PAIRS-BYTES
    CALL "calloc" USING BY VALUE TM-BYTES BY VALUE 1 RETURNING CALL-RESULT
    SET TM-PTR TO CALL-RESULT
    SET ADDRESS OF TIMERS TO TM-PTR
    CALL "calloc" USING BY VALUE PAIRS-BYTES BY VALUE 1 RETURNING CALL-RESULT
    SET PAIRS-PTR TO CALL-RESULT
    SET ADDRESS OF PAIRS TO PAIRS-PTR
    PERFORM VARYING TI FROM 1 BY 1 UNTIL TI > TM-CAP
        COMPUTE TM-SIB(TI) = TI + 1
    END-PERFORM
    MOVE 0 TO TM-SIB(TM-CAP)
    MOVE 1 TO TM-FREE
    IF CFG-GZIP-LEVEL > 0
        *> ISA-L's stream, the buffer its level works in - the header's default
        *> size for the level - and the output
        CALL "malloc" USING BY VALUE ZS-BYTES RETURNING CALL-RESULT
        SET ZS-PTR TO CALL-RESULT
        SET ADDRESS OF ZS TO ZS-PTR
        EVALUATE CFG-GZIP-LEVEL
            WHEN 1
                MOVE 282624 TO ZLEVEL-SIZE      *> ISAL_DEF_LVL1_DEFAULT
            WHEN 2
                MOVE 331776 TO ZLEVEL-SIZE      *> ISAL_DEF_LVL2_DEFAULT
            WHEN OTHER
                MOVE 348160 TO ZLEVEL-SIZE      *> ISAL_DEF_LVL3_DEFAULT
        END-EVALUATE
        CALL "malloc" USING BY VALUE ZLEVEL-SIZE RETURNING CALL-RESULT
        SET ZLEVEL-PTR TO CALL-RESULT
        MOVE 262144 TO ZBUF-CAP
        CALL "malloc" USING BY VALUE ZBUF-CAP RETURNING CALL-RESULT
        SET ZBUF-PTR TO CALL-RESULT
        IF ZS-PTR = NULL OR ZLEVEL-PTR = NULL OR ZBUF-PTR = NULL
            DISPLAY "necronomicon: no memory for gzip" UPON SYSERR
            STOP RUN
        END-IF
    END-IF
    IF CFG-PORT > 0
        DIVIDE CFG-PORT BY 256 GIVING LA-PORT-HI REMAINDER LA-PORT-LO
        PERFORM OPEN-LISTENER
        MOVE LISTEN-FD TO SOCK
        PERFORM ENSURE-CONN-ROW
        MOVE "L" TO CN-KIND(CX)
    END-IF
    IF CFG-TLS-PORT > 0
        PERFORM OPEN-TLS
        DIVIDE CFG-TLS-PORT BY 256 GIVING LA-PORT-HI REMAINDER LA-PORT-LO
        PERFORM OPEN-LISTENER
        MOVE LISTEN-FD TO TLS-LISTEN-FD SOCK
        PERFORM ENSURE-CONN-ROW
        MOVE "S" TO CN-KIND(CX)
    END-IF
    PERFORM REFRESH-DATE
    PERFORM EVENT-LOOP
    STOP RUN.

OPEN-LISTENER.
    *> A connection accepted from a listener starts with the listener's options, so
    *> TCP_NODELAY is set here once, not on every connection.
    CALL "socket" USING BY VALUE AF-INET BY VALUE SOCK-STREAM-NBC BY VALUE 0
        RETURNING CALL-RESULT
    MOVE RESULT TO LISTEN-FD
    IF LISTEN-FD < 0
        DISPLAY "necronomicon: socket failed, errno " SYS-ERRNO UPON SYSERR
        STOP RUN
    END-IF
    CALL "setsockopt" USING BY VALUE LISTEN-FD BY VALUE SOL-SOCKET BY VALUE SO-REUSEADDR
        BY REFERENCE INT-ONE BY VALUE 4 RETURNING CALL-RESULT
    CALL "setsockopt" USING BY VALUE LISTEN-FD BY VALUE SOL-SOCKET BY VALUE SO-REUSEPORT
        BY REFERENCE INT-ONE BY VALUE 4 RETURNING CALL-RESULT
    CALL "setsockopt" USING BY VALUE LISTEN-FD BY VALUE IPPROTO-TCP BY VALUE TCP-NODELAY
        BY REFERENCE INT-ONE BY VALUE 4 RETURNING CALL-RESULT
    CALL "bind" USING BY VALUE LISTEN-FD BY REFERENCE LISTEN-ADDR BY VALUE 16
        RETURNING CALL-RESULT
    IF RESULT < 0
        DISPLAY "necronomicon: bind failed, errno " SYS-ERRNO UPON SYSERR
        STOP RUN
    END-IF
    CALL "listen" USING BY VALUE LISTEN-FD BY VALUE 65535 RETURNING CALL-RESULT
    IF RESULT < 0
        DISPLAY "necronomicon: listen failed, errno " SYS-ERRNO UPON SYSERR
        STOP RUN
    END-IF
    MOVE LISTEN-FD TO IN-EVENT-FD
    CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-ADD BY VALUE LISTEN-FD
        BY REFERENCE IN-EVENT RETURNING CALL-RESULT.

OPEN-TLS.
    *> OpenSSL does the handshake and the records: TLS 1.2 and 1.3, the 1.2 suites
    *> limited to ECDHE with an AEAD cipher. Over TLS 1.3 the kernel takes the
    *> sending side once the handshake is done, when it can (kTLS, the tls module):
    *> SSL_OP_ENABLE_KTLS, and nec-tls-info keeps the receiving side in OpenSSL.
    CALL "TLS_server_method" RETURNING CALL-RESULT
    SET SSL-METHOD TO CALL-RESULT
    CALL "SSL_CTX_new" USING BY VALUE SSL-METHOD RETURNING CALL-RESULT
    SET SSL-CTX TO CALL-RESULT
    CALL "SSL_CTX_ctrl" USING BY VALUE SSL-CTX BY VALUE SSL-CTRL-MIN-PROTO
        BY VALUE TLS1-2-VERSION BY VALUE 0 RETURNING CALL-RESULT
    CALL "SSL_CTX_ctrl" USING BY VALUE SSL-CTX BY VALUE SSL-CTRL-MODE
        BY VALUE SSL-MODES BY VALUE 0 RETURNING CALL-RESULT
    CALL "SSL_CTX_ctrl" USING BY VALUE SSL-CTX BY VALUE SSL-CTRL-READ-AHEAD
        BY VALUE 1 BY VALUE 0 RETURNING CALL-RESULT
    CALL "SSL_CTX_set_cipher_list" USING BY VALUE SSL-CTX BY REFERENCE TLS-CIPHERS
        RETURNING CALL-RESULT
    CALL "SSL_CTX_set_options" USING BY VALUE SSL-CTX BY VALUE KTLS-OPTION
        RETURNING CALL-RESULT
    SET TLS-INFO-CB TO ENTRY "nec-tls-info"
    CALL "SSL_CTX_set_info_callback" USING BY VALUE SSL-CTX BY VALUE TLS-INFO-CB
        RETURNING CALL-RESULT
    CALL "SSL_CTX_use_certificate_chain_file" USING BY VALUE SSL-CTX BY REFERENCE CFG-CERT
        RETURNING CALL-RESULT
    IF RESULT NOT = 1
        DISPLAY "necronomicon: cannot use the certificate " CFG-CERT UPON SYSERR
        STOP RUN
    END-IF
    CALL "SSL_CTX_use_PrivateKey_file" USING BY VALUE SSL-CTX BY REFERENCE CFG-KEY
        BY VALUE SSL-FILETYPE-PEM RETURNING CALL-RESULT
    IF RESULT NOT = 1
        DISPLAY "necronomicon: cannot use the key " CFG-KEY UPON SYSERR
        STOP RUN
    END-IF.

ENSURE-CONN-ROW.
    *> CONNS has a row for SOCK; CX is it. DEAD when there is no memory for it.
    MOVE "N" TO DEAD
    MOVE SOCK TO CX
    ADD 1 TO CX
    IF CX <= CONN-CAP
        EXIT PARAGRAPH
    END-IF
    MOVE CONN-BYTES TO OLD-BYTES
    MOVE CONN-CAP TO NEW-CAP
    MOVE CONN-BYTES TO GROW-BYTES
    PERFORM UNTIL CX <= NEW-CAP
        ADD NEW-CAP TO NEW-CAP
        ADD GROW-BYTES TO GROW-BYTES
    END-PERFORM
    CALL "realloc" USING BY VALUE CONN-PTR BY VALUE GROW-BYTES RETURNING CALL-RESULT
    IF CALL-RESULT = NULL
        MOVE "Y" TO DEAD
        EXIT PARAGRAPH
    END-IF
    SET CONN-PTR TO CALL-RESULT
    SET ADDRESS OF CONNS TO CONN-PTR
    MOVE NEW-CAP TO CONN-CAP
    MOVE GROW-BYTES TO CONN-BYTES
    SUBTRACT OLD-BYTES FROM GROW-BYTES
    SET ADDRESS OF HOLD TO CONN-PTR
    CALL "memset" USING BY REFERENCE HOLD(OLD-BYTES + 1:) BY VALUE 0 BY VALUE GROW-BYTES
        RETURNING CALL-RESULT.

EVENT-LOOP.
    PERFORM FOREVER
        IF TM-ROOT = 0
            CALL "syscall" USING BY VALUE SYS-EPOLL-WAIT BY VALUE EPOLL-FD
                BY REFERENCE EVENT-LIST BY VALUE MAX-EVENTS BY VALUE -1
                RETURNING CALL-RESULT
        ELSE
            PERFORM SET-WAIT
            CALL "syscall" USING BY VALUE SYS-EPOLL-PWAIT2 BY VALUE EPOLL-FD
                BY REFERENCE EVENT-LIST BY VALUE MAX-EVENTS BY REFERENCE WAIT-TS
                BY VALUE 0 BY VALUE 0 RETURNING CALL-RESULT
        END-IF
        MOVE RESULT TO EVENT-COUNT
        PERFORM REFRESH-DATE
        PERFORM VARYING EVENT-I FROM ONE BY 1 UNTIL EVENT-I > EVENT-COUNT
            MOVE EV-FD(EVENT-I) TO SOCK
            MOVE SOCK TO CX
            ADD 1 TO CX
            EVALUATE CN-KIND(CX)
                WHEN "C"
                WHEN "T"
                WHEN "K"
                    *> output waiting goes first; then a handshake, or requests
                    EVALUATE TRUE
                        WHEN CN-OUT-LEN(CX) > 0
                            PERFORM SEND-PENDING
                        WHEN CN-STATE(CX) = "H"
                            PERFORM TLS-HANDSHAKE
                        WHEN CN-STATE(CX) = "F"
                            PERFORM CLOSE-GENTLY        *> writable: the close goes on
                        WHEN OTHER
                            PERFORM READ-REQUESTS
                    END-EVALUATE
                WHEN "L"
                WHEN "S"
                    PERFORM ACCEPT-CONNECTION
            END-EVALUATE
            *> timers that come due while a batch is served go out between its
            *> events, every 8, rather than after the whole batch
            ADD 1 TO SINCE-TIMERS
            IF SINCE-TIMERS >= 8
                MOVE ZERO TO SINCE-TIMERS
                IF TM-ROOT NOT = 0
                    PERFORM RUN-TIMERS
                END-IF
            END-IF
        END-PERFORM
        IF TM-ROOT NOT = 0
            MOVE ZERO TO SINCE-TIMERS
            PERFORM RUN-TIMERS
        END-IF
    END-PERFORM.

REFRESH-DATE.
    *> the Date header, written once a second
    CALL "time" USING BY VALUE 0 RETURNING CALL-RESULT
    IF CALL-RESULT-64 = SHOWN-SECONDS
        EXIT PARAGRAPH
    END-IF
    MOVE CALL-RESULT-64 TO SHOWN-SECONDS WALL-SECONDS
    CALL "gmtime_r" USING BY REFERENCE WALL-SECONDS BY REFERENCE TM-STRUCT
        RETURNING CALL-RESULT
    CALL "strftime" USING BY REFERENCE DATE-TEXT BY VALUE 64 BY REFERENCE DATE-FORMAT
        BY REFERENCE TM-STRUCT RETURNING CALL-RESULT
    IF RESULT = 29
        MOVE DATE-TEXT(1:29) TO SD-DATE
    END-IF.

ACCEPT-CONNECTION.
    *> One connection per event: the listener is level-triggered, so the next wait
    *> reports any other, and a worker keeps to the connections it is serving while
    *> the rest wait in the kernel's queue, where any worker may take them.
    CALL "accept4" USING BY VALUE SOCK BY VALUE 0 BY VALUE 0 BY VALUE SOCK-NBC
        RETURNING CALL-RESULT
    MOVE RESULT TO NEW-FD
    IF NEW-FD < 0
        IF SYS-ERRNO = E-MFILE OR SYS-ERRNO = E-NFILE
            *> out of descriptors: the listener would stay ready and the loop spin.
            *> The spare one is given up to take the connection and close it.
            CALL "close" USING BY VALUE SPARE-FD RETURNING CALL-RESULT
            CALL "accept4" USING BY VALUE SOCK BY VALUE 0 BY VALUE 0 BY VALUE SOCK-NBC
                RETURNING CALL-RESULT
            IF RESULT >= 0
                CALL "close" USING BY VALUE RESULT RETURNING CALL-RESULT
            END-IF
            CALL "open" USING BY REFERENCE DEV-NULL BY VALUE O-RDONLY-CLOEXEC
                RETURNING CALL-RESULT
            MOVE RESULT TO SPARE-FD
        END-IF
        EXIT PARAGRAPH
    END-IF
    IF CN-KIND(CX) = "S"
        CALL "SSL_new" USING BY VALUE SSL-CTX RETURNING CALL-RESULT
        SET SSL TO CALL-RESULT
        CALL "SSL_set_fd" USING BY VALUE SSL BY VALUE NEW-FD RETURNING CALL-RESULT
        CALL "SSL_set_accept_state" USING BY VALUE SSL RETURNING CALL-RESULT
    END-IF
    MOVE CN-KIND(CX) TO CH-X
    MOVE NEW-FD TO SOCK
    PERFORM ENSURE-CONN-ROW
    IF DEAD = "Y"
        CALL "close" USING BY VALUE NEW-FD RETURNING CALL-RESULT
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO CN-GEN(CX)
    MOVE ZERO TO CN-NEED(CX) CN-IN-LEN(CX) CN-IN-CAP(CX) CN-OUT-LEN(CX) CN-OUT-OFF(CX)
        CN-OUT-CAP(CX) CN-SCAN-OFF(CX) CN-SCAN-TOTAL(CX)
    SET CN-IN-PTR(CX) CN-OUT-PTR(CX) CN-SSL(CX) TO NULL
    MOVE "N" TO CN-CLOSING(CX) CN-CONTINUED(CX)
    IF CH-X = "S"
        MOVE "T" TO CN-KIND(CX)
        MOVE "H" TO CN-STATE(CX)
        SET CN-SSL(CX) TO SSL
    ELSE
        MOVE "C" TO CN-KIND(CX)
        MOVE "R" TO CN-STATE(CX)
    END-IF
    MOVE NEW-FD TO IN-EVENT-FD
    CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-ADD BY VALUE NEW-FD
        BY REFERENCE IN-EVENT RETURNING CALL-RESULT.

TLS-HANDSHAKE.
    *> OpenSSL's error queue is per thread: anything left in it from another
    *> connection would make SSL_get_error report a failure here
    PERFORM CLEAR-SSL-ERRORS
    CALL "SSL_do_handshake" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
    IF RESULT = 1
        MOVE "R" TO CN-STATE(CX)
        *> when the kernel took the keys for sending, responses go to the socket
        *> as they are and it makes the records; OpenSSL still reads them
        CALL "SSL_get_wbio" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
        SET WBIO TO CALL-RESULT
        CALL "BIO_ctrl" USING BY VALUE WBIO BY VALUE BIO-GET-KTLS-SEND BY VALUE 0
            BY VALUE 0 RETURNING CALL-RESULT
        IF RESULT > 0
            MOVE "K" TO CN-KIND(CX)
        END-IF
        MOVE SOCK TO IN-EVENT-FD
        CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
            BY REFERENCE IN-EVENT RETURNING CALL-RESULT
        *> the client's first request may have come with its Finished
        PERFORM READ-REQUESTS
        EXIT PARAGRAPH
    END-IF
    CALL "SSL_get_error" USING BY VALUE CN-SSL(CX) BY VALUE RESULT RETURNING CALL-RESULT
    EVALUATE RESULT
        WHEN SSL-WANT-READ
            MOVE SOCK TO IN-EVENT-FD
            CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
                BY REFERENCE IN-EVENT RETURNING CALL-RESULT
        WHEN SSL-WANT-WRITE
            MOVE SOCK TO OUT-EVENT-FD
            CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
                BY REFERENCE OUT-EVENT RETURNING CALL-RESULT
        WHEN OTHER
            PERFORM CLOSE-CONNECTION
    END-EVALUATE.

READ-REQUESTS.
    *> read what came, behind the start of a request kept from an earlier read
    PERFORM FOREVER
        PERFORM USE-INPUT
        IF DEAD = "Y"
            PERFORM CLOSE-CONNECTION
            EXIT PARAGRAPH
        END-IF
        MOVE BCAP TO IO-LEN
        SUBTRACT BLEN FROM IO-LEN
        PERFORM IO-RECV
        EVALUATE TRUE
            WHEN IO-N > 0
                CONTINUE
            WHEN IO-N = -1
                EXIT PARAGRAPH                  *> nothing after all: kept bytes stay
            WHEN IO-N = 0
                PERFORM PEER-DONE               *> the peer will send no more
                EXIT PARAGRAPH
            WHEN OTHER
                PERFORM CLOSE-CONNECTION        *> the connection failed
                EXIT PARAGRAPH
        END-EVALUATE
        ADD IO-N TO BLEN
        EVALUATE TRUE
            WHEN CN-STATE(CX) = "P"
                *> its handler answers later: what comes meanwhile waits
                MOVE ONE TO KEEP-FROM
                PERFORM KEEP-INPUT
            WHEN CN-NEED(CX) > BLEN
                MOVE ONE TO KEEP-FROM           *> a body still coming
                PERFORM KEEP-INPUT
            WHEN OTHER
                PERFORM SERVE-BUFFER
        END-EVALUATE
        IF DEAD = "Y"
            PERFORM CLOSE-CONNECTION
            EXIT PARAGRAPH
        END-IF
        *> OpenSSL may hold records it read ahead; the socket will not say so
        IF CN-KIND(CX) = "C" OR CN-STATE(CX) NOT = "R" OR CN-OUT-LEN(CX) > 0
            EXIT PERFORM
        END-IF
        CALL "SSL_has_pending" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
        IF RESULT = 0
            EXIT PERFORM
        END-IF
    END-PERFORM.

PEER-DONE.
    *> The peer sent its last byte. What it asked is still answered - a request
    *> whose handler answers later, output still waiting - and the connection then
    *> closes; otherwise it closes now. A second end is a reset: close.
    IF CN-CLOSING(CX) = "N" AND (CN-STATE(CX) = "P" OR CN-OUT-LEN(CX) > 0)
        MOVE "Y" TO CN-CLOSING(CX)
        IF CN-OUT-LEN(CX) = 0
            *> its end stays readable: no more reading
            MOVE SOCK TO NO-EVENT-FD
            CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
                BY REFERENCE NO-EVENT RETURNING CALL-RESULT
        END-IF
    ELSE
        PERFORM CLOSE-CONNECTION
    END-IF.

USE-INPUT.
    *> BUF: the connection's own buffer when it keeps the start of a request, else
    *> the worker's RBUF, empty
    MOVE "N" TO DEAD
    IF CN-IN-PTR(CX) = NULL
        SET BUF-PTR TO ADDRESS OF RBUF
        MOVE ZERO TO BLEN
        MOVE RBUF-SIZE TO BCAP
        MOVE "N" TO BUF-OWNED
        IF CN-NEED(CX) > BCAP
            MOVE CN-NEED(CX) TO NEW-CAP
            PERFORM GROW-INPUT
        END-IF
    ELSE
        SET BUF-PTR TO CN-IN-PTR(CX)
        MOVE CN-IN-LEN(CX) TO BLEN
        MOVE CN-IN-CAP(CX) TO BCAP
        MOVE "Y" TO BUF-OWNED
        IF BLEN >= BCAP OR CN-NEED(CX) > BCAP
            MOVE BCAP TO NEW-CAP
            ADD BCAP TO NEW-CAP
            IF CN-NEED(CX) > NEW-CAP
                MOVE CN-NEED(CX) TO NEW-CAP
            END-IF
            PERFORM GROW-INPUT
        END-IF
    END-IF
    SET ADDRESS OF BUF TO BUF-PTR.

GROW-INPUT.
    *> the connection's own buffer, NEW-CAP bytes: a request larger than the head
    *> and body a worker takes is refused
    MOVE CFG-MAX-BODY TO IO-LEN
    ADD MAX-HEAD TO IO-LEN
    IF NEW-CAP > IO-LEN
        IF BLEN >= IO-LEN OR CN-NEED(CX) > IO-LEN
            MOVE "Y" TO DEAD
            EXIT PARAGRAPH
        END-IF
        MOVE IO-LEN TO NEW-CAP
    END-IF
    MOVE NEW-CAP TO IO-LEN
    ADD SLACK TO IO-LEN
    IF BUF-OWNED = "Y"
        CALL "realloc" USING BY VALUE CN-IN-PTR(CX) BY VALUE IO-LEN RETURNING CALL-RESULT
    ELSE
        CALL "malloc" USING BY VALUE IO-LEN RETURNING CALL-RESULT
    END-IF
    IF CALL-RESULT = NULL
        MOVE "Y" TO DEAD
        EXIT PARAGRAPH
    END-IF
    SET CN-IN-PTR(CX) BUF-PTR TO CALL-RESULT
    MOVE NEW-CAP TO CN-IN-CAP(CX) BCAP
    MOVE BLEN TO CN-IN-LEN(CX)
    MOVE "Y" TO BUF-OWNED.

KEEP-INPUT.
    *> BUF(KEEP-FROM:) is the start of a request still coming, or requests waiting
    *> for a parked one: the connection keeps them in its own buffer
    MOVE BLEN TO KEEP-LEN
    SUBTRACT KEEP-FROM FROM KEEP-LEN
    ADD 1 TO KEEP-LEN
    IF KEEP-LEN <= 0
        PERFORM DROP-INPUT
        EXIT PARAGRAPH
    END-IF
    IF BUF-OWNED = "Y"
        IF KEEP-FROM > 1
            SET ADDRESS OF HOLD TO CN-IN-PTR(CX)
            CALL "memmove" USING BY REFERENCE HOLD BY REFERENCE BUF(KEEP-FROM:)
                BY VALUE KEEP-LEN RETURNING CALL-RESULT
        END-IF
        MOVE KEEP-LEN TO CN-IN-LEN(CX)
        EXIT PARAGRAPH
    END-IF
    MOVE SIZE-4096 TO NEW-CAP
    IF KEEP-LEN > NEW-CAP
        MOVE KEEP-LEN TO NEW-CAP
    END-IF
    IF CN-NEED(CX) > NEW-CAP
        MOVE CN-NEED(CX) TO NEW-CAP
    END-IF
    MOVE NEW-CAP TO IO-LEN
    ADD SLACK TO IO-LEN
    CALL "malloc" USING BY VALUE IO-LEN RETURNING CALL-RESULT
    IF CALL-RESULT = NULL
        MOVE "Y" TO DEAD
        EXIT PARAGRAPH
    END-IF
    SET CN-IN-PTR(CX) TO CALL-RESULT
    SET ADDRESS OF HOLD TO CN-IN-PTR(CX)
    CALL "memcpy" USING BY REFERENCE HOLD BY REFERENCE BUF(KEEP-FROM:)
        BY VALUE KEEP-LEN RETURNING CALL-RESULT
    MOVE KEEP-LEN TO CN-IN-LEN(CX)
    MOVE NEW-CAP TO CN-IN-CAP(CX).

DROP-INPUT.
    IF CN-IN-PTR(CX) NOT = NULL
        CALL "free" USING BY VALUE CN-IN-PTR(CX) RETURNING CALL-RESULT
        SET CN-IN-PTR(CX) TO NULL
    END-IF
    MOVE ZERO TO CN-IN-LEN(CX) CN-IN-CAP(CX).

IO-RECV.
    *> IO-LEN bytes at most into BUF(BLEN + 1:). IO-N: bytes read, 0 at the end,
    *> -1 when nothing is there yet, -2 when the connection failed
    IF CN-KIND(CX) = "C"
        CALL "syscall" USING BY VALUE SYS-RECVFROM BY VALUE SOCK BY REFERENCE BUF(BLEN + 1:)
            BY VALUE IO-LEN BY VALUE 0 BY VALUE 0 BY VALUE 0 RETURNING CALL-RESULT
        MOVE RESULT TO IO-N
        IF IO-N < 0
            IF SYS-ERRNO = E-AGAIN OR SYS-ERRNO = E-INTR
                MOVE MINUS-ONE TO IO-N
            ELSE
                MOVE MINUS-TWO TO IO-N
            END-IF
        END-IF
        EXIT PARAGRAPH
    END-IF
    PERFORM CLEAR-SSL-ERRORS
    CALL "SSL_read" USING BY VALUE CN-SSL(CX) BY REFERENCE BUF(BLEN + 1:) BY VALUE IO-LEN
        RETURNING CALL-RESULT
    MOVE RESULT TO IO-N
    IF IO-N > 0
        IF CN-KIND(CX) = "K"
            PERFORM ANSWER-KEY-UPDATE
        END-IF
        EXIT PARAGRAPH
    END-IF
    CALL "SSL_get_error" USING BY VALUE CN-SSL(CX) BY VALUE IO-N RETURNING CALL-RESULT
    EVALUATE RESULT
        WHEN SSL-WANT-READ
            MOVE MINUS-ONE TO IO-N
        WHEN SSL-WANT-WRITE
            MOVE MINUS-ONE TO IO-N
        WHEN SSL-ZERO-RETURN
            MOVE ZERO TO IO-N
        WHEN OTHER
            MOVE MINUS-TWO TO IO-N
    END-EVALUATE.

SERVE-BUFFER.
    *> answer every whole request in BUF, in order; keep the start of one that is
    *> not all here yet, and those behind one whose handler answers later
    MOVE BLEN TO BEND
    ADD 1 TO BEND
    MOVE LF-CHAR TO BUF(BEND:1)                 *> the scans' stop
    MOVE ONE TO P0
    MOVE ZERO TO OUT-LEN CN-NEED(CX)
    MOVE "N" TO CLOSE-AFTER DEAD BLOCKED PARKED
    PERFORM UNTIL P0 > BLEN
        IF OUT-LEN > OUT-FLUSH
            PERFORM FLUSH-OUT
            IF BLOCKED = "Y" OR DEAD = "Y"
                EXIT PERFORM
            END-IF
        END-IF
        PERFORM PARSE-REQUEST
        IF R-STATE = "I"
            MOVE R-NEED TO CN-NEED(CX)
            EXIT PERFORM
        END-IF
        IF R-STATUS > 0
            PERFORM ANSWER-REFUSAL
            MOVE "Y" TO CLOSE-AFTER
            EXIT PERFORM
        END-IF
        MOVE "N" TO CN-CONTINUED(CX)
        MOVE ZERO TO CN-SCAN-OFF(CX) CN-SCAN-TOTAL(CX)
        PERFORM DISPATCH
        ADD R-LEN TO P0
        IF PARKED = "Y"
            EXIT PERFORM
        END-IF
        IF R-CLOSE = "Y" OR NEC-CLOSE = "Y"
            MOVE "Y" TO CLOSE-AFTER
            EXIT PERFORM
        END-IF
    END-PERFORM
    IF DEAD = "Y"
        PERFORM CLOSE-CONNECTION
        EXIT PARAGRAPH
    END-IF
    IF CLOSE-AFTER = "N"
        MOVE P0 TO KEEP-FROM
        PERFORM KEEP-INPUT
    ELSE
        PERFORM DROP-INPUT
    END-IF
    IF OUT-LEN > 0
        PERFORM FLUSH-OUT
    END-IF
    EVALUATE TRUE
        WHEN DEAD = "Y"
            PERFORM CLOSE-CONNECTION
        WHEN CLOSE-AFTER = "Y" AND CN-OUT-LEN(CX) > 0
            MOVE "Y" TO CN-CLOSING(CX)          *> closed once the output is out
        WHEN CLOSE-AFTER = "Y"
            PERFORM CLOSE-GENTLY
    END-EVALUATE.

*> ── HTTP/1.1 ────────────────────────────────────────────────────────────────
*> A request is read in one pass, left to right. The parser asks first for what
*> a request usually holds, spelled as it is usually spelled - "GET ", "Host:",
*> "Content-Length:" - and takes anything else the long way: a header name in any
*> case, OWS where the RFC allows it, an LF without its CR.

PARSE-REQUEST.
    *> Is a whole request at BUF(P0:)? R-STATE I: not yet, with R-NEED its whole
    *> size when the head says it. C: yes, R-LEN bytes of it, R-STATUS 0 or the
    *> error to refuse it with.
    MOVE "I" TO R-STATE
    MOVE ZERO TO R-STATUS R-LEN R-NEED R-HOSTS NEC-HEADER-COUNT NEC-QUERY-AT NEC-QUERY-LEN
    MOVE MINUS-ONE TO R-BODY-LEN
    MOVE "N" TO R-CLOSE R-KEEP R-CHUNKED R-EXPECT NEC-ACCEPTS-GZIP
    *> empty lines before a request line are skipped
    PERFORM UNTIL P0 > BLEN OR (BUF(P0:1) NOT = X"0D" AND BUF(P0:1) NOT = X"0A")
        ADD 1 TO P0
    END-PERFORM
    IF P0 > BLEN
        EXIT PARAGRAPH
    END-IF
    MOVE P0 TO P
    *> the method
    EVALUATE TRUE
        WHEN BUF(P:4) = "GET "
            SET NEC-GET TO TRUE
            ADD 4 TO P
        WHEN BUF(P:5) = "POST "
            SET NEC-POST TO TRUE
            ADD 5 TO P
        WHEN BUF(P:4) = "PUT "
            SET NEC-PUT TO TRUE
            ADD 4 TO P
        WHEN BUF(P:5) = "HEAD "
            SET NEC-HEAD TO TRUE
            ADD 5 TO P
        WHEN BUF(P:7) = "DELETE "
            SET NEC-DELETE TO TRUE
            ADD 7 TO P
        WHEN BUF(P:6) = "PATCH "
            SET NEC-PATCH TO TRUE
            ADD 6 TO P
        WHEN BUF(P:8) = "OPTIONS "
            SET NEC-OPTIONS TO TRUE
            ADD 8 TO P
        WHEN OTHER
            *> another method, or one not all here yet
            PERFORM UNTIL BUF(P:1) = SPACE OR BUF(P:1) = X"0A"
                ADD 1 TO P
            END-PERFORM
            IF P > BLEN
                PERFORM CHECK-HEAD-SIZE
                EXIT PARAGRAPH
            END-IF
            IF BUF(P:1) = X"0A" OR P = P0
                PERFORM REFUSE-BAD-REQUEST
            ELSE
                MOVE ST-501 TO R-STATUS
                PERFORM REFUSE-REQUEST
            END-IF
            EXIT PARAGRAPH
    END-EVALUATE
    IF P > BLEN
        PERFORM CHECK-HEAD-SIZE                 *> the method came, nothing yet after it
        EXIT PARAGRAPH
    END-IF
    *> the target: the path, then the query
    IF BUF(P:1) NOT = "/"
        PERFORM READ-ODD-TARGET
        IF R-STATE = "C" OR P > BLEN
            EXIT PARAGRAPH
        END-IF
    END-IF
    MOVE P TO NEC-PATH-AT
    PERFORM UNTIL BUF(P:1) = SPACE OR BUF(P:1) = "?" OR BUF(P:1) = X"0A"
        ADD 1 TO P
    END-PERFORM
    MOVE P TO NEC-PATH-LEN
    SUBTRACT NEC-PATH-AT FROM NEC-PATH-LEN
    IF BUF(P:1) = "?"
        ADD 1 TO P
        MOVE P TO NEC-QUERY-AT
        PERFORM UNTIL BUF(P:1) = SPACE OR BUF(P:1) = X"0A"
            ADD 1 TO P
        END-PERFORM
        MOVE P TO NEC-QUERY-LEN
        SUBTRACT NEC-QUERY-AT FROM NEC-QUERY-LEN
    END-IF
    IF P > BLEN
        PERFORM CHECK-HEAD-SIZE
        EXIT PARAGRAPH
    END-IF
    IF BUF(P:1) = X"0A"
        PERFORM REFUSE-BAD-REQUEST
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO P
    *> the version, and the line's end
    EVALUATE TRUE
        WHEN BUF(P:10) = "HTTP/1.1" & X"0D0A"
            SET NEC-HTTP-11 TO TRUE
            ADD 10 TO P
        WHEN BUF(P:10) = "HTTP/1.0" & X"0D0A"
            SET NEC-HTTP-10 TO TRUE
            ADD 10 TO P
        WHEN OTHER
            PERFORM READ-VERSION
            IF R-STATE = "C" OR P > BEND
                EXIT PARAGRAPH
            END-IF
    END-EVALUATE
    IF P > BEND
        *> the LF of the CR LF was the scans' stop: the line is not all here
        PERFORM CHECK-HEAD-SIZE
        EXIT PARAGRAPH
    END-IF
    *> the header lines, to the empty one
    PERFORM FOREVER
        EVALUATE BUF(P:1)
            WHEN X"0D"
                IF BUF(P + 1:1) NOT = X"0A"
                    PERFORM REFUSE-BAD-REQUEST
                    EXIT PARAGRAPH
                END-IF
                ADD 2 TO P
                EXIT PERFORM
            WHEN X"0A"
                ADD 1 TO P
                EXIT PERFORM
            WHEN OTHER
                PERFORM READ-HEADER
                IF R-STATE = "C"
                    EXIT PARAGRAPH              *> refused
                END-IF
                IF P > BEND
                    PERFORM CHECK-HEAD-SIZE
                    EXIT PARAGRAPH
                END-IF
        END-EVALUATE
    END-PERFORM
    IF P > BEND
        PERFORM CHECK-HEAD-SIZE
        EXIT PARAGRAPH
    END-IF
    *> a head that came in parts is held to the same size
    MOVE P TO Q
    SUBTRACT P0 FROM Q
    IF Q > MAX-HEAD
        MOVE ST-431 TO R-STATUS
        PERFORM REFUSE-REQUEST
        EXIT PARAGRAPH
    END-IF
    *> what the head says about the request
    IF NEC-HTTP-11 AND R-HOSTS NOT = 1
        PERFORM REFUSE-BAD-REQUEST
        EXIT PARAGRAPH
    END-IF
    IF R-HOSTS > 1
        PERFORM REFUSE-BAD-REQUEST
        EXIT PARAGRAPH
    END-IF
    IF NEC-HTTP-10 AND R-KEEP = "N"
        MOVE "Y" TO R-CLOSE
    END-IF
    *> the body
    MOVE P TO BODY-AT
    SET NEC-BODY-PTR TO BUF-PTR
    SET NEC-BODY-PTR UP BY BODY-AT
    SET NEC-BODY-PTR DOWN BY 1
    IF R-CHUNKED = "Y"
        IF R-BODY-LEN >= 0
            PERFORM REFUSE-BAD-REQUEST          *> both framings: a smuggling attempt
            EXIT PARAGRAPH
        END-IF
        IF NEC-HTTP-10
            MOVE "Y" TO R-CLOSE                 *> RFC 9112 6.1: framing faulty, close after
        END-IF
        PERFORM READ-CHUNKED
        EXIT PARAGRAPH
    END-IF
    IF R-BODY-LEN < 0
        MOVE ZERO TO R-BODY-LEN
    END-IF
    MOVE R-BODY-LEN TO NEC-BODY-LEN
    MOVE P TO R-LEN
    ADD NEC-BODY-LEN TO R-LEN
    SUBTRACT P0 FROM R-LEN                      *> head and body
    MOVE BODY-AT TO Q
    ADD NEC-BODY-LEN TO Q                       *> one past the body's last byte
    IF Q > BEND
        MOVE R-LEN TO R-NEED                    *> the rest of the body is still coming
        PERFORM SEND-CONTINUE
        EXIT PARAGRAPH
    END-IF
    MOVE "C" TO R-STATE.

READ-ODD-TARGET.
    *> absolute-form, http://host/path: the path is what counts; OPTIONS *: so is
    *> "*" itself. Anything else is not a target. Judged once the target is all here.
    MOVE P TO Q
    PERFORM UNTIL BUF(Q:1) = SPACE OR BUF(Q:1) = X"0A"
        ADD 1 TO Q
    END-PERFORM
    IF Q > BLEN
        PERFORM CHECK-HEAD-SIZE
        MOVE Q TO P
        EXIT PARAGRAPH
    END-IF
    EVALUATE TRUE
        WHEN BUF(P:7) = "http://"
            ADD 7 TO P
        WHEN BUF(P:8) = "https://"
            ADD 8 TO P
        WHEN BUF(P:2) = "* " AND NEC-OPTIONS
            EXIT PARAGRAPH
        WHEN OTHER
            PERFORM REFUSE-BAD-REQUEST
            EXIT PARAGRAPH
    END-EVALUATE
    PERFORM UNTIL BUF(P:1) = "/" OR BUF(P:1) = SPACE OR BUF(P:1) = X"0A"
        ADD 1 TO P
    END-PERFORM
    IF P > BLEN
        PERFORM CHECK-HEAD-SIZE
        EXIT PARAGRAPH
    END-IF
    IF BUF(P:1) NOT = "/"
        PERFORM REFUSE-BAD-REQUEST
    END-IF.

READ-VERSION.
    *> the version the long way: exactly 8 bytes, then CR LF or LF
    MOVE P TO Q
    PERFORM UNTIL BUF(Q:1) = X"0A"
        ADD 1 TO Q
    END-PERFORM
    IF Q > BLEN
        PERFORM CHECK-HEAD-SIZE
        MOVE BEND TO P
        ADD 1 TO P
        EXIT PARAGRAPH
    END-IF
    MOVE Q TO VALUE-END
    IF VALUE-END > P
        IF BUF(VALUE-END - 1:1) = X"0D"
            SUBTRACT 1 FROM VALUE-END
        END-IF
    END-IF
    MOVE VALUE-END TO VALUE-LEN
    SUBTRACT P FROM VALUE-LEN
    EVALUATE TRUE
        WHEN VALUE-LEN NOT = 8
            PERFORM REFUSE-BAD-REQUEST
        WHEN BUF(P:8) = "HTTP/1.1"
            SET NEC-HTTP-11 TO TRUE
        WHEN BUF(P:8) = "HTTP/1.0"
            SET NEC-HTTP-10 TO TRUE
        WHEN BUF(P:5) = "HTTP/"
            MOVE ST-505 TO R-STATUS
            PERFORM REFUSE-REQUEST
        WHEN OTHER
            PERFORM REFUSE-BAD-REQUEST
    END-EVALUATE
    MOVE Q TO P
    ADD 1 TO P.

CHECK-HEAD-SIZE.
    *> the head has not all come: wait for more, unless it is too large already
    MOVE "I" TO R-STATE
    MOVE BLEN TO Q
    SUBTRACT P0 FROM Q
    IF Q >= MAX-HEAD
        MOVE ST-431 TO R-STATUS
        PERFORM REFUSE-REQUEST
    END-IF.

REFUSE-BAD-REQUEST.
    MOVE ST-400 TO R-STATUS
    PERFORM REFUSE-REQUEST.

REFUSE-REQUEST.
    MOVE "C" TO R-STATE
    MOVE ZERO TO R-LEN
    MOVE "Y" TO R-CLOSE.

READ-HEADER.
    *> name ":" OWS value OWS, recorded in NEC-HEADER. The ones the framework reads
    *> are known by their length, then their name in the usual spelling or any case.
    MOVE P TO NAME-AT
    *> a name is visible ASCII: a space, a control byte (the LF too), DEL or a byte
    *> past ASCII ends it, and anything but the colon then refuses the request
    PERFORM UNTIL BUF(P:1) = ":" OR BUF(P:1) <= SPACE OR BUF(P:1) > "~"
        ADD 1 TO P
    END-PERFORM
    IF P > BLEN
        MOVE BEND TO P                          *> not all here
        ADD 1 TO P
        EXIT PARAGRAPH
    END-IF
    MOVE P TO NAME-LEN
    SUBTRACT NAME-AT FROM NAME-LEN
    IF BUF(P:1) NOT = ":" OR NAME-LEN = 0
        PERFORM REFUSE-BAD-REQUEST              *> no colon, or a byte a name cannot hold
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO P
    PERFORM UNTIL BUF(P:1) NOT = SPACE AND BUF(P:1) NOT = X"09"
        ADD 1 TO P
    END-PERFORM
    MOVE P TO VALUE-AT
    *> the line's end: memchr finds its LF, or the scans' stop
    MOVE BEND TO IO-LEN
    SUBTRACT P FROM IO-LEN
    ADD 1 TO IO-LEN
    CALL "memchr" USING BY REFERENCE BUF(P:) BY VALUE 10 BY VALUE IO-LEN
        RETURNING CALL-RESULT
    MOVE RESULT TO P
    SUBTRACT BUF-PTR-LOW FROM P
    ADD 1 TO P
    IF P > BLEN
        ADD 1 TO P                              *> not all here
        EXIT PARAGRAPH
    END-IF
    MOVE P TO VALUE-END
    ADD 1 TO P
    *> the CR of the CR LF, then OWS, are not the value's; a CR anywhere else is
    *> refused: read as a line's end by one parser and not by another, it splits
    *> requests differently
    IF VALUE-END > VALUE-AT
        IF BUF(VALUE-END - 1:1) = X"0D"
            SUBTRACT 1 FROM VALUE-END
        END-IF
    END-IF
    PERFORM UNTIL VALUE-END <= VALUE-AT
        IF BUF(VALUE-END - 1:1) NOT = SPACE AND BUF(VALUE-END - 1:1) NOT = X"09"
            EXIT PERFORM
        END-IF
        SUBTRACT 1 FROM VALUE-END
    END-PERFORM
    MOVE VALUE-END TO VALUE-LEN
    SUBTRACT VALUE-AT FROM VALUE-LEN
    IF VALUE-LEN > 0
        CALL "memchr" USING BY REFERENCE BUF(VALUE-AT:) BY VALUE 13 BY VALUE VALUE-LEN
            RETURNING CALL-RESULT
        IF CALL-RESULT NOT = NULL
            PERFORM REFUSE-BAD-REQUEST
            EXIT PARAGRAPH
        END-IF
    END-IF
    IF NEC-HEADER-COUNT >= MAX-HEADERS
        MOVE ST-431 TO R-STATUS
        PERFORM REFUSE-REQUEST
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO NEC-HEADER-COUNT
    MOVE NAME-AT TO NEC-NAME-AT(NEC-HEADER-COUNT)
    MOVE NAME-LEN TO NEC-NAME-LEN(NEC-HEADER-COUNT)
    MOVE VALUE-AT TO NEC-VALUE-AT(NEC-HEADER-COUNT)
    MOVE VALUE-LEN TO NEC-VALUE-LEN(NEC-HEADER-COUNT)
    EVALUATE NAME-LEN
        WHEN 4
            IF BUF(NAME-AT:4) = "Host" OR BUF(NAME-AT:4) = "host"
                ADD 1 TO R-HOSTS
            ELSE
                PERFORM LOWER-NAME
                IF NAME-LC(1:4) = "host"
                    ADD 1 TO R-HOSTS
                END-IF
            END-IF
        WHEN 6
            PERFORM LOWER-NAME
            IF NAME-LC(1:6) = "expect"
                PERFORM LOWER-VALUE
                IF VALUE-LEN = 12 AND VALUE-LC(1:12) = "100-continue"
                    MOVE "Y" TO R-EXPECT
                END-IF
            END-IF
        WHEN 10
            IF BUF(NAME-AT:10) = "Connection" OR BUF(NAME-AT:10) = "connection"
                PERFORM TAKE-CONNECTION
            ELSE
                PERFORM LOWER-NAME
                IF NAME-LC(1:10) = "connection"
                    PERFORM TAKE-CONNECTION
                END-IF
            END-IF
        WHEN 14
            IF BUF(NAME-AT:14) = "Content-Length" OR BUF(NAME-AT:14) = "content-length"
                PERFORM TAKE-CONTENT-LENGTH
            ELSE
                PERFORM LOWER-NAME
                IF NAME-LC(1:14) = "content-length"
                    PERFORM TAKE-CONTENT-LENGTH
                END-IF
            END-IF
        WHEN 15
            PERFORM LOWER-NAME
            IF NAME-LC(1:15) = "accept-encoding"
                PERFORM TAKE-ACCEPT-ENCODING
            END-IF
        WHEN 17
            IF BUF(NAME-AT:17) = "Transfer-Encoding"
                PERFORM TAKE-TRANSFER-ENCODING
            ELSE
                PERFORM LOWER-NAME
                IF NAME-LC(1:17) = "transfer-encoding"
                    PERFORM TAKE-TRANSFER-ENCODING
                END-IF
            END-IF
    END-EVALUATE.

LOWER-NAME.
    *> the header's name in lower case, in NAME-LC
    MOVE SPACES TO NAME-LC
    PERFORM VARYING LC-I FROM ONE BY 1 UNTIL LC-I > NAME-LEN OR LC-I > 32
        MOVE BUF(NAME-AT + LC-I - 1:1) TO CH-X
        MOVE LOWER-TABLE(CH-N + 1:1) TO NAME-LC(LC-I:1)
    END-PERFORM.

LOWER-VALUE.
    *> the header's value in lower case, in VALUE-LC
    MOVE SPACES TO VALUE-LC
    PERFORM VARYING LC-I FROM ONE BY 1 UNTIL LC-I > VALUE-LEN OR LC-I > 256
        MOVE BUF(VALUE-AT + LC-I - 1:1) TO CH-X
        MOVE LOWER-TABLE(CH-N + 1:1) TO VALUE-LC(LC-I:1)
    END-PERFORM.

TAKE-CONTENT-LENGTH.
    *> digits; the same number when it comes twice
    PERFORM UNTIL VALUE-LEN <= 1 OR BUF(VALUE-AT:1) NOT = "0"
        ADD 1 TO VALUE-AT                       *> leading zeros
        SUBTRACT 1 FROM VALUE-LEN
    END-PERFORM
    IF VALUE-LEN = 1 AND BUF(VALUE-AT:1) >= "0" AND BUF(VALUE-AT:1) <= "9"
        MOVE BUF(VALUE-AT:1) TO CH-X            *> one digit, the usual
        MOVE ZERO TO NUM32
        ADD CH-N TO NUM32
        SUBTRACT 48 FROM NUM32
    ELSE
        IF VALUE-LEN < 1
            PERFORM REFUSE-BAD-REQUEST
            EXIT PARAGRAPH
        END-IF
        IF VALUE-LEN > 9
            MOVE ST-413 TO R-STATUS                *> a billion bytes or more
            PERFORM REFUSE-REQUEST
            EXIT PARAGRAPH
        END-IF
        MOVE ZERO TO NUM32
        PERFORM VARYING Q FROM VALUE-AT BY 1 UNTIL Q >= VALUE-END
            IF BUF(Q:1) < "0" OR BUF(Q:1) > "9"
                PERFORM REFUSE-BAD-REQUEST
                EXIT PARAGRAPH
            END-IF
            MOVE NUM32 TO NUM32-COPY
            ADD NUM32 TO NUM32
            ADD NUM32 TO NUM32
            ADD NUM32-COPY TO NUM32
            ADD NUM32 TO NUM32
            MOVE BUF(Q:1) TO CH-X
            ADD CH-N TO NUM32
            SUBTRACT 48 FROM NUM32
        END-PERFORM
    END-IF
    IF R-BODY-LEN >= 0 AND R-BODY-LEN NOT = NUM32
        PERFORM REFUSE-BAD-REQUEST
        EXIT PARAGRAPH
    END-IF
    IF NUM32 > CFG-MAX-BODY
        MOVE ST-413 TO R-STATUS
        PERFORM REFUSE-REQUEST
        EXIT PARAGRAPH
    END-IF
    MOVE NUM32 TO R-BODY-LEN.

READ-DIGITS.
    *> the decimal digits at BUF(Q:), up to VALUE-END: NUM, NUM-OK; Q is left past
    *> them. Nine are summed in 32 bits, where ADD is plain C; ten times a number is
    *> taken as: double it, double that, add the number, double the sum. More than
    *> nine digits take the long way.
    MOVE ZERO TO NUM32 DIGITS-SEEN
    MOVE "N" TO NUM-OK
    PERFORM UNTIL Q >= VALUE-END OR BUF(Q:1) < "0" OR BUF(Q:1) > "9" OR DIGITS-SEEN = 9
        MOVE NUM32 TO NUM32-COPY
        ADD NUM32 TO NUM32
        ADD NUM32 TO NUM32
        ADD NUM32-COPY TO NUM32
        ADD NUM32 TO NUM32
        MOVE BUF(Q:1) TO CH-X
        ADD CH-N TO NUM32
        SUBTRACT 48 FROM NUM32
        ADD 1 TO Q DIGITS-SEEN
    END-PERFORM
    MOVE ZERO TO NUM
    ADD NUM32 TO NUM
    PERFORM UNTIL Q >= VALUE-END OR BUF(Q:1) < "0" OR BUF(Q:1) > "9" OR DIGITS-SEEN > 18
        MULTIPLY 10 BY NUM
        MOVE BUF(Q:1) TO CH-X
        ADD CH-N TO NUM
        SUBTRACT 48 FROM NUM
        ADD 1 TO Q DIGITS-SEEN
    END-PERFORM
    IF DIGITS-SEEN > 0 AND DIGITS-SEEN <= 18
        MOVE "Y" TO NUM-OK
    END-IF.

TAKE-CONNECTION.
    *> close, keep-alive: tokens in a list, in any case
    MOVE VALUE-AT TO LC-I
    PERFORM UNTIL LC-I >= VALUE-END
        PERFORM NEXT-TOKEN
        IF TOK-LEN = 5 AND TOK-LC(1:5) = "close"
            MOVE "Y" TO R-CLOSE
        END-IF
        IF TOK-LEN = 10 AND TOK-LC(1:10) = "keep-alive"
            MOVE "Y" TO R-KEEP
        END-IF
        PERFORM SKIP-TO-COMMA
    END-PERFORM.

TAKE-TRANSFER-ENCODING.
    *> chunked is the coding a server must know; any other is not implemented here
    IF VALUE-LEN = 7 AND BUF(VALUE-AT:7) = "chunked"
        MOVE "Y" TO R-CHUNKED
        EXIT PARAGRAPH
    END-IF
    PERFORM LOWER-VALUE
    IF VALUE-LEN = 7 AND VALUE-LC(1:7) = "chunked"
        MOVE "Y" TO R-CHUNKED
    ELSE
        MOVE ST-501 TO R-STATUS
        PERFORM REFUSE-REQUEST
    END-IF.

TAKE-ACCEPT-ENCODING.
    *> gzip, as a coding in the list, in any case, unless its q is 0
    IF VALUE-LEN >= 4 AND BUF(VALUE-AT:4) = "gzip"
        IF VALUE-LEN = 4 OR BUF(VALUE-AT + 4:1) = ","
            MOVE "Y" TO NEC-ACCEPTS-GZIP          *> the usual: "gzip, ...", "gzip"
            EXIT PARAGRAPH
        END-IF
    END-IF
    MOVE VALUE-AT TO LC-I
    PERFORM UNTIL LC-I >= VALUE-END
        PERFORM NEXT-TOKEN
        IF TOK-LEN = 4 AND TOK-LC(1:4) = "gzip"
            *> ;q=0, 0., 0.0, 0.00, 0.000 refuse it; any other weight takes it
            MOVE "Y" TO NEC-ACCEPTS-GZIP
            PERFORM UNTIL LC-I >= VALUE-END OR BUF(LC-I:1) = ","
                IF BUF(LC-I:2) = "q=" OR BUF(LC-I:2) = "Q="
                    ADD 2 TO LC-I
                    IF BUF(LC-I:1) = "0"
                        ADD 1 TO LC-I
                        IF BUF(LC-I:1) = "."
                            ADD 1 TO LC-I
                        END-IF
                        PERFORM UNTIL LC-I >= VALUE-END OR BUF(LC-I:1) NOT = "0"
                            ADD 1 TO LC-I
                        END-PERFORM
                        IF LC-I >= VALUE-END OR BUF(LC-I:1) = "," OR BUF(LC-I:1) = SPACE
                           OR BUF(LC-I:1) = ";" OR BUF(LC-I:1) = X"09"
                            MOVE "N" TO NEC-ACCEPTS-GZIP
                        END-IF
                    END-IF
                    EXIT PERFORM
                END-IF
                ADD 1 TO LC-I
            END-PERFORM
            EXIT PARAGRAPH
        END-IF
        PERFORM SKIP-TO-COMMA
    END-PERFORM.

NEXT-TOKEN.
    *> the token at BUF(LC-I:), before VALUE-END, OWS and commas before it skipped:
    *> TOK-AT, TOK-LEN, and its first 16 bytes lower-cased in TOK-LC; LC-I is left
    *> just past it
    PERFORM UNTIL LC-I >= VALUE-END
                  OR (BUF(LC-I:1) NOT = SPACE AND BUF(LC-I:1) NOT = X"09"
                      AND BUF(LC-I:1) NOT = ",")
        ADD 1 TO LC-I
    END-PERFORM
    MOVE LC-I TO TOK-AT
    PERFORM UNTIL LC-I >= VALUE-END OR BUF(LC-I:1) = "," OR BUF(LC-I:1) = ";"
                  OR BUF(LC-I:1) = SPACE OR BUF(LC-I:1) = X"09"
        ADD 1 TO LC-I
    END-PERFORM
    MOVE LC-I TO TOK-LEN
    SUBTRACT TOK-AT FROM TOK-LEN
    MOVE SPACES TO TOK-LC
    PERFORM VARYING TOK-I FROM ONE BY 1 UNTIL TOK-I > TOK-LEN OR TOK-I > 16
        MOVE BUF(TOK-AT + TOK-I - 1:1) TO CH-X
        MOVE LOWER-TABLE(CH-N + 1:1) TO TOK-LC(TOK-I:1)
    END-PERFORM.

SKIP-TO-COMMA.
    PERFORM UNTIL LC-I >= VALUE-END OR BUF(LC-I:1) = ","
        ADD 1 TO LC-I
    END-PERFORM.

READ-CHUNKED.
    *> Chunks: a size in hex, extensions, CR LF, the data, CR LF; the last one is
    *> 0, then trailers to an empty line. First the framing is walked to see that it
    *> is all here - from where the walk got to on the last read, so a body that
    *> comes in many reads is walked once - then the data is moved together, in
    *> place, to make the body.
    MOVE P TO Q
    MOVE ZERO TO BODY-TOTAL
    IF CN-SCAN-OFF(CX) > 0
        MOVE P0 TO Q
        ADD CN-SCAN-OFF(CX) TO Q
        MOVE CN-SCAN-TOTAL(CX) TO BODY-TOTAL
    END-IF
    PERFORM FOREVER
        MOVE Q TO CHUNK-AT
        PERFORM READ-CHUNK-SIZE
        IF R-STATE = "C" OR Q > BLEN
            EXIT PERFORM
        END-IF
        IF CHUNK-SIZE = 0
            PERFORM READ-TRAILERS
            EXIT PERFORM
        END-IF
        MOVE BODY-TOTAL TO NUM32
        ADD CHUNK-SIZE TO NUM32
        IF NUM32 > CFG-MAX-BODY
            MOVE ST-413 TO R-STATUS
            PERFORM REFUSE-REQUEST
            EXIT PARAGRAPH
        END-IF
        ADD CHUNK-SIZE TO Q
        IF Q >= BLEN
            MOVE BEND TO Q
            ADD 1 TO Q
            EXIT PERFORM
        END-IF
        IF BUF(Q:2) NOT = X"0D0A"
            PERFORM REFUSE-BAD-REQUEST
            EXIT PARAGRAPH
        END-IF
        ADD 2 TO Q
        MOVE NUM32 TO BODY-TOTAL
    END-PERFORM
    IF R-STATUS > 0
        EXIT PARAGRAPH
    END-IF
    IF R-STATE NOT = "C"
        *> not all here: the next read walks on from the chunk this one stopped in
        MOVE "I" TO R-STATE
        MOVE CHUNK-AT TO CN-SCAN-OFF(CX)
        SUBTRACT P0 FROM CN-SCAN-OFF(CX)
        MOVE BODY-TOTAL TO CN-SCAN-TOTAL(CX)
        PERFORM SEND-CONTINUE
        EXIT PARAGRAPH
    END-IF
    MOVE Q TO FRAME-END
    *> all here: the data moved together, from BODY-AT on
    MOVE P TO Q
    MOVE BODY-AT TO COPY-TO
    PERFORM FOREVER
        PERFORM READ-CHUNK-SIZE
        IF CHUNK-SIZE = 0
            EXIT PERFORM
        END-IF
        MOVE CHUNK-SIZE TO IO-LEN
        IF COPY-TO NOT = Q
            SET SRC-PTR TO BUF-PTR
            SET SRC-PTR UP BY Q
            SET SRC-PTR DOWN BY 1
            CALL "memmove" USING BY REFERENCE BUF(COPY-TO:) BY VALUE SRC-PTR
                BY VALUE IO-LEN RETURNING CALL-RESULT
        END-IF
        ADD IO-LEN TO COPY-TO Q
        ADD 2 TO Q
    END-PERFORM
    MOVE COPY-TO TO NEC-BODY-LEN
    SUBTRACT BODY-AT FROM NEC-BODY-LEN
    MOVE FRAME-END TO R-LEN
    SUBTRACT P0 FROM R-LEN.

READ-TRAILERS.
    *> trailer lines, to the empty one: R-STATE C when it is here, Q left past it.
    *> They are not kept, but they are held to the head's size.
    PERFORM UNTIL Q > BLEN
        IF BUF(Q:1) = X"0A"
            ADD 1 TO Q
            MOVE "C" TO R-STATE
            EXIT PERFORM
        END-IF
        IF BUF(Q:2) = X"0D0A"
            ADD 2 TO Q
            MOVE "C" TO R-STATE
            EXIT PERFORM
        END-IF
        MOVE BEND TO IO-LEN
        SUBTRACT Q FROM IO-LEN
        ADD 1 TO IO-LEN
        CALL "memchr" USING BY REFERENCE BUF(Q:) BY VALUE 10 BY VALUE IO-LEN
            RETURNING CALL-RESULT
        MOVE RESULT TO Q
        SUBTRACT BUF-PTR-LOW FROM Q
        ADD 2 TO Q
        MOVE Q TO NUM32
        SUBTRACT CHUNK-AT FROM NUM32
        IF NUM32 > MAX-HEAD
            MOVE ST-431 TO R-STATUS
            PERFORM REFUSE-REQUEST
            EXIT PERFORM
        END-IF
    END-PERFORM
    IF R-STATE = "C" AND Q > BEND
        MOVE "I" TO R-STATE                     *> the LF was the scans' stop
    END-IF.

READ-CHUNK-SIZE.
    *> A chunk's size line at BUF(Q:): CHUNK-SIZE, Q left past its LF (past the
    *> scans' stop when not all here). The size is hex, leading zeros aside 7 digits
    *> at most; extensions after it hold no control byte but HTAB and stay under
    *> 4 KiB; the line ends in CR LF, or a bare LF as the head's lines may. Anything
    *> else refuses the request.
    MOVE ZERO TO CHUNK-SIZE DIGITS-SEEN SIGNIFICANT
    PERFORM FOREVER
        MOVE BUF(Q:1) TO CH-X
        MOVE HEX-OF(CH-N + 1) TO HEX-VAL
        IF HEX-VAL > 15
            EXIT PERFORM
        END-IF
        ADD 1 TO DIGITS-SEEN
        IF CHUNK-SIZE > 0 OR HEX-VAL > 0
            ADD 1 TO SIGNIFICANT
            IF SIGNIFICANT > 7
                MOVE ST-413 TO R-STATUS         *> 256 MiB or more in one chunk
                PERFORM REFUSE-REQUEST
                EXIT PARAGRAPH
            END-IF
        END-IF
        ADD CHUNK-SIZE TO CHUNK-SIZE
        ADD CHUNK-SIZE TO CHUNK-SIZE
        ADD CHUNK-SIZE TO CHUNK-SIZE
        ADD CHUNK-SIZE TO CHUNK-SIZE
        ADD HEX-VAL TO CHUNK-SIZE
        ADD 1 TO Q
    END-PERFORM
    IF Q > BLEN
        EXIT PARAGRAPH
    END-IF
    IF DIGITS-SEEN = 0
        PERFORM REFUSE-BAD-REQUEST
        EXIT PARAGRAPH
    END-IF
    IF BUF(Q:1) NOT = X"0D" AND BUF(Q:1) NOT = X"0A" AND BUF(Q:1) NOT = ";"
       AND BUF(Q:1) NOT = SPACE AND BUF(Q:1) NOT = X"09"
        PERFORM REFUSE-BAD-REQUEST
        EXIT PARAGRAPH
    END-IF
    MOVE ZERO TO EXT-LEN
    PERFORM UNTIL BUF(Q:1) = X"0D" OR BUF(Q:1) = X"0A"
        IF (BUF(Q:1) < SPACE AND BUF(Q:1) NOT = X"09") OR BUF(Q:1) = X"7F"
            PERFORM REFUSE-BAD-REQUEST
            EXIT PARAGRAPH
        END-IF
        ADD 1 TO Q EXT-LEN
        IF EXT-LEN > 4096
            PERFORM REFUSE-BAD-REQUEST
            EXIT PARAGRAPH
        END-IF
    END-PERFORM
    IF BUF(Q:1) = X"0D"
        IF Q >= BLEN
            MOVE BEND TO Q                      *> the CR came, its LF not yet
            ADD 1 TO Q
            EXIT PARAGRAPH
        END-IF
        IF BUF(Q + 1:1) NOT = X"0A"
            PERFORM REFUSE-BAD-REQUEST          *> a CR that ends no line
            EXIT PARAGRAPH
        END-IF
        ADD 1 TO Q
    END-IF
    ADD 1 TO Q.

SEND-CONTINUE.
    *> Expect: 100-continue, with the body still to come: say to send it, once
    IF R-EXPECT = "Y" AND NEC-HTTP-11 AND CN-CONTINUED(CX) = "N"
        MOVE "Y" TO CN-CONTINUED(CX)
        MOVE OUT-LEN TO OUT-NEED
        ADD 25 TO OUT-NEED
        PERFORM ENSURE-OUT
        IF DEAD = "Y"
            EXIT PARAGRAPH
        END-IF
        MOVE CONTINUE-LINE TO OUTB(OUT-LEN + 1:25)
        ADD 25 TO OUT-LEN
    END-IF.

*> ── Routing ─────────────────────────────────────────────────────────────────

DISPATCH.
    *> the request to its route's handler, and the handler's response to OUT
    SET NEC-REQ-PTR TO BUF-PTR
    PERFORM RESET-RESPONSE
    MOVE ZERO TO NEC-ARG-COUNT
    IF MW-COUNT > 0
        PERFORM VARYING MW-I FROM ONE BY 1 UNTIL MW-I > MW-COUNT
            SET CUR-HANDLER TO MW-HANDLER(MW-I)
            CALL CUR-HANDLER USING NEC-CTX
            IF NEC-ANSWERED
                PERFORM FINISH-RESPONSE
                EXIT PARAGRAPH
            END-IF
        END-PERFORM
    END-IF
    PERFORM FIND-ROUTE
    IF RX-FOUND = 0
        IF PATH-SEEN = "Y"
            MOVE STATUS-405 TO NEC-STATUS
        ELSE
            MOVE STATUS-404 TO NEC-STATUS
        END-IF
        PERFORM FINISH-RESPONSE
        EXIT PARAGRAPH
    END-IF
    PERFORM BIND-ARGS
    SET CUR-HANDLER TO RT-HANDLER(RX-FOUND)
    CALL CUR-HANDLER USING NEC-CTX
    IF NEC-SLEEP-MS >= 0
        PERFORM PARK
        EXIT PARAGRAPH
    END-IF
    PERFORM RUN-AFTER
    PERFORM FINISH-RESPONSE.

RUN-AFTER.
    *> the middlewares after the handler, in the order they were added: each may
    *> change the response before it is written
    PERFORM VARYING MW-I FROM ONE BY 1 UNTIL MW-I > AFTER-COUNT
        SET CUR-HANDLER TO AFTER-HANDLER(MW-I)
        CALL CUR-HANDLER USING NEC-CTX
    END-PERFORM.

RESET-RESPONSE.
    MOVE STATUS-200 TO NEC-STATUS
    MOVE ZERO TO NS-LEN OF NEC-OUT NEC-HEADERS-LEN NEC-STATE
    MOVE SPACE TO NEC-TYPE
    MOVE "N" TO NEC-CLOSE NEC-ANSWER
    MOVE "F" TO NEC-PHASE
    MOVE MINUS-ONE-64 TO NEC-SLEEP-MS.

FIND-ROUTE.
    *> the first route with the request's method and path; HEAD takes a GET route.
    *> Failing that, whether any route has the path (405) or none does (404).
    MOVE ZERO TO RX-FOUND
    MOVE "N" TO PATH-SEEN
    PERFORM VARYING RX FROM ONE BY 1 UNTIL RX > ROUTE-COUNT
        IF RT-METHOD(RX) = NEC-METHOD OR RT-METHOD(RX) = "*"
           OR (NEC-HEAD AND RT-METHOD(RX) = "G")
            PERFORM MATCH-PATH
            IF MATCHED = "Y"
                MOVE RX TO RX-FOUND
                EXIT PARAGRAPH
            END-IF
        END-IF
    END-PERFORM
    PERFORM VARYING RX FROM ONE BY 1 UNTIL RX > ROUTE-COUNT
        PERFORM MATCH-PATH
        IF MATCHED = "Y"
            MOVE "Y" TO PATH-SEEN
            EXIT PARAGRAPH
        END-IF
    END-PERFORM.

MATCH-PATH.
    *> does route RX's path match the request's? Its {params} go to CAP-AT, CAP-LEN.
    MOVE "N" TO MATCHED
    MOVE NEC-PATH-AT TO Q
    MOVE NEC-PATH-AT TO VALUE-END
    ADD NEC-PATH-LEN TO VALUE-END               *> one past the path
    MOVE ZERO TO CAP-COUNT
    PERFORM VARYING PIECE-I FROM ONE BY 1 UNTIL PIECE-I > RT-PIECE-COUNT(RX)
        IF RT-PIECE-KIND(RX, PIECE-I) = "L"
            MOVE RT-PIECE-LEN(RX, PIECE-I) TO IO-LEN
            MOVE Q TO NAME-AT
            ADD IO-LEN TO NAME-AT
            IF NAME-AT > VALUE-END
                EXIT PARAGRAPH
            END-IF
            MOVE RT-PIECE-AT(RX, PIECE-I) TO PAT-J
            PERFORM UNTIL Q >= NAME-AT
                IF BUF(Q:1) NOT = RT-PATH(RX)(PAT-J:1)
                    EXIT PARAGRAPH
                END-IF
                ADD 1 TO Q PAT-J
            END-PERFORM
        ELSE
            MOVE Q TO NAME-AT
            PERFORM UNTIL Q >= VALUE-END OR BUF(Q:1) = "/"
                ADD 1 TO Q
            END-PERFORM
            IF Q = NAME-AT
                EXIT PARAGRAPH                  *> a parameter takes a byte at least
            END-IF
            ADD 1 TO CAP-COUNT
            MOVE NAME-AT TO CAP-AT(CAP-COUNT)
            MOVE Q TO CAP-LEN(CAP-COUNT)
            SUBTRACT NAME-AT FROM CAP-LEN(CAP-COUNT)
        END-IF
    END-PERFORM
    IF Q = VALUE-END
        MOVE "Y" TO MATCHED
    END-IF.

BIND-ARGS.
    *> the route's {params}, then its ?names: the query read once, each pair
    *> bound to the ?name it has, the first one only
    MOVE RT-PARAM-COUNT(RX-FOUND) TO NEC-ARG-COUNT
    ADD RT-QCOUNT(RX-FOUND) TO NEC-ARG-COUNT
    PERFORM VARYING ARG-I FROM ONE BY 1 UNTIL ARG-I > CAP-COUNT
        MOVE CAP-AT(ARG-I) TO NEC-ARG-AT(ARG-I)
        MOVE CAP-LEN(ARG-I) TO NEC-ARG-LEN(ARG-I)
        PERFORM READ-ARG
    END-PERFORM
    IF RT-QCOUNT(RX-FOUND) = 0
        EXIT PARAGRAPH
    END-IF
    PERFORM UNTIL ARG-I > NEC-ARG-COUNT
        MOVE ZERO TO NEC-ARG-AT(ARG-I) NEC-ARG-LEN(ARG-I) NEC-ARG-NUM(ARG-I)
        MOVE SPACE TO NEC-ARG-KIND(ARG-I)
        ADD 1 TO ARG-I
    END-PERFORM
    IF NEC-QUERY-AT = 0
        EXIT PARAGRAPH
    END-IF
    MOVE NEC-QUERY-AT TO QS
    MOVE NEC-QUERY-AT TO QUERY-END
    ADD NEC-QUERY-LEN TO QUERY-END
    PERFORM UNTIL QS >= QUERY-END
        MOVE QS TO NAME-AT
        PERFORM UNTIL QS >= QUERY-END OR BUF(QS:1) = "=" OR BUF(QS:1) = "&"
            ADD 1 TO QS
        END-PERFORM
        MOVE QS TO NAME-LEN
        SUBTRACT NAME-AT FROM NAME-LEN
        IF QS < QUERY-END AND BUF(QS:1) = "="
            ADD 1 TO QS
        END-IF
        MOVE QS TO VALUE-AT
        PERFORM UNTIL QS >= QUERY-END OR BUF(QS:1) = "&"
            ADD 1 TO QS
        END-PERFORM
        PERFORM VARYING QN-I FROM ONE BY 1 UNTIL QN-I > RT-QCOUNT(RX-FOUND)
            IF RT-QNAME-LEN(RX-FOUND, QN-I) = NAME-LEN
               AND BUF(NAME-AT:1) = RT-QNAME(RX-FOUND, QN-I)(1:1)
                IF NAME-LEN = 1
                   OR BUF(NAME-AT:NAME-LEN) = RT-QNAME(RX-FOUND, QN-I)(1:NAME-LEN)
                    MOVE CAP-COUNT TO ARG-I
                    ADD QN-I TO ARG-I
                    IF NEC-ARG-KIND(ARG-I) = SPACE
                        MOVE VALUE-AT TO NEC-ARG-AT(ARG-I)
                        MOVE QS TO NEC-ARG-LEN(ARG-I)
                        SUBTRACT VALUE-AT FROM NEC-ARG-LEN(ARG-I)
                        PERFORM READ-ARG
                    END-IF
                    EXIT PERFORM
                END-IF
            END-IF
        END-PERFORM
        ADD 1 TO QS
    END-PERFORM.

READ-ARG.
    *> NEC-ARG(ARG-I): a whole number, maybe negative, or text
    MOVE ZERO TO NEC-ARG-NUM(ARG-I)
    MOVE "X" TO NEC-ARG-KIND(ARG-I)
    MOVE NEC-ARG-AT(ARG-I) TO Q
    MOVE Q TO VALUE-END
    ADD NEC-ARG-LEN(ARG-I) TO VALUE-END
    MOVE "N" TO NUM-NEG
    IF Q < VALUE-END AND BUF(Q:1) = "-"
        MOVE "Y" TO NUM-NEG
        ADD 1 TO Q
    END-IF
    PERFORM READ-DIGITS
    IF NUM-OK = "N" OR Q NOT = VALUE-END
        EXIT PARAGRAPH
    END-IF
    IF DIGITS-SEEN <= 9
        *> 32 bits: NEC-ARG-INT, the low half, holds it too
        IF NUM-NEG = "Y"
            MOVE ZERO TO NUM32-COPY
            SUBTRACT NUM32 FROM NUM32-COPY
            MOVE NUM32-COPY TO NUM32
        END-IF
        MOVE ZERO TO NEC-ARG-NUM(ARG-I)
        ADD NUM32 TO NEC-ARG-NUM(ARG-I)
        MOVE "9" TO NEC-ARG-KIND(ARG-I)
    ELSE
        IF NUM-NEG = "Y"
            SUBTRACT NUM FROM ZERO GIVING NUM
        END-IF
        MOVE NUM TO NEC-ARG-NUM(ARG-I)
        MOVE "L" TO NEC-ARG-KIND(ARG-I)
    END-IF.

*> ── Responses ───────────────────────────────────────────────────────────────

FINISH-RESPONSE.
    *> the head and body of NEC-CTX's response, after OUTB(OUT-LEN)
    SET BODY-PTR TO NS-PTR OF NEC-OUT
    MOVE NS-LEN OF NEC-OUT TO BODY-LEN
    MOVE "N" TO NO-BODY HEAD-ONLY Z-USED COMPRESSIBLE
    IF NEC-HEAD
        MOVE "Y" TO HEAD-ONLY
    END-IF
    IF NEC-STATUS < 200 OR NEC-STATUS = 204 OR NEC-STATUS = 304
        MOVE "Y" TO NO-BODY
        MOVE ZERO TO BODY-LEN
    END-IF
    IF CFG-GZIP-LEVEL > 0 AND (NEC-TYPE-TEXT OR NEC-TYPE-JSON OR NEC-TYPE-HTML)
        MOVE "Y" TO COMPRESSIBLE
        IF NEC-ACCEPTS-GZIP = "Y" AND BODY-LEN >= GZIP-MIN
            PERFORM GZIP-BODY
        END-IF
    END-IF
    MOVE OUT-LEN TO OUT-NEED
    ADD 400 TO OUT-NEED
    ADD NEC-HEADERS-LEN TO OUT-NEED
    ADD BODY-LEN TO OUT-NEED
    PERFORM ENSURE-OUT
    IF DEAD = "Y"
        EXIT PARAGRAPH
    END-IF
    MOVE OUT-LEN TO W
    ADD 1 TO W
    *> the status line
    IF NEC-STATUS = 200
        MOVE SL-200 TO OUTB(W:17)
        ADD 17 TO W
    ELSE
        PERFORM WRITE-STATUS-LINE
    END-IF
    MOVE SERVER-DATE TO OUTB(W:37)
    ADD 37 TO W
    EVALUATE TRUE
        WHEN NEC-TYPE-TEXT
            MOVE CT-TEXT TO OUTB(W:26)
            ADD 26 TO W
        WHEN NEC-TYPE-JSON
            MOVE CT-JSON TO OUTB(W:32)
            ADD 32 TO W
        WHEN NEC-TYPE-HTML
            MOVE CT-HTML TO OUTB(W:40)
            ADD 40 TO W
        WHEN NEC-TYPE-OCTETS
            MOVE CT-OCTETS TO OUTB(W:40)
            ADD 40 TO W
        WHEN NEC-TYPE-OWN
            PERFORM WRITE-OWN-TYPE
    END-EVALUATE
    IF NO-BODY = "N"
        MOVE CL-NAME TO OUTB(W:16)
        ADD 16 TO W
        MOVE BODY-LEN TO NUM32
        PERFORM WRITE-NUMBER
        MOVE CRLF TO OUTB(W:2)
        ADD 2 TO W
    END-IF
    IF Z-USED = "Y"
        MOVE GZIP-LINES TO OUTB(W:47)
        ADD 47 TO W
    ELSE
        IF COMPRESSIBLE = "Y"
            MOVE VARY-LINE TO OUTB(W:23)
            ADD 23 TO W
        END-IF
    END-IF
    EVALUATE TRUE
        WHEN R-CLOSE = "Y" OR NEC-CLOSE = "Y"
            MOVE CLOSE-LINE TO OUTB(W:19)
            ADD 19 TO W
        WHEN NEC-HTTP-10
            MOVE KEEP-LINE TO OUTB(W:24)
            ADD 24 TO W
    END-EVALUATE
    IF NEC-HEADERS-LEN > 0
        MOVE NEC-HEADERS(1:NEC-HEADERS-LEN) TO OUTB(W:NEC-HEADERS-LEN)
        ADD NEC-HEADERS-LEN TO W
    END-IF
    MOVE CRLF TO OUTB(W:2)
    ADD 2 TO W
    IF BODY-LEN > 0 AND HEAD-ONLY = "N"
        SET ADDRESS OF HOLD TO BODY-PTR
        CALL "memcpy" USING BY REFERENCE OUTB(W:) BY REFERENCE HOLD BY VALUE BODY-LEN
            RETURNING CALL-RESULT
        ADD BODY-LEN TO W
    END-IF
    MOVE W TO OUT-LEN
    SUBTRACT 1 FROM OUT-LEN.

WRITE-STATUS-LINE.
    EVALUATE NEC-STATUS
        WHEN 100 MOVE "100 Continue" TO STATUS-LINE
        WHEN 101 MOVE "101 Switching Protocols" TO STATUS-LINE
        WHEN 201 MOVE "201 Created" TO STATUS-LINE
        WHEN 202 MOVE "202 Accepted" TO STATUS-LINE
        WHEN 204 MOVE "204 No Content" TO STATUS-LINE
        WHEN 206 MOVE "206 Partial Content" TO STATUS-LINE
        WHEN 301 MOVE "301 Moved Permanently" TO STATUS-LINE
        WHEN 302 MOVE "302 Found" TO STATUS-LINE
        WHEN 303 MOVE "303 See Other" TO STATUS-LINE
        WHEN 304 MOVE "304 Not Modified" TO STATUS-LINE
        WHEN 307 MOVE "307 Temporary Redirect" TO STATUS-LINE
        WHEN 308 MOVE "308 Permanent Redirect" TO STATUS-LINE
        WHEN 400 MOVE "400 Bad Request" TO STATUS-LINE
        WHEN 401 MOVE "401 Unauthorized" TO STATUS-LINE
        WHEN 403 MOVE "403 Forbidden" TO STATUS-LINE
        WHEN 404 MOVE "404 Not Found" TO STATUS-LINE
        WHEN 405 MOVE "405 Method Not Allowed" TO STATUS-LINE
        WHEN 406 MOVE "406 Not Acceptable" TO STATUS-LINE
        WHEN 408 MOVE "408 Request Timeout" TO STATUS-LINE
        WHEN 409 MOVE "409 Conflict" TO STATUS-LINE
        WHEN 410 MOVE "410 Gone" TO STATUS-LINE
        WHEN 411 MOVE "411 Length Required" TO STATUS-LINE
        WHEN 412 MOVE "412 Precondition Failed" TO STATUS-LINE
        WHEN 413 MOVE "413 Content Too Large" TO STATUS-LINE
        WHEN 414 MOVE "414 URI Too Long" TO STATUS-LINE
        WHEN 415 MOVE "415 Unsupported Media Type" TO STATUS-LINE
        WHEN 416 MOVE "416 Range Not Satisfiable" TO STATUS-LINE
        WHEN 417 MOVE "417 Expectation Failed" TO STATUS-LINE
        WHEN 418 MOVE "418 I'm a teapot" TO STATUS-LINE
        WHEN 422 MOVE "422 Unprocessable Content" TO STATUS-LINE
        WHEN 426 MOVE "426 Upgrade Required" TO STATUS-LINE
        WHEN 428 MOVE "428 Precondition Required" TO STATUS-LINE
        WHEN 429 MOVE "429 Too Many Requests" TO STATUS-LINE
        WHEN 431 MOVE "431 Request Header Fields Too Large" TO STATUS-LINE
        WHEN 500 MOVE "500 Internal Server Error" TO STATUS-LINE
        WHEN 501 MOVE "501 Not Implemented" TO STATUS-LINE
        WHEN 502 MOVE "502 Bad Gateway" TO STATUS-LINE
        WHEN 503 MOVE "503 Service Unavailable" TO STATUS-LINE
        WHEN 504 MOVE "504 Gateway Timeout" TO STATUS-LINE
        WHEN 505 MOVE "505 HTTP Version Not Supported" TO STATUS-LINE
        WHEN OTHER
            MOVE NEC-STATUS TO STATUS-NUM
            MOVE SPACES TO STATUS-LINE
            MOVE STATUS-NUM TO STATUS-LINE(1:3)
    END-EVALUATE
    MOVE 64 TO STATUS-LEN
    PERFORM UNTIL STATUS-LEN <= 3 OR STATUS-LINE(STATUS-LEN:1) NOT = SPACE
        SUBTRACT 1 FROM STATUS-LEN
    END-PERFORM
    IF STATUS-LEN = 3
        MOVE 4 TO STATUS-LEN                    *> "299 ": an empty reason
    END-IF
    MOVE "HTTP/1.1 " TO OUTB(W:9)
    ADD 9 TO W
    MOVE STATUS-LINE(1:STATUS-LEN) TO OUTB(W:STATUS-LEN)
    ADD STATUS-LEN TO W
    MOVE CRLF TO OUTB(W:2)
    ADD 2 TO W.

WRITE-OWN-TYPE.
    MOVE 100 TO OWN-TYPE-LEN
    PERFORM UNTIL OWN-TYPE-LEN = 0 OR NEC-OWN-TYPE(OWN-TYPE-LEN:1) NOT = SPACE
        SUBTRACT 1 FROM OWN-TYPE-LEN
    END-PERFORM
    IF OWN-TYPE-LEN = 0
        EXIT PARAGRAPH
    END-IF
    MOVE CT-NAME TO OUTB(W:14)
    ADD 14 TO W
    MOVE NEC-OWN-TYPE(1:OWN-TYPE-LEN) TO OUTB(W:OWN-TYPE-LEN)
    ADD OWN-TYPE-LEN TO W
    MOVE CRLF TO OUTB(W:2)
    ADD 2 TO W.

WRITE-NUMBER.
    *> NUM32, not negative, in decimal at OUTB(W:); W left past it. Each digit is
    *> how many times its power of ten can be taken away.
    IF NUM32 < 10000
        EVALUATE TRUE
            WHEN NUM32 < 10   MOVE ONE TO ND
            WHEN NUM32 < 100  MOVE TWO TO ND
            WHEN NUM32 < 1000 MOVE THREE TO ND
            WHEN OTHER        MOVE FOUR TO ND
        END-EVALUATE
        MOVE QUAD(NUM32 + 1)(5 - ND:ND) TO OUTB(W:ND)
        ADD ND TO W
        EXIT PARAGRAPH
    END-IF
    MOVE "N" TO STARTED
    PERFORM VARYING POWER-I FROM ONE BY 1 UNTIL POWER-I > 10
        MOVE ZERO TO DIGIT
        PERFORM UNTIL NUM32 < POWER32(POWER-I)
            SUBTRACT POWER32(POWER-I) FROM NUM32
            ADD 1 TO DIGIT
        END-PERFORM
        IF DIGIT > 0 OR STARTED = "Y"
            MOVE DIGIT-CHARS(DIGIT + 1:1) TO OUTB(W:1)
            ADD 1 TO W
            MOVE "Y" TO STARTED
        END-IF
    END-PERFORM.

GZIP-BODY.
    *> the body, gzipped by ISA-L in one stateless deflate when that makes it
    *> smaller: the output may take as many bytes as the body has, and a body
    *> whose gzip does not fit there (STATELESS_OVERFLOW) goes out as it is
    IF BODY-LEN > ZBUF-CAP
        CALL "realloc" USING BY VALUE ZBUF-PTR BY VALUE BODY-LEN RETURNING CALL-RESULT
        IF CALL-RESULT = NULL
            EXIT PARAGRAPH
        END-IF
        SET ZBUF-PTR TO CALL-RESULT
        MOVE BODY-LEN TO ZBUF-CAP
    END-IF
    CALL "isal_deflate_stateless_init" USING BY VALUE ZS-PTR RETURNING CALL-RESULT
    MOVE CFG-GZIP-LEVEL TO ZS-LEVEL
    SET ZS-LEVEL-BUF TO ZLEVEL-PTR
    MOVE ZLEVEL-SIZE TO ZS-LEVEL-BUF-SIZE
    MOVE GZIP-WRAPPER TO ZS-GZIP-FLAG
    MOVE STREAM-ENDS TO ZS-END-OF-STREAM
    SET ZS-NEXT-IN TO BODY-PTR
    MOVE BODY-LEN TO ZS-AVAIL-IN
    SET ZS-NEXT-OUT TO ZBUF-PTR
    MOVE BODY-LEN TO ZS-AVAIL-OUT
    CALL "isal_deflate_stateless" USING BY VALUE ZS-PTR RETURNING CALL-RESULT
    IF RESULT = 0 AND ZS-TOTAL-OUT < BODY-LEN
        SET BODY-PTR TO ZBUF-PTR
        MOVE ZS-TOTAL-OUT TO BODY-LEN
        MOVE "Y" TO Z-USED
    END-IF.

ANSWER-REFUSAL.
    *> a request that cannot be served or framed: its status, then the connection
    *> is closed
    PERFORM RESET-RESPONSE
    MOVE R-STATUS TO NEC-STATUS
    MOVE "Y" TO R-CLOSE
    SET NEC-HTTP-11 TO TRUE
    MOVE "N" TO NEC-ACCEPTS-GZIP
    PERFORM FINISH-RESPONSE.

ENSURE-OUT.
    *> OUTB has room for OUT-NEED bytes; DEAD when there is no memory for it
    IF OUT-NEED <= OUT-CAP
        EXIT PARAGRAPH
    END-IF
    MOVE OUT-CAP TO NEW-CAP
    PERFORM UNTIL NEW-CAP >= OUT-NEED
        ADD NEW-CAP TO NEW-CAP
    END-PERFORM
    MOVE NEW-CAP TO IO-LEN
    ADD SLACK TO IO-LEN
    CALL "realloc" USING BY VALUE OUT-PTR BY VALUE IO-LEN RETURNING CALL-RESULT
    IF CALL-RESULT = NULL
        MOVE "Y" TO DEAD
        EXIT PARAGRAPH
    END-IF
    MOVE NEW-CAP TO OUT-CAP
    SET OUT-PTR TO CALL-RESULT
    SET ADDRESS OF OUTB TO OUT-PTR.

FLUSH-OUT.
    *> OUTB(1:OUT-LEN) to the socket. Behind output already waiting it waits too,
    *> in order; what the socket does not take now waits for it to be writable,
    *> and the connection is not read meanwhile.
    MOVE ZERO TO SENT
    IF CN-OUT-LEN(CX) > 0
        PERFORM HOLD-OUTPUT
        MOVE ZERO TO OUT-LEN
        EXIT PARAGRAPH
    END-IF
    PERFORM UNTIL SENT >= OUT-LEN
        MOVE OUT-LEN TO IO-LEN
        SUBTRACT SENT FROM IO-LEN
        SET SRC-PTR TO OUT-PTR
        SET SRC-PTR UP BY SENT
        PERFORM IO-SEND
        EVALUATE TRUE
            WHEN IO-N > 0
                ADD IO-N TO SENT
            WHEN IO-N = -1
                PERFORM HOLD-OUTPUT
                EXIT PERFORM
            WHEN OTHER
                MOVE "Y" TO DEAD
                EXIT PERFORM
        END-EVALUATE
    END-PERFORM
    MOVE ZERO TO OUT-LEN.

IO-SEND.
    *> IO-LEN bytes from SRC-PTR. IO-N: bytes sent, -1 when the socket is full,
    *> -2 when the connection failed. Over kTLS the kernel encrypts what is sent:
    *> the bytes go to the socket as they are, as on a plain connection.
    IF CN-KIND(CX) = "C" OR CN-KIND(CX) = "K"
        CALL "syscall" USING BY VALUE SYS-SENDTO BY VALUE SOCK BY VALUE SRC-PTR
            BY VALUE IO-LEN BY VALUE MSG-NOSIGNAL BY VALUE 0 BY VALUE 0
            RETURNING CALL-RESULT
        MOVE RESULT TO IO-N
        IF IO-N < 0
            IF SYS-ERRNO = E-AGAIN
                MOVE MINUS-ONE TO IO-N
            ELSE
                IF SYS-ERRNO = E-INTR
                    MOVE ZERO TO IO-N
                ELSE
                    MOVE MINUS-TWO TO IO-N
                END-IF
            END-IF
        END-IF
        EXIT PARAGRAPH
    END-IF
    PERFORM CLEAR-SSL-ERRORS
    CALL "SSL_write" USING BY VALUE CN-SSL(CX) BY VALUE SRC-PTR BY VALUE IO-LEN
        RETURNING CALL-RESULT
    MOVE RESULT TO IO-N
    IF IO-N > 0
        EXIT PARAGRAPH
    END-IF
    CALL "SSL_get_error" USING BY VALUE CN-SSL(CX) BY VALUE IO-N RETURNING CALL-RESULT
    IF RESULT = SSL-WANT-WRITE OR RESULT = SSL-WANT-READ
        MOVE MINUS-ONE TO IO-N
    ELSE
        MOVE MINUS-TWO TO IO-N
    END-IF.

HOLD-OUTPUT.
    *> OUTB(SENT + 1:) joins the output the connection keeps, after what is there:
    *> OpenSSL takes a write retried with more data, from another address
    MOVE OUT-LEN TO KEEP-LEN
    SUBTRACT SENT FROM KEEP-LEN
    IF CN-OUT-OFF(CX) > 0
        *> what was already sent leaves the front
        MOVE CN-OUT-LEN(CX) TO IO-LEN
        SUBTRACT CN-OUT-OFF(CX) FROM IO-LEN
        IF IO-LEN > 0
            SET ADDRESS OF HOLD TO CN-OUT-PTR(CX)
            SET SRC-PTR TO CN-OUT-PTR(CX)
            SET SRC-PTR UP BY CN-OUT-OFF(CX)
            CALL "memmove" USING BY REFERENCE HOLD BY VALUE SRC-PTR BY VALUE IO-LEN
                RETURNING CALL-RESULT
        END-IF
        MOVE IO-LEN TO CN-OUT-LEN(CX)
        MOVE ZERO TO CN-OUT-OFF(CX)
    END-IF
    MOVE CN-OUT-LEN(CX) TO NEW-CAP
    ADD KEEP-LEN TO NEW-CAP
    IF NEW-CAP > CN-OUT-CAP(CX)
        MOVE NEW-CAP TO IO-LEN
        ADD SLACK TO IO-LEN
        IF CN-OUT-PTR(CX) = NULL
            CALL "malloc" USING BY VALUE IO-LEN RETURNING CALL-RESULT
        ELSE
            CALL "realloc" USING BY VALUE CN-OUT-PTR(CX) BY VALUE IO-LEN
                RETURNING CALL-RESULT
        END-IF
        IF CALL-RESULT = NULL
            MOVE "Y" TO DEAD
            EXIT PARAGRAPH
        END-IF
        SET CN-OUT-PTR(CX) TO CALL-RESULT
        MOVE NEW-CAP TO CN-OUT-CAP(CX)
    END-IF
    SET ADDRESS OF HOLD TO CN-OUT-PTR(CX)
    CALL "memcpy" USING BY REFERENCE HOLD(CN-OUT-LEN(CX) + 1:) BY REFERENCE OUTB(SENT + 1:)
        BY VALUE KEEP-LEN RETURNING CALL-RESULT
    ADD KEEP-LEN TO CN-OUT-LEN(CX)
    MOVE "Y" TO BLOCKED
    MOVE SOCK TO OUT-EVENT-FD
    CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
        BY REFERENCE OUT-EVENT RETURNING CALL-RESULT.

SEND-PENDING.
    *> the connection is writable again: what it kept goes out, then it is read
    *> again - unless its handler is still to answer
    PERFORM UNTIL CN-OUT-OFF(CX) >= CN-OUT-LEN(CX)
        MOVE CN-OUT-LEN(CX) TO IO-LEN
        SUBTRACT CN-OUT-OFF(CX) FROM IO-LEN
        SET SRC-PTR TO CN-OUT-PTR(CX)
        SET SRC-PTR UP BY CN-OUT-OFF(CX)
        PERFORM IO-SEND
        EVALUATE TRUE
            WHEN IO-N > 0
                ADD IO-N TO CN-OUT-OFF(CX)
            WHEN IO-N = -1
                EXIT PARAGRAPH                  *> still full: wait for the next event
            WHEN OTHER
                PERFORM CLOSE-CONNECTION
                EXIT PARAGRAPH
        END-EVALUATE
    END-PERFORM
    MOVE ZERO TO CN-OUT-LEN(CX) CN-OUT-OFF(CX)
    IF CN-OUT-CAP(CX) > 65536
        CALL "free" USING BY VALUE CN-OUT-PTR(CX) RETURNING CALL-RESULT
        SET CN-OUT-PTR(CX) TO NULL
        MOVE ZERO TO CN-OUT-CAP(CX)
    END-IF
    IF CN-CLOSING(CX) = "Y" AND CN-STATE(CX) NOT = "P"
        PERFORM CLOSE-GENTLY
        EXIT PARAGRAPH
    END-IF
    IF CN-CLOSING(CX) = "Y"
        *> the peer is done sending: wait for the handler without reading
        MOVE SOCK TO NO-EVENT-FD
        CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
            BY REFERENCE NO-EVENT RETURNING CALL-RESULT
        EXIT PARAGRAPH
    END-IF
    MOVE SOCK TO IN-EVENT-FD
    CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
        BY REFERENCE IN-EVENT RETURNING CALL-RESULT
    IF CN-STATE(CX) NOT = "P"
        PERFORM SERVE-WAITING
    END-IF.

SERVE-KEPT.
    *> the requests the connection keeps, answered as if just read
    PERFORM USE-INPUT
    IF DEAD = "Y"
        PERFORM CLOSE-CONNECTION
        EXIT PARAGRAPH
    END-IF
    IF CN-NEED(CX) > BLEN
        EXIT PARAGRAPH
    END-IF
    PERFORM SERVE-BUFFER.

SERVE-WAITING.
    *> requests that came while the connection waited - for its handler, or to be
    *> writable: kept in its buffer, or, over TLS, read ahead by OpenSSL, which
    *> epoll does not see
    IF CN-KIND(CX) = "T" OR CN-KIND(CX) = "K"
        CALL "SSL_has_pending" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
        IF RESULT NOT = 0
            PERFORM READ-REQUESTS
            EXIT PARAGRAPH
        END-IF
    END-IF
    IF CN-IN-LEN(CX) > 0
        PERFORM SERVE-KEPT
    END-IF.

CLOSE-CONNECTION.
    IF CN-SSL(CX) NOT = NULL
        CALL "ERR_clear_error" RETURNING CALL-RESULT
        IF CN-STATE(CX) NOT = "H"
            CALL "SSL_shutdown" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
        END-IF
        CALL "SSL_free" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
        SET CN-SSL(CX) TO NULL
        CALL "ERR_clear_error" RETURNING CALL-RESULT
    END-IF
    CALL "close" USING BY VALUE SOCK RETURNING CALL-RESULT
    PERFORM DROP-INPUT
    IF CN-OUT-PTR(CX) NOT = NULL
        CALL "free" USING BY VALUE CN-OUT-PTR(CX) RETURNING CALL-RESULT
        SET CN-OUT-PTR(CX) TO NULL
    END-IF
    MOVE ZERO TO CN-OUT-LEN(CX) CN-OUT-OFF(CX) CN-OUT-CAP(CX) CN-NEED(CX)
        CN-SCAN-OFF(CX) CN-SCAN-TOTAL(CX)
    MOVE LOW-VALUE TO CN-KIND(CX) CN-STATE(CX)
    ADD 1 TO CN-GEN(CX).                        *> its timers are stale now

CLOSE-GENTLY.
    *> The server's own close, after its last response. Input the peer sent that
    *> was never read would make close() send a reset, which can destroy that
    *> response before the peer reads it: the write side is shut first, and what
    *> is already there is read and dropped.
    IF CN-SSL(CX) NOT = NULL
        PERFORM CLEAR-SSL-ERRORS
        CALL "SSL_shutdown" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
        IF RESULT < 0
            CALL "SSL_get_error" USING BY VALUE CN-SSL(CX) BY VALUE RESULT
                RETURNING CALL-RESULT
            IF RESULT = SSL-WANT-WRITE
                *> close_notify cannot go out yet. Over kTLS that also means the
                *> kernel still holds the end of the last response, which shutting
                *> the socket now would cut off: the close waits until it is writable
                MOVE "F" TO CN-STATE(CX)
                MOVE SOCK TO OUT-EVENT-FD
                CALL "epoll_ctl" USING BY VALUE EPOLL-FD BY VALUE EPOLL-CTL-MOD BY VALUE SOCK
                    BY REFERENCE OUT-EVENT RETURNING CALL-RESULT
                EXIT PARAGRAPH
            END-IF
        END-IF
        CALL "SSL_free" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
        SET CN-SSL(CX) TO NULL
        CALL "ERR_clear_error" RETURNING CALL-RESULT
    END-IF
    CALL "shutdown" USING BY VALUE SOCK BY VALUE 1 RETURNING CALL-RESULT
    PERFORM 4 TIMES
        CALL "syscall" USING BY VALUE SYS-RECVFROM BY VALUE SOCK BY REFERENCE RBUF
            BY VALUE RBUF-SIZE BY VALUE 0 BY VALUE 0 BY VALUE 0 RETURNING CALL-RESULT
        IF RESULT <= 0
            EXIT PERFORM
        END-IF
    END-PERFORM
    PERFORM CLOSE-CONNECTION.

PARK.
    *> the handler called nec-sleep: the connection waits, its requests behind it
    *> too, and the handler is called again once the time is up
    PERFORM TIMER-NEW
    PERFORM READ-CLOCK
    MOVE NOW-SEC TO TM-SEC(TI)
    MOVE NOW-NSEC TO TM-NSEC(TI)
    MOVE NEC-SLEEP-MS TO MS-LEFT
    IF MS-LEFT > MAX-SLEEP-MS
        MOVE MAX-SLEEP-MS TO MS-LEFT            *> 23 days, as long as a deadline goes
    END-IF
    IF MS-LEFT >= 100000
        DIVIDE MS-LEFT BY 1000 GIVING MS-SECONDS REMAINDER MS-LEFT
        ADD MS-SECONDS TO TM-SEC(TI)
    END-IF
    PERFORM UNTIL MS-LEFT < 1000
        SUBTRACT 1000 FROM MS-LEFT
        ADD 1 TO TM-SEC(TI)
    END-PERFORM
    MOVE MS-LEFT-LOW TO MS-LEFT32
    ADD 1 TO MS-LEFT32
    ADD MS-NS(MS-LEFT32) TO TM-NSEC(TI)
    IF TM-NSEC(TI) >= 1000000000
        SUBTRACT 1000000000 FROM TM-NSEC(TI)
        ADD 1 TO TM-SEC(TI)
    END-IF
    MOVE SOCK TO TM-FD(TI)
    MOVE CN-GEN(CX) TO TM-GEN(TI)
    SET TM-HANDLER(TI) TO CUR-HANDLER
    MOVE NEC-STATE TO TM-STATE(TI)
    MOVE NEC-METHOD TO TM-METHOD(TI)
    MOVE NEC-VERSION TO TM-VERSION(TI)
    MOVE NEC-ACCEPTS-GZIP TO TM-GZIP(TI)
    IF R-CLOSE = "Y" OR NEC-CLOSE = "Y"
        MOVE "Y" TO TM-CLOSE(TI)
    ELSE
        MOVE "N" TO TM-CLOSE(TI)
    END-IF
    MOVE TM-ROOT TO MA
    MOVE TI TO MB
    PERFORM MELD
    MOVE MR TO TM-ROOT
    MOVE "P" TO CN-STATE(CX)
    MOVE "Y" TO PARKED.

RUN-TIMERS.
    *> every timer whose time is up, earliest first. The clock is read once for
    *> the pass, so a handler that sleeps again is called again on a later one.
    PERFORM READ-CLOCK
    MOVE NOW-SEC TO PASS-SEC
    MOVE NOW-NSEC TO PASS-NSEC
    PERFORM UNTIL TM-ROOT = 0
        IF TM-SEC(TM-ROOT) > PASS-SEC
            EXIT PERFORM
        END-IF
        IF TM-SEC(TM-ROOT) = PASS-SEC AND TM-NSEC(TM-ROOT) > PASS-NSEC
            EXIT PERFORM
        END-IF
        MOVE TM-ROOT TO TI
        MOVE TM-FD(TI) TO SAVED-FD
        MOVE TM-GEN(TI) TO SAVED-GEN
        SET SAVED-HANDLER TO TM-HANDLER(TI)
        MOVE TM-STATE(TI) TO SAVED-STATE
        MOVE TM-METHOD(TI) TO SAVED-METHOD
        MOVE TM-VERSION(TI) TO SAVED-VERSION
        MOVE TM-GZIP(TI) TO SAVED-GZIP
        MOVE TM-CLOSE(TI) TO SAVED-CLOSE
        PERFORM TIMER-POP
        MOVE SAVED-FD TO SOCK
        MOVE SOCK TO CX
        ADD 1 TO CX
        IF CX <= CONN-CAP
            IF CN-GEN(CX) = SAVED-GEN AND CN-STATE(CX) = "P"
                PERFORM RESUME-HANDLER
            END-IF
        END-IF
    END-PERFORM.

RESUME-HANDLER.
    *> the handler again, with what it kept; then its response, behind any output
    *> still waiting, and the requests that waited behind it
    MOVE SAVED-METHOD TO NEC-METHOD
    MOVE SAVED-VERSION TO NEC-VERSION
    MOVE SAVED-GZIP TO NEC-ACCEPTS-GZIP
    MOVE SAVED-CLOSE TO R-CLOSE
    SET NEC-REQ-PTR NEC-BODY-PTR TO NULL
    MOVE ZERO TO NEC-PATH-AT NEC-PATH-LEN NEC-QUERY-AT NEC-QUERY-LEN NEC-BODY-LEN
        NEC-ARG-COUNT NEC-HEADER-COUNT
    PERFORM RESET-RESPONSE
    MOVE "R" TO NEC-PHASE
    MOVE SAVED-STATE TO NEC-STATE
    MOVE "R" TO CN-STATE(CX)
    SET CUR-HANDLER TO SAVED-HANDLER
    CALL CUR-HANDLER USING NEC-CTX
    IF NEC-SLEEP-MS >= 0
        PERFORM PARK
        EXIT PARAGRAPH
    END-IF
    MOVE ZERO TO OUT-LEN
    MOVE "N" TO DEAD BLOCKED
    PERFORM RUN-AFTER
    PERFORM FINISH-RESPONSE
    IF DEAD = "N"
        PERFORM FLUSH-OUT
    END-IF
    EVALUATE TRUE
        WHEN DEAD = "Y"
            PERFORM CLOSE-CONNECTION
        WHEN R-CLOSE = "Y" OR NEC-CLOSE = "Y" OR CN-CLOSING(CX) = "Y"
            IF CN-OUT-LEN(CX) > 0
                MOVE "Y" TO CN-CLOSING(CX)
            ELSE
                PERFORM CLOSE-GENTLY
            END-IF
        WHEN CN-OUT-LEN(CX) > 0
            CONTINUE                            *> sent first; the rest after
        WHEN OTHER
            PERFORM SERVE-WAITING
    END-EVALUATE.

ANSWER-KEY-UPDATE.
    *> a peer's KeyUpdate that asks for ours: OpenSSL sends it from an SSL_write,
    *> and a "K" connection's responses go to the socket without one, so an empty
    *> SSL_write sends it now, before the next response (RFC 8446 4.6.3); the kernel
    *> takes the new key from OpenSSL. A socket too full for it this instant leaves
    *> it for the next request.
    CALL "SSL_get_key_update_type" USING BY VALUE CN-SSL(CX) RETURNING CALL-RESULT
    IF RESULT NOT = MINUS-ONE
        PERFORM CLEAR-SSL-ERRORS
        CALL "SSL_write" USING BY VALUE CN-SSL(CX) BY REFERENCE EMPTY-BYTE BY VALUE 0
            RETURNING CALL-RESULT
    END-IF.

CLEAR-SSL-ERRORS.
    *> the error queue empty before an SSL call whose result SSL_get_error reads:
    *> it is nearly always empty already, and looking costs a quarter of clearing
    CALL "ERR_peek_error" RETURNING CALL-RESULT
    IF CALL-RESULT NOT = NULL
        CALL "ERR_clear_error" RETURNING CALL-RESULT
    END-IF.

READ-CLOCK.
    CALL "clock_gettime" USING BY VALUE CLOCK-MONOTONIC BY REFERENCE NOW-TS
        RETURNING CALL-RESULT.

SET-WAIT.
    *> the wait for events lasts until the earliest timer's time, at most
    PERFORM READ-CLOCK
    MOVE TM-SEC(TM-ROOT) TO WAIT-SEC
    SUBTRACT NOW-SEC FROM WAIT-SEC
    MOVE TM-NSEC(TM-ROOT) TO WAIT-NSEC
    SUBTRACT NOW-NSEC FROM WAIT-NSEC
    IF WAIT-NSEC < 0
        ADD 1000000000 TO WAIT-NSEC
        SUBTRACT 1 FROM WAIT-SEC
    END-IF
    MOVE ZERO TO WAIT-SEC-64 WAIT-NSEC-64
    IF WAIT-SEC >= 0
        ADD WAIT-SEC TO WAIT-SEC-64
        ADD WAIT-NSEC TO WAIT-NSEC-64
    END-IF.

TIMER-NEW.
    *> a free row for a timer: TI
    IF TM-FREE = 0
        PERFORM GROW-TIMERS
    END-IF
    MOVE TM-FREE TO TI
    MOVE TM-SIB(TI) TO TM-FREE
    MOVE ZERO TO TM-CHILD(TI) TM-SIB(TI).

GROW-TIMERS.
    MOVE TM-CAP TO TX
    ADD TM-CAP TO TM-CAP
    ADD TM-BYTES TO TM-BYTES
    ADD PAIRS-BYTES TO PAIRS-BYTES
    CALL "realloc" USING BY VALUE TM-PTR BY VALUE TM-BYTES RETURNING CALL-RESULT
    SET TM-PTR TO CALL-RESULT
    SET ADDRESS OF TIMERS TO TM-PTR
    CALL "realloc" USING BY VALUE PAIRS-PTR BY VALUE PAIRS-BYTES RETURNING CALL-RESULT
    SET PAIRS-PTR TO CALL-RESULT
    SET ADDRESS OF PAIRS TO PAIRS-PTR
    ADD 1 TO TX
    MOVE TX TO TM-FREE
    PERFORM VARYING TI FROM TX BY 1 UNTIL TI >= TM-CAP
        MOVE TI TO TM-SIB(TI)
        ADD 1 TO TM-SIB(TI)
    END-PERFORM
    MOVE ZERO TO TM-SIB(TM-CAP).

TIMER-POP.
    *> the root leaves the heap, its row back to the free ones; its children are
    *> paired left to right, then the pairs melded right to left
    MOVE TM-CHILD(TM-ROOT) TO TX
    MOVE TM-FREE TO TM-SIB(TM-ROOT)
    MOVE TM-ROOT TO TM-FREE
    MOVE ZERO TO PAIR-COUNT
    PERFORM UNTIL TX = 0
        MOVE TX TO MA
        MOVE TM-SIB(MA) TO MB
        IF MB = 0
            MOVE ZERO TO TX
        ELSE
            MOVE TM-SIB(MB) TO TX
            MOVE ZERO TO TM-SIB(MB)
        END-IF
        MOVE ZERO TO TM-SIB(MA)
        PERFORM MELD
        ADD 1 TO PAIR-COUNT
        MOVE MR TO PR(PAIR-COUNT)
    END-PERFORM
    MOVE ZERO TO MR
    PERFORM VARYING PAIR-I FROM PAIR-COUNT BY -1 UNTIL PAIR-I < 1
        MOVE PR(PAIR-I) TO MA
        MOVE MR TO MB
        PERFORM MELD
    END-PERFORM
    MOVE MR TO TM-ROOT.

MELD.
    *> MR: the heaps at MA and MB as one; the later root becomes the earlier one's
    *> first child
    IF MA = 0
        MOVE MB TO MR
        EXIT PARAGRAPH
    END-IF
    IF MB = 0
        MOVE MA TO MR
        EXIT PARAGRAPH
    END-IF
    IF TM-SEC(MB) < TM-SEC(MA)
       OR (TM-SEC(MB) = TM-SEC(MA) AND TM-NSEC(MB) < TM-NSEC(MA))
        MOVE MA TO MR
        MOVE MB TO MA
        MOVE MR TO MB
    END-IF
    MOVE TM-CHILD(MA) TO TM-SIB(MB)
    MOVE MB TO TM-CHILD(MA)
    MOVE MA TO MR.
END PROGRAM necronomicon.

*> OpenSSL's info callback on the TLS context, called at every step of a
*> handshake with the SSL and two ints (where, ret) that are never touched here.
*> SSL_OP_ENABLE_KTLS lets OpenSSL give each direction to the kernel when that
*> direction's keys are installed. Only sending is wanted: decrypting in the
*> kernel costs more per request than it saves. A TLS 1.3 server installs its
*> write keys after sending its Finished and its read keys after reading the
*> client's, with callbacks between the two: once the kernel encrypts the sends,
*> the option goes, and reading stays with OpenSSL. TLS 1.2 installs the read
*> keys first, so a 1.2 connection keeps both directions in OpenSSL.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-tls-info.
DATA DIVISION.
WORKING-STORAGE SECTION.
78 BIO-GET-KTLS-SEND   VALUE 73.            *> BIO_CTRL_GET_KTLS_SEND
78 TLS1-3-VERSION      VALUE 772.
78 TLS-ST-SW-FINISHED  VALUE 40.            *> OSSL_HANDSHAKE_STATE, OpenSSL 3.5
01 CALL-RESULT         USAGE POINTER.
01 CALL-RESULT-PARTS REDEFINES CALL-RESULT.
   05 RESULT           BINARY-LONG.
   05 FILLER           BINARY-LONG.
01 TLS-SSL             USAGE POINTER.
01 TLS-WBIO            USAGE POINTER.
01 KTLS-OPTION         BINARY-DOUBLE VALUE 8.    *> SSL_OP_ENABLE_KTLS
LINKAGE SECTION.
*> OpenSSL calls this with (ssl, where, ret); only the first is taken, as a COBOL
*> parameter, so only its address is used. GnuCOBOL maps it when the CALL that
*> led into OpenSSL had an argument, as every SSL_ call here does.
01 THE-SSL             PIC X.               *> only its address is used
PROCEDURE DIVISION USING THE-SSL.
    SET TLS-SSL TO ADDRESS OF THE-SSL
    CALL "SSL_get_wbio" USING BY VALUE TLS-SSL RETURNING CALL-RESULT
    SET TLS-WBIO TO CALL-RESULT
    CALL "BIO_ctrl" USING BY VALUE TLS-WBIO BY VALUE BIO-GET-KTLS-SEND BY VALUE 0
        BY VALUE 0 RETURNING CALL-RESULT
    IF RESULT > 0
        CALL "SSL_clear_options" USING BY VALUE TLS-SSL BY VALUE KTLS-OPTION
            RETURNING CALL-RESULT
        GOBACK
    END-IF
    *> TLS 1.3's server Finished is out: its sending keys are in place, kernel or
    *> not, and the receiving ones come next - they stay in OpenSSL either way
    CALL "SSL_get_state" USING BY VALUE TLS-SSL RETURNING CALL-RESULT
    IF RESULT = TLS-ST-SW-FINISHED
        CALL "SSL_clear_options" USING BY VALUE TLS-SSL BY VALUE KTLS-OPTION
            RETURNING CALL-RESULT
        GOBACK
    END-IF
    *> before the version is chosen SSL_version is TLS_ANY_VERSION, above 1.3
    CALL "SSL_version" USING BY VALUE TLS-SSL RETURNING CALL-RESULT
    IF RESULT < TLS1-3-VERSION
        CALL "SSL_clear_options" USING BY VALUE TLS-SSL BY VALUE KTLS-OPTION
            RETURNING CALL-RESULT
    END-IF
    GOBACK.
END PROGRAM nec-tls-info.
