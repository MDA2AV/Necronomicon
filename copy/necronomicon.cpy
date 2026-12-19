*> necronomicon.cpy - the record a handler is given. The request is read
*> from it and the response is built in it:
*>
*>     LINKAGE SECTION.
*>     COPY "necronomicon.cpy".
*>     PROCEDURE DIVISION USING NEC-CTX.
*>
*> Offsets (-AT) count from 1 in the request's bytes, NEC-REQ-BYTES in
*> nec-views.cpy. They are good until the handler returns.
01 NEC-CTX.
*> ── the request ─────────────────────────────────────────────────────────
   05 NEC-METHOD               PIC X.
      88 NEC-GET               VALUE "G".
      88 NEC-HEAD              VALUE "H".
      88 NEC-POST              VALUE "P".
      88 NEC-PUT               VALUE "U".
      88 NEC-DELETE            VALUE "D".
      88 NEC-PATCH             VALUE "A".
      88 NEC-OPTIONS           VALUE "O".
   05 NEC-VERSION              PIC X.
      88 NEC-HTTP-11           VALUE "1".
      88 NEC-HTTP-10           VALUE "0".
   05 NEC-ACCEPTS-GZIP         PIC X.          *> Y: Accept-Encoding allows gzip
   05 NEC-REQ-PTR              USAGE POINTER.  *> the request's bytes
   05 NEC-PATH-AT              BINARY-LONG.
   05 NEC-PATH-LEN             BINARY-LONG.
   05 NEC-QUERY-AT             BINARY-LONG.    *> past the "?"; 0 when there is none
   05 NEC-QUERY-LEN            BINARY-LONG.
   05 NEC-BODY-PTR             USAGE POINTER.  *> the body, chunked framing removed
   05 NEC-BODY-LEN             BINARY-LONG.
*> the route's parameters, in the order the route names them: {path}
*> parameters first, then ?query ones
   05 NEC-ARG-COUNT            BINARY-LONG.
   05 NEC-ARG OCCURS 8.
      10 NEC-ARG-AT            BINARY-LONG.    *> 0 when the request has none
      10 NEC-ARG-LEN           BINARY-LONG.
      10 NEC-ARG-NUM           BINARY-DOUBLE.  *> the value, when NEC-ARG-IS-NUM
      10 FILLER REDEFINES NEC-ARG-NUM.
         15 NEC-ARG-INT        BINARY-LONG.    *> the same, when NEC-ARG-IS-INT
         15 FILLER             BINARY-LONG.
      10 NEC-ARG-KIND          PIC X.
         88 NEC-ARG-ABSENT     VALUE " ".
         88 NEC-ARG-IS-NUM     VALUE "9" "L".  *> a whole number, maybe negative
         88 NEC-ARG-IS-INT     VALUE "9".      *> of nine digits at most: NEC-ARG-INT
         88 NEC-ARG-IS-TEXT    VALUE "X".
   05 NEC-HEADER-COUNT         BINARY-LONG.
   05 NEC-HEADER OCCURS 64.
      10 NEC-NAME-AT           BINARY-LONG.
      10 NEC-NAME-LEN          BINARY-LONG.
      10 NEC-VALUE-AT          BINARY-LONG.
      10 NEC-VALUE-LEN         BINARY-LONG.
*> ── the response ────────────────────────────────────────────────────────
   05 NEC-STATUS               BINARY-SHORT UNSIGNED.   *> 200 unless set
   05 NEC-TYPE                 PIC X.
      88 NEC-TYPE-NONE         VALUE " ".
      88 NEC-TYPE-TEXT         VALUE "T".      *> text/plain
      88 NEC-TYPE-JSON         VALUE "J".      *> application/json
      88 NEC-TYPE-HTML         VALUE "H".      *> text/html; charset=utf-8
      88 NEC-TYPE-OCTETS       VALUE "O".      *> application/octet-stream
      88 NEC-TYPE-OWN          VALUE "X".      *> NEC-OWN-TYPE
   05 NEC-OWN-TYPE             PIC X(100).     *> a media type; trailing spaces are dropped
   05 NEC-OUT.                                 *> the body: nec-write, nec-json-write add to it
      COPY "nec-sink.cpy".
   05 NEC-HEADERS-LEN          BINARY-LONG.    *> header lines added by nec-header
   05 NEC-HEADERS              PIC X(2048).
   05 NEC-CLOSE                PIC X.
      88 NEC-CLOSE-AFTER       VALUE "Y".      *> close the connection after answering
   05 NEC-ANSWER               PIC X.
      88 NEC-ANSWERED          VALUE "Y".      *> a middleware answered: no route runs
*> ── answering later ─────────────────────────────────────────────────────
   05 NEC-PHASE                PIC X.
      88 NEC-FIRST-CALL        VALUE "F".
      88 NEC-RESUMED           VALUE "R".      *> called again, after nec-sleep
   05 NEC-STATE                BINARY-DOUBLE.  *> kept across nec-sleep: the handler's own
   05 NEC-SLEEP-MS             BINARY-DOUBLE.  *> set by nec-sleep; -1 when not sleeping
