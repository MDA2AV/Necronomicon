>>SOURCE FORMAT FREE
*> testapp - what tests/http/run.py talks to: hello's routes, a body of any size,
*> and TLS when NEC_TLS_PORT, NEC_TLS_CERT and NEC_TLS_KEY are set.
IDENTIFICATION DIVISION.
PROGRAM-ID. testapp.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 ENV-VALUE               PIC X(256).
01 TLS-PORT                BINARY-LONG.
01 CERT-PATH               PIC X(256).
01 KEY-PATH                PIC X(256).
01 GZIP-LEVEL              BINARY-LONG VALUE 2.
PROCEDURE DIVISION.
    CALL "nec-route" USING "GET"  "/"               "hello-root"
    CALL "nec-route" USING "GET"  "/sum?a&b"        "hello-sum"
    CALL "nec-route" USING "POST" "/echo"           "hello-echo"
    CALL "nec-route" USING "GET"  "/wait/{ms}"      "hello-wait"
    CALL "nec-route" USING "GET"  "/big/{n}"        "test-big"
    CALL "nec-route" USING "GET"  "/file"           "test-file"
    CALL "nec-route" USING "POST" "/json"           "test-json"
    CALL "nec-route" USING "GET"  "/shape"          "test-shape"
    CALL "nec-route" USING "GET"  "/shape2"         "test-shape2"
    CALL "nec-route" USING "GET"  "/decode/{text}"  "test-decode"
    CALL "nec-route" USING "GET"  "/decode-here/{text}" "test-decode-here"
    CALL "nec-route" USING "GET"  "/pairs"          "test-pairs"
    CALL "nec-route" USING "POST" "/form"           "test-form"
    CALL "nec-use" USING "test-guard"
    CALL "nec-use-after" USING "test-stamp"
    CALL "nec-gzip" USING GZIP-LEVEL
    MOVE SPACES TO ENV-VALUE
    ACCEPT ENV-VALUE FROM ENVIRONMENT "NEC_TLS_PORT"
    IF ENV-VALUE NOT = SPACES
        MOVE FUNCTION NUMVAL(ENV-VALUE) TO TLS-PORT
        ACCEPT CERT-PATH FROM ENVIRONMENT "NEC_TLS_CERT"
        ACCEPT KEY-PATH FROM ENVIRONMENT "NEC_TLS_KEY"
        CALL "nec-listen-tls" USING TLS-PORT FUNCTION TRIM(CERT-PATH)
            FUNCTION TRIM(KEY-PATH)
    END-IF
    CALL "nec-run"
    STOP RUN.
END PROGRAM testapp.

*> before every route: /blocked is answered here, with 403
IDENTIFICATION DIVISION.
PROGRAM-ID. test-guard.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 STATUS-403              BINARY-SHORT UNSIGNED VALUE 403.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    IF NEC-PATH-LEN = 8 AND NEC-REQ-BYTES(NEC-PATH-AT:8) = "/blocked"
        MOVE STATUS-403 TO NEC-STATUS
        SET NEC-ANSWERED TO TRUE
    END-IF
    GOBACK.
END PROGRAM test-guard.

*> after every handler: a header on the response
IDENTIFICATION DIVISION.
PROGRAM-ID. test-stamp.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    CALL "nec-header" USING NEC-CTX "X-Stamp" "after"
    GOBACK.
END PROGRAM test-stamp.

*> GET /file: /tmp/necro-test-file.txt as the body
IDENTIFICATION DIVISION.
PROGRAM-ID. test-file.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET NEC-TYPE-TEXT TO TRUE
    CALL "nec-write-file" USING NEC-CTX "/tmp/necro-test-file.txt"
    GOBACK.
END PROGRAM test-file.

*> POST /json: the body parsed as JSON and written back
IDENTIFICATION DIVISION.
PROGRAM-ID. test-json.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 BODY-DOC.
   COPY "nec-json.cpy".
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    CALL "nec-json-body" USING NEC-CTX BODY-DOC
    IF NJ-ERROR OF BODY-DOC NOT = 0
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    SET NEC-TYPE-JSON TO TRUE
    CALL "nec-json-write" USING BODY-DOC NJ-ROOT OF BODY-DOC NEC-OUT
    GOBACK.
END PROGRAM test-json.

*> GET /shape: a record of every kind of member, written by nec-json-generate
IDENTIFICATION DIVISION.
PROGRAM-ID. test-shape.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 SHAPES-BUILT            PIC X VALUE "N".
01 T-SHAPE.
   COPY "nec-json-shape.cpy".
01 KID-SHAPE.
   COPY "nec-json-shape.cpy".
01 T-REC.
   05 T-ID                 BINARY-LONG.
   05 T-BIG                BINARY-DOUBLE.
   05 T-NAME               PIC X(40).
   05 T-NAME-LEN           BINARY-LONG.
   05 T-OK                 PIC X.
   05 T-NO                 PIC X.
   05 T-TAG-COUNT          BINARY-LONG.
   05 T-TAG OCCURS 4.
      10 T-TAG-TEXT        PIC X(8).
      10 T-TAG-LEN         BINARY-LONG.
   05 T-INNER-A            BINARY-LONG.
   05 T-INNER-B            BINARY-LONG.
   05 T-KID-COUNT          BINARY-LONG.
   05 T-KID OCCURS 3.
      10 T-KID-N           BINARY-LONG.
      10 T-KID-S           PIC X(4).
      10 T-KID-S-LEN       BINARY-LONG.
   05 T-LAST               BINARY-LONG.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    IF SHAPES-BUILT = "N"
        CALL "nec-shape" USING KID-SHAPE T-KID(1)
        CALL "nec-shape-int" USING KID-SHAPE "n" T-KID-N(1)
        CALL "nec-shape-text" USING KID-SHAPE "s" T-KID-S(1) T-KID-S-LEN(1)
        CALL "nec-shape" USING T-SHAPE T-REC
        CALL "nec-shape-int" USING T-SHAPE "id" T-ID
        CALL "nec-shape-long" USING T-SHAPE "big" T-BIG
        CALL "nec-shape-text" USING T-SHAPE 'na"me' T-NAME T-NAME-LEN
        CALL "nec-shape-bool" USING T-SHAPE "ok" T-OK
        CALL "nec-shape-bool" USING T-SHAPE "no" T-NO
        CALL "nec-shape-texts" USING T-SHAPE "tags" T-TAG(1) T-TAG-TEXT(1) T-TAG-LEN(1)
            T-TAG-COUNT
        CALL "nec-shape-object" USING T-SHAPE "inner"
        CALL "nec-shape-int" USING T-SHAPE "a" T-INNER-A
        CALL "nec-shape-object" USING T-SHAPE "deeper"
        CALL "nec-shape-int" USING T-SHAPE "b" T-INNER-B
        CALL "nec-shape-end" USING T-SHAPE
        CALL "nec-shape-end" USING T-SHAPE
        CALL "nec-shape-records" USING T-SHAPE "kids" KID-SHAPE T-KID(1) T-KID-COUNT
        CALL "nec-shape-int" USING T-SHAPE "last" T-LAST
        MOVE "Y" TO SHAPES-BUILT
    END-IF
    MOVE -12345 TO T-ID
    MOVE 9007199254740991 TO T-BIG
    MOVE 'say "hi"' TO T-NAME
    MOVE X"0A" TO T-NAME(9:1)
    MOVE "\ end" TO T-NAME(10:5)
    MOVE 14 TO T-NAME-LEN
    MOVE "Y" TO T-OK
    MOVE "N" TO T-NO
    MOVE 3 TO T-TAG-COUNT
    MOVE "a" TO T-TAG-TEXT(1)
    MOVE 1 TO T-TAG-LEN(1)
    MOVE "bb" TO T-TAG-TEXT(2)
    MOVE 2 TO T-TAG-LEN(2)
    MOVE SPACES TO T-TAG-TEXT(3)
    MOVE 0 TO T-TAG-LEN(3)
    MOVE 0 TO T-INNER-A
    MOVE 99999 TO T-INNER-B
    MOVE 2 TO T-KID-COUNT
    MOVE 7 TO T-KID-N(1)
    MOVE "xy" TO T-KID-S(1)
    MOVE 2 TO T-KID-S-LEN(1)
    MOVE 2147483647 TO T-KID-N(2)
    MOVE "zzzz" TO T-KID-S(2)
    MOVE 9 TO T-KID-S-LEN(2)
    MOVE 42 TO T-LAST
    SET NEC-TYPE-JSON TO TRUE
    CALL "nec-json-generate" USING T-SHAPE T-REC NEC-OUT
    GOBACK.
END PROGRAM test-shape.

*> GET /shape2: the edges - numbers at every width, empty arrays, records in
*> records, texts long and short, and members that end the record
IDENTIFICATION DIVISION.
PROGRAM-ID. test-shape2.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 SHAPES-BUILT            PIC X VALUE "N".
01 S-SHAPE.
   COPY "nec-json-shape.cpy".
01 K-SHAPE.
   COPY "nec-json-shape.cpy".
01 G-SHAPE.
   COPY "nec-json-shape.cpy".
01 S-REC.
   05 S-INT                BINARY-LONG OCCURS 11.
   05 S-LONG               BINARY-DOUBLE OCCURS 5.
   05 S-NONE-COUNT         BINARY-LONG.
   05 S-NONE OCCURS 2.
      10 S-NONE-TEXT       PIC X(4).
      10 S-NONE-LEN        BINARY-LONG.
   05 S-AFTER              BINARY-LONG.
   05 S-LONGTEXT           PIC X(64).
   05 S-LONGTEXT-LEN       BINARY-LONG.
   05 S-PM                 PIC X(40).
   05 S-PM-LEN             BINARY-LONG.
   05 S-PM-MARK            PIC X.
   05 S-PMS-COUNT          BINARY-LONG.
   05 S-PMS OCCURS 2.
      10 S-PMS-TEXT        PIC X(8).
      10 S-PMS-LEN         BINARY-LONG.
      10 S-PMS-MARK        PIC X.
   05 S-SHORT              PIC X(8).
   05 S-SHORT-LEN          BINARY-LONG.
   05 S-EMPTY              PIC X(40).
   05 S-EMPTY-LEN          BINARY-LONG.
   05 S-NOKID-COUNT        BINARY-LONG.
   05 S-KID-COUNT          BINARY-LONG.
   05 S-KID OCCURS 3.
      10 S-KID-NAME        PIC X(40).
      10 S-KID-NAME-LEN    BINARY-LONG.
      10 S-GRAND-COUNT     BINARY-LONG.
      10 S-GRAND OCCURS 2.
         15 S-GRAND-N      BINARY-LONG.
      10 S-KID-WORD-COUNT  BINARY-LONG.
      10 S-KID-WORD OCCURS 2.
         15 S-KID-WORD-TEXT PIC X(40).
         15 S-KID-WORD-LEN BINARY-LONG.
   05 S-TAIL               PIC X(40).
   05 S-TAIL-LEN           BINARY-LONG.
01 I                       BINARY-LONG.
01 CTRL-KEY                PIC X(3) VALUE "k" & X"01" & "x".
01 LONG-KEY                PIC X(40) VALUE "a-key-of-forty-bytes-0123456789-abcdefgh".
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    IF SHAPES-BUILT = "N"
        CALL "nec-shape" USING G-SHAPE S-GRAND(1, 1)
        CALL "nec-shape-int" USING G-SHAPE "g" S-GRAND-N(1, 1)
        CALL "nec-shape" USING K-SHAPE S-KID(1)
        CALL "nec-shape-text" USING K-SHAPE "name" S-KID-NAME(1) S-KID-NAME-LEN(1)
        CALL "nec-shape-records" USING K-SHAPE "grand" G-SHAPE S-GRAND(1, 1) S-GRAND-COUNT(1)
        CALL "nec-shape-texts" USING K-SHAPE "words" S-KID-WORD(1, 1) S-KID-WORD-TEXT(1, 1)
            S-KID-WORD-LEN(1, 1) S-KID-WORD-COUNT(1)
        CALL "nec-shape" USING S-SHAPE S-REC
        CALL "nec-shape-int" USING S-SHAPE "i1" S-INT(1)
        CALL "nec-shape-int" USING S-SHAPE "i2" S-INT(2)
        CALL "nec-shape-int" USING S-SHAPE "i3" S-INT(3)
        CALL "nec-shape-int" USING S-SHAPE "i4" S-INT(4)
        CALL "nec-shape-int" USING S-SHAPE "i5" S-INT(5)
        CALL "nec-shape-int" USING S-SHAPE "i6" S-INT(6)
        CALL "nec-shape-int" USING S-SHAPE "i7" S-INT(7)
        CALL "nec-shape-int" USING S-SHAPE "i8" S-INT(8)
        CALL "nec-shape-int" USING S-SHAPE "i9" S-INT(9)
        CALL "nec-shape-int" USING S-SHAPE "i10" S-INT(10)
        CALL "nec-shape-int" USING S-SHAPE "i11" S-INT(11)
        CALL "nec-shape-long" USING S-SHAPE "l1" S-LONG(1)
        CALL "nec-shape-long" USING S-SHAPE "l2" S-LONG(2)
        CALL "nec-shape-long" USING S-SHAPE "l3" S-LONG(3)
        CALL "nec-shape-long" USING S-SHAPE "l4" S-LONG(4)
        CALL "nec-shape-long" USING S-SHAPE "l5" S-LONG(5)
        CALL "nec-shape-texts" USING S-SHAPE "none" S-NONE(1) S-NONE-TEXT(1) S-NONE-LEN(1)
            S-NONE-COUNT
        CALL "nec-shape-int" USING S-SHAPE "after" S-AFTER
        CALL "nec-shape-int" USING S-SHAPE CTRL-KEY S-INT(2)
        CALL "nec-shape-int" USING S-SHAPE LONG-KEY S-INT(3)
        CALL "nec-shape-object" USING S-SHAPE "o"
        CALL "nec-shape-text" USING S-SHAPE "long" S-LONGTEXT S-LONGTEXT-LEN
        CALL "nec-shape-end" USING S-SHAPE
        CALL "nec-shape-plain-text" USING S-SHAPE "pm" S-PM S-PM-LEN S-PM-MARK
        CALL "nec-shape-plain-texts" USING S-SHAPE "pms" S-PMS(1) S-PMS-TEXT(1) S-PMS-LEN(1)
            S-PMS-MARK(1) S-PMS-COUNT
        CALL "nec-shape-text" USING S-SHAPE "short" S-SHORT S-SHORT-LEN
        CALL "nec-shape-text" USING S-SHAPE "empty" S-EMPTY S-EMPTY-LEN
        CALL "nec-shape-records" USING S-SHAPE "nokids" K-SHAPE S-KID(1) S-NOKID-COUNT
        CALL "nec-shape-records" USING S-SHAPE "kids" K-SHAPE S-KID(1) S-KID-COUNT
        CALL "nec-shape-text" USING S-SHAPE "tail" S-TAIL S-TAIL-LEN
        MOVE "Y" TO SHAPES-BUILT
    END-IF
    MOVE 0 TO S-INT(1)
    MOVE 9 TO S-INT(2)
    MOVE 10 TO S-INT(3)
    MOVE 9999 TO S-INT(4)
    MOVE 10000 TO S-INT(5)
    MOVE 99999999 TO S-INT(6)
    MOVE 100000000 TO S-INT(7)
    MOVE 2147483647 TO S-INT(8)
    MOVE -2147483648 TO S-INT(9)
    MOVE -1 TO S-INT(10)
    MOVE -10000 TO S-INT(11)
    MOVE 2147483648 TO S-LONG(1)
    MOVE -2147483649 TO S-LONG(2)
    MOVE -9223372036854775807 TO S-LONG(3)
    SUBTRACT 1 FROM S-LONG(3)
    MOVE 5 TO S-LONG(4)
    MOVE -5 TO S-LONG(5)
    MOVE 0 TO S-NONE-COUNT
    MOVE 3 TO S-AFTER
    MOVE "abcdefghijklmnopqrstuvwxyz0123456789ABCD" TO S-LONGTEXT
    MOVE 40 TO S-LONGTEXT-LEN
    MOVE "plain words" TO S-PM
    MOVE 11 TO S-PM-LEN
    MOVE "P" TO S-PM-MARK
    MOVE 2 TO S-PMS-COUNT
    MOVE "x" TO S-PMS-TEXT(1)
    MOVE 1 TO S-PMS-LEN(1)
    MOVE "P" TO S-PMS-MARK(1)
    MOVE 'q"' TO S-PMS-TEXT(2)
    MOVE 2 TO S-PMS-LEN(2)
    MOVE SPACE TO S-PMS-MARK(2)
    MOVE "12345678" TO S-SHORT
    MOVE 8 TO S-SHORT-LEN
    MOVE "zzz" TO S-EMPTY
    MOVE -3 TO S-EMPTY-LEN
    MOVE 0 TO S-NOKID-COUNT
    MOVE 3 TO S-KID-COUNT
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3
        MOVE "kid" TO S-KID-NAME(I)
        MOVE 3 TO S-KID-NAME-LEN(I)
        MOVE I TO S-GRAND-N(I, 1)
        MOVE 10 TO S-GRAND-N(I, 2)
        ADD I TO S-GRAND-N(I, 2)
        MOVE "w" TO S-KID-WORD-TEXT(I, 1)
        MOVE 1 TO S-KID-WORD-LEN(I, 1)
        MOVE 'a"b' TO S-KID-WORD-TEXT(I, 2)
        MOVE 3 TO S-KID-WORD-LEN(I, 2)
    END-PERFORM
    MOVE 2 TO S-GRAND-COUNT(1)
    MOVE 0 TO S-GRAND-COUNT(2)
    MOVE 1 TO S-GRAND-COUNT(3)
    MOVE 2 TO S-KID-WORD-COUNT(1)
    MOVE 1 TO S-KID-WORD-COUNT(2)
    MOVE 0 TO S-KID-WORD-COUNT(3)
    MOVE "end" TO S-TAIL
    MOVE 3 TO S-TAIL-LEN
    SET NEC-TYPE-JSON TO TRUE
    CALL "nec-json-generate" USING S-SHAPE S-REC NEC-OUT
    GOBACK.
END PROGRAM test-shape2.

*> GET /big/{n}: n bytes of text
IDENTIFICATION DIVISION.
PROGRAM-ID. test-big.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 CHUNK                   PIC X(65536) VALUE ALL "necronomicon".
01 LEFT-N                  BINARY-LONG.
01 PART                    BINARY-LONG.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET NEC-TYPE-TEXT TO TRUE
    MOVE NEC-ARG-INT(1) TO LEFT-N
    PERFORM UNTIL LEFT-N <= 0
        MOVE 65536 TO PART
        IF LEFT-N < PART
            MOVE LEFT-N TO PART
        END-IF
        CALL "nec-write" USING NEC-CTX CHUNK PART
        SUBTRACT PART FROM LEFT-N
    END-PERFORM
    GOBACK.
END PROGRAM test-big.

*> hello's handlers, as in examples/hello
IDENTIFICATION DIVISION.
PROGRAM-ID. hello-root.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET NEC-TYPE-TEXT TO TRUE
    CALL "nec-write-text" USING NEC-CTX "Ph'nglui mglw'nafh Cthulhu R'lyeh wgah'nagl fhtagn."
    GOBACK.
END PROGRAM hello-root.

IDENTIFICATION DIVISION.
PROGRAM-ID. hello-sum.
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
END PROGRAM hello-sum.

IDENTIFICATION DIVISION.
PROGRAM-ID. hello-echo.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET ADDRESS OF NEC-BODY-BYTES TO NEC-BODY-PTR
    SET NEC-TYPE-OCTETS TO TRUE
    CALL "nec-write" USING NEC-CTX NEC-BODY-BYTES NEC-BODY-LEN
    GOBACK.
END PROGRAM hello-echo.

IDENTIFICATION DIVISION.
PROGRAM-ID. hello-wait.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    IF NEC-RESUMED
        SET NEC-TYPE-TEXT TO TRUE
        CALL "nec-write-num" USING NEC-CTX NEC-STATE
        GOBACK
    END-IF
    MOVE NEC-ARG-NUM(1) TO NEC-STATE
    CALL "nec-sleep" USING NEC-CTX NEC-ARG-NUM(1)
    GOBACK.
END PROGRAM hello-wait.

*> GET /decode/{text}: the parameter, percent-decoded; 400 when it cannot be
IDENTIFICATION DIVISION.
PROGRAM-ID. test-decode.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 OUT-TEXT                PIC X(4096).
01 OUT-LEN                 BINARY-LONG.
01 DECODED-OK              PIC X.
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    SET NEC-TYPE-OCTETS TO TRUE
    IF NEC-ARG-LEN(1) > 4096
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    CALL "nec-url-decode" USING NEC-REQ-BYTES(NEC-ARG-AT(1):) NEC-ARG-LEN(1) OUT-TEXT
        OUT-LEN DECODED-OK
    IF DECODED-OK = "N"
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    CALL "nec-write" USING NEC-CTX OUT-TEXT OUT-LEN
    GOBACK.
END PROGRAM test-decode.

*> GET /pairs?...: every query pair, decoded, a line each: [name]=[value], or
*> [name] for a pair with no "=", "!" for what does not decode or is over 4 KiB
IDENTIFICATION DIVISION.
PROGRAM-ID. test-pairs.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 POS                     BINARY-LONG.
01 FOUND                   PIC X.
01 NAME-AT                 BINARY-LONG.
01 NAME-LEN                BINARY-LONG.
01 VALUE-AT                BINARY-LONG.
01 VALUE-LEN               BINARY-LONG.
01 OUT-TEXT                PIC X(4096).
01 OUT-LEN                 BINARY-LONG.
01 DECODED-OK              PIC X.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    SET NEC-TYPE-TEXT TO TRUE
    MOVE ZERO TO POS
    PERFORM FOREVER
        CALL "nec-query-next" USING NEC-CTX POS FOUND NAME-AT NAME-LEN VALUE-AT VALUE-LEN
        IF FOUND = "N"
            EXIT PERFORM
        END-IF
        CALL "nec-write-text" USING NEC-CTX "["
        IF NAME-LEN > 4096
            MOVE "N" TO DECODED-OK
        ELSE
            CALL "nec-url-decode" USING NEC-REQ-BYTES(NAME-AT:) NAME-LEN OUT-TEXT OUT-LEN
                DECODED-OK
        END-IF
        IF DECODED-OK = "N"
            CALL "nec-write-text" USING NEC-CTX "!"
        ELSE
            CALL "nec-write" USING NEC-CTX OUT-TEXT OUT-LEN
        END-IF
        CALL "nec-write-text" USING NEC-CTX "]"
        IF VALUE-AT > 0
            CALL "nec-write-text" USING NEC-CTX "=["
            IF VALUE-LEN > 4096
                MOVE "N" TO DECODED-OK
            ELSE
                CALL "nec-url-decode" USING NEC-REQ-BYTES(VALUE-AT:) VALUE-LEN OUT-TEXT
                    OUT-LEN DECODED-OK
            END-IF
            IF DECODED-OK = "N"
                CALL "nec-write-text" USING NEC-CTX "!"
            ELSE
                CALL "nec-write" USING NEC-CTX OUT-TEXT OUT-LEN
            END-IF
            CALL "nec-write-text" USING NEC-CTX "]"
        END-IF
        CALL "nec-write-text" USING NEC-CTX X"0A"
    END-PERFORM
    GOBACK.
END PROGRAM test-pairs.

*> POST /form: a multipart/form-data body's parts, each as a line of its lengths -
*> name, file flag, filename, media type, data - and then those bytes; 415 or 400
*> with "error N" when nec-form-parse would not take the body
IDENTIFICATION DIVISION.
PROGRAM-ID. test-form.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 FORM-PARTS.
   COPY "nec-form.cpy".
01 PART-I                  BINARY-LONG.
01 ONE                     BINARY-LONG VALUE 1.
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
01 STATUS-415              BINARY-SHORT UNSIGNED VALUE 415.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET NEC-TYPE-OCTETS TO TRUE
    CALL "nec-form-parse" USING NEC-CTX FORM-PARTS
    IF NF-ERROR NOT = 0
        IF NF-ERROR = 1
            MOVE STATUS-415 TO NEC-STATUS
        ELSE
            MOVE STATUS-400 TO NEC-STATUS
        END-IF
        CALL "nec-write-text" USING NEC-CTX "error "
        CALL "nec-write-int" USING NEC-CTX NF-ERROR
        GOBACK
    END-IF
    SET ADDRESS OF NEC-BODY-BYTES TO NEC-BODY-PTR
    PERFORM VARYING PART-I FROM 1 BY 1 UNTIL PART-I > NF-PART-COUNT
        CALL "nec-write-int" USING NEC-CTX NF-NAME-LEN(PART-I)
        CALL "nec-write-text" USING NEC-CTX " "
        CALL "nec-write" USING NEC-CTX NF-FILE-FLAG(PART-I) ONE
        CALL "nec-write-text" USING NEC-CTX " "
        CALL "nec-write-int" USING NEC-CTX NF-FILENAME-LEN(PART-I)
        CALL "nec-write-text" USING NEC-CTX " "
        CALL "nec-write-int" USING NEC-CTX NF-TYPE-LEN(PART-I)
        CALL "nec-write-text" USING NEC-CTX " "
        CALL "nec-write-int" USING NEC-CTX NF-DATA-LEN(PART-I)
        CALL "nec-write-text" USING NEC-CTX X"0A"
        IF NF-NAME-LEN(PART-I) > 0
            CALL "nec-write" USING NEC-CTX NEC-BODY-BYTES(NF-NAME-AT(PART-I):)
                NF-NAME-LEN(PART-I)
        END-IF
        IF NF-FILENAME-LEN(PART-I) > 0
            CALL "nec-write" USING NEC-CTX NEC-BODY-BYTES(NF-FILENAME-AT(PART-I):)
                NF-FILENAME-LEN(PART-I)
        END-IF
        IF NF-TYPE-LEN(PART-I) > 0
            CALL "nec-write" USING NEC-CTX NEC-BODY-BYTES(NF-TYPE-AT(PART-I):)
                NF-TYPE-LEN(PART-I)
        END-IF
        IF NF-DATA-LEN(PART-I) > 0
            CALL "nec-write" USING NEC-CTX NEC-BODY-BYTES(NF-DATA-AT(PART-I):)
                NF-DATA-LEN(PART-I)
        END-IF
    END-PERFORM
    GOBACK.
END PROGRAM test-form.

*> GET /decode-here/{text}: the parameter decoded in place, one length field as
*> both len and out-len; 400 when it cannot be
IDENTIFICATION DIVISION.
PROGRAM-ID. test-decode-here.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 TEXT-BUF                PIC X(4096).
01 TEXT-LEN                BINARY-LONG.
01 DECODED-OK              PIC X.
01 STATUS-400              BINARY-SHORT UNSIGNED VALUE 400.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    SET NEC-TYPE-OCTETS TO TRUE
    IF NEC-ARG-LEN(1) > 4096
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    MOVE NEC-ARG-LEN(1) TO TEXT-LEN
    MOVE NEC-REQ-BYTES(NEC-ARG-AT(1):TEXT-LEN) TO TEXT-BUF(1:TEXT-LEN)
    CALL "nec-url-decode" USING TEXT-BUF TEXT-LEN TEXT-BUF TEXT-LEN DECODED-OK
    IF DECODED-OK = "N"
        MOVE STATUS-400 TO NEC-STATUS
        GOBACK
    END-IF
    CALL "nec-write" USING NEC-CTX TEXT-BUF TEXT-LEN
    GOBACK.
END PROGRAM test-decode-here.
