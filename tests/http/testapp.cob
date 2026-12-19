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
