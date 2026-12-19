>>SOURCE FORMAT FREE
*> hello - Necronomicon's smallest application: a greeting, a sum of query
*> parameters, an echo, and an answer that waits.
IDENTIFICATION DIVISION.
PROGRAM-ID. hello.
PROCEDURE DIVISION.
    CALL "nec-route" USING "GET"  "/"               "hello-root"
    CALL "nec-route" USING "GET"  "/sum?a&b"        "hello-sum"
    CALL "nec-route" USING "POST" "/echo"           "hello-echo"
    CALL "nec-route" USING "GET"  "/wait/{ms}"      "hello-wait"
    CALL "nec-run"
    STOP RUN.
END PROGRAM hello.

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
01 TOTAL BINARY-DOUBLE.
LINKAGE SECTION.
COPY "necronomicon.cpy".
PROCEDURE DIVISION USING NEC-CTX.
    MOVE NEC-ARG-NUM(1) TO TOTAL
    ADD NEC-ARG-NUM(2) TO TOTAL
    SET NEC-TYPE-TEXT TO TRUE
    CALL "nec-write-num" USING NEC-CTX TOTAL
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
