>>SOURCE FORMAT FREE
*> nec-setup - what an application calls before nec-run, with literals of any
*> length: the routes, the middlewares, the TLS port. The text is passed on to
*> the server in fields of a fixed size.

*> nec-route method pattern handler: method is GET, HEAD, POST, PUT, DELETE,
*> PATCH, OPTIONS or *; pattern is a path with {params}, then the ?names of the
*> query parameters to bind, & between them; handler is the name of a program
*> called with NEC-CTX.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-route.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 METHOD-COPY             PIC X(16).
01 PATTERN-COPY            PIC X(512).
01 PATTERN-LEN             BINARY-LONG.
01 HANDLER-COPY            PIC X(64).
LINKAGE SECTION.
01 R-METHOD                PIC X ANY LENGTH.
01 R-PATTERN               PIC X ANY LENGTH.
01 R-HANDLER               PIC X ANY LENGTH.
PROCEDURE DIVISION USING R-METHOD R-PATTERN R-HANDLER.
    MOVE FUNCTION LENGTH(R-PATTERN) TO PATTERN-LEN
    IF PATTERN-LEN > 512 OR FUNCTION LENGTH(R-HANDLER) > 64
       OR FUNCTION LENGTH(R-METHOD) > 16
        DISPLAY "necronomicon: a route's pattern is over 512 bytes, or its handler's "
                "name over 64" UPON SYSERR
        STOP RUN
    END-IF
    MOVE SPACES TO METHOD-COPY PATTERN-COPY HANDLER-COPY
    MOVE R-METHOD TO METHOD-COPY
    MOVE R-PATTERN TO PATTERN-COPY
    MOVE R-HANDLER TO HANDLER-COPY
    CALL "nec-core-route" USING METHOD-COPY PATTERN-COPY PATTERN-LEN HANDLER-COPY
    GOBACK.
END PROGRAM nec-route.

*> nec-use handler: a program called with NEC-CTX before every route. One that
*> answers sets NEC-ANSWERED, and no route runs.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-use.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 HANDLER-COPY            PIC X(64).
LINKAGE SECTION.
01 U-HANDLER               PIC X ANY LENGTH.
PROCEDURE DIVISION USING U-HANDLER.
    MOVE SPACES TO HANDLER-COPY
    MOVE U-HANDLER TO HANDLER-COPY
    CALL "nec-core-use" USING HANDLER-COPY
    GOBACK.
END PROGRAM nec-use.

*> nec-listen-tls port cert key: HTTP/1.1 over TLS on a port of its own, with a
*> PEM certificate chain and its key, by path.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-listen-tls.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 CERT-COPY               PIC X(512).
01 KEY-COPY                PIC X(512).
01 PATH-LEN                BINARY-LONG.
LINKAGE SECTION.
01 T-PORT                  BINARY-LONG.
01 T-CERT                  PIC X ANY LENGTH.
01 T-KEY                   PIC X ANY LENGTH.
PROCEDURE DIVISION USING T-PORT T-CERT T-KEY.
    IF FUNCTION LENGTH(T-CERT) > 511 OR FUNCTION LENGTH(T-KEY) > 511
        DISPLAY "necronomicon: a TLS path is over 511 bytes" UPON SYSERR
        STOP RUN
    END-IF
    MOVE LOW-VALUES TO CERT-COPY KEY-COPY
    MOVE FUNCTION LENGTH(FUNCTION TRIM(T-CERT TRAILING)) TO PATH-LEN
    MOVE T-CERT(1:PATH-LEN) TO CERT-COPY(1:PATH-LEN)
    MOVE FUNCTION LENGTH(FUNCTION TRIM(T-KEY TRAILING)) TO PATH-LEN
    MOVE T-KEY(1:PATH-LEN) TO KEY-COPY(1:PATH-LEN)
    CALL "nec-core-tls" USING T-PORT CERT-COPY KEY-COPY
    GOBACK.
END PROGRAM nec-listen-tls.
