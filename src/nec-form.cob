>>SOURCE FORMAT FREE
*> nec-form - a multipart/form-data body (RFC 7578, framed as RFC 2046 has it):
*> its parts, each one's name, filename, media type and bytes.
*>
*>   nec-form-parse ctx form
*>
*> form is an 01 of the caller's own with COPY "nec-form.cpy". The request's
*> Content-Type must be multipart/form-data, in any case, with a boundary of 1 to
*> 70 bytes, a token or quoted. The body is a preamble, if any, a delimiter line,
*> then for each part its header lines, an empty line and its bytes up to the next
*> delimiter, and the closing delimiter, after which anything is ignored: lines
*> end in CR LF, as RFC 2046 says. Every part has a Content-Disposition of
*> form-data with a name, and a filename when it is a file.
*>
*> No quoted string is unescaped. Browsers write a name's or filename's " as %22
*> and leave \ as it is; Go and curl --form-escape write \" instead. So a quote
*> ends the value unless a \ comes before it and something other than spaces, a
*> ";" or the end comes after it. A filename* parameter is passed over.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-form-parse.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 CT-AT                   BINARY-LONG.
01 CT-LEN                  BINARY-LONG.
01 SCAN-END                BINARY-LONG.   *> one past what NEXT-PARAM may read
01 P                       BINARY-LONG.
01 Q                       BINARY-LONG.
01 E                       BINARY-LONG.
01 C                       BINARY-LONG.
01 L                       BINARY-LONG.
01 N                       BINARY-LONG.
01 BODY-LEN                BINARY-LONG.
01 LAST-PAIR               BINARY-LONG.   *> the last byte two bytes can start at
01 WORD                    PIC X(32).     *> a name, lowercased, to compare
01 WORD-LEN                BINARY-LONG.
01 PARAM-STATUS            BINARY-LONG.   *> 0 a parameter, 1 none left, 2 malformed
01 PARAM-NAME-AT           BINARY-LONG.
01 PARAM-NAME-LEN          BINARY-LONG.
01 PARAM-VALUE-AT          BINARY-LONG.
01 PARAM-VALUE-LEN         BINARY-LONG.
01 BOUNDARY-SEEN           PIC X.
01 BOUNDARY-AT             BINARY-LONG.
01 BOUNDARY-LEN            BINARY-LONG.
01 DELIM                   PIC X(74).     *> CR LF "--" boundary
01 DELIM-LEN               BINARY-LONG.
01 DASH-LEN                BINARY-LONG.   *> "--" boundary, as a delimiter line opens
01 SEARCH-FROM             BINARY-LONG.
01 Z                       BINARY-LONG.
01 QUOTE-CLOSED            PIC X.
01 FOUND-AT                BINARY-LONG.
01 AFTER-AT                BINARY-LONG.
01 HAY-LEN                 BINARY-LONG.
01 HAY-PTR                 USAGE POINTER.
01 FOUND-PTR               USAGE POINTER.
01 FOUND-NUM REDEFINES FOUND-PTR BINARY-DOUBLE UNSIGNED.
01 BASE-PTR                USAGE POINTER.
01 BASE-NUM REDEFINES BASE-PTR BINARY-DOUBLE UNSIGNED.
01 DISTANCE                BINARY-DOUBLE UNSIGNED.
01 DISPOSITION-SEEN        PIC X.
01 NAME-SEEN               PIC X.
01 CRLF                    PIC XX VALUE X"0D0A".
01 UPPER-LETTERS           PIC X(26) VALUE "ABCDEFGHIJKLMNOPQRSTUVWXYZ".
01 LOWER-LETTERS           PIC X(26) VALUE "abcdefghijklmnopqrstuvwxyz".
LINKAGE SECTION.
COPY "necronomicon.cpy".
01 F-FORM.
   COPY "nec-form.cpy".
01 SCAN-BYTES              PIC X(268435456).
PROCEDURE DIVISION USING NEC-CTX F-FORM.
FORM-MAIN.
    MOVE ZERO TO NF-ERROR NF-PART-COUNT
    PERFORM READ-CONTENT-TYPE
    IF NF-ERROR = 0
        PERFORM READ-BODY
    END-IF
    IF NF-ERROR NOT = 0
        MOVE ZERO TO NF-PART-COUNT
    END-IF
    GOBACK.

READ-CONTENT-TYPE.
    *> multipart/form-data, in any case, and its boundary parameter
    CALL "nec-find-header" USING NEC-CTX "content-type" CT-AT CT-LEN
    IF CT-LEN = 0
        MOVE 1 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    SET ADDRESS OF SCAN-BYTES TO NEC-REQ-PTR
    MOVE CT-AT TO P
    MOVE CT-AT TO SCAN-END
    ADD CT-LEN TO SCAN-END
    PERFORM SKIP-SPACES
    MOVE P TO Q
    PERFORM UNTIL Q >= SCAN-END OR SCAN-BYTES(Q:1) = ";" OR SCAN-BYTES(Q:1) = " "
               OR SCAN-BYTES(Q:1) = X"09"
        ADD 1 TO Q
    END-PERFORM
    MOVE Q TO WORD-LEN
    SUBTRACT P FROM WORD-LEN
    IF WORD-LEN NOT = 19
        MOVE 1 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    MOVE SCAN-BYTES(P:19) TO WORD
    INSPECT WORD CONVERTING UPPER-LETTERS TO LOWER-LETTERS
    IF WORD NOT = "multipart/form-data"
        MOVE 1 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    MOVE Q TO P
    MOVE "N" TO BOUNDARY-SEEN
    PERFORM FOREVER
        PERFORM NEXT-PARAM
        IF PARAM-STATUS = 1
            EXIT PERFORM
        END-IF
        IF PARAM-STATUS = 2
            MOVE 2 TO NF-ERROR
            EXIT PARAGRAPH
        END-IF
        IF PARAM-NAME-LEN = 8
            MOVE SCAN-BYTES(PARAM-NAME-AT:8) TO WORD
            INSPECT WORD CONVERTING UPPER-LETTERS TO LOWER-LETTERS
            IF WORD = "boundary"
                IF BOUNDARY-SEEN = "Y"
                    MOVE 2 TO NF-ERROR          *> two boundaries: which one?
                    EXIT PARAGRAPH
                END-IF
                MOVE "Y" TO BOUNDARY-SEEN
                MOVE PARAM-VALUE-AT TO BOUNDARY-AT
                MOVE PARAM-VALUE-LEN TO BOUNDARY-LEN
            END-IF
        END-IF
    END-PERFORM
    IF BOUNDARY-SEEN = "N" OR BOUNDARY-LEN < 1 OR BOUNDARY-LEN > 70
        MOVE 2 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    MOVE CRLF TO DELIM(1:2)
    MOVE "--" TO DELIM(3:2)
    MOVE SCAN-BYTES(BOUNDARY-AT:BOUNDARY-LEN) TO DELIM(5:BOUNDARY-LEN)
    MOVE BOUNDARY-LEN TO DASH-LEN
    ADD 2 TO DASH-LEN
    MOVE DASH-LEN TO DELIM-LEN
    ADD 2 TO DELIM-LEN.

READ-BODY.
    *> the parts, delimiter by delimiter
    MOVE NEC-BODY-LEN TO BODY-LEN
    IF BODY-LEN <= 0
        MOVE 3 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    SET ADDRESS OF SCAN-BYTES TO NEC-BODY-PTR
    SET BASE-PTR TO NEC-BODY-PTR
    MOVE BODY-LEN TO LAST-PAIR
    SUBTRACT 1 FROM LAST-PAIR
    *> the first delimiter may open the body, with no line end before it;
    *> anything before it is a preamble, passed over
    IF BODY-LEN >= DASH-LEN AND SCAN-BYTES(1:DASH-LEN) = DELIM(3:DASH-LEN)
        MOVE 1 TO P
    ELSE
        MOVE 1 TO SEARCH-FROM
        PERFORM FIND-DELIM
        IF FOUND-AT = 0
            MOVE 3 TO NF-ERROR
            EXIT PARAGRAPH
        END-IF
        MOVE FOUND-AT TO P
        ADD 2 TO P
    END-IF
    PERFORM FOREVER
        *> P is on a delimiter's "--": "--" after the boundary closes the body,
        *> spaces or tabs and a line end open the next part
        MOVE P TO Q
        ADD DASH-LEN TO Q
        IF Q <= LAST-PAIR AND SCAN-BYTES(Q:2) = "--"
            EXIT PERFORM
        END-IF
        PERFORM UNTIL Q > BODY-LEN
                   OR (SCAN-BYTES(Q:1) NOT = " " AND SCAN-BYTES(Q:1) NOT = X"09")
            ADD 1 TO Q
        END-PERFORM
        IF Q > LAST-PAIR
            MOVE 3 TO NF-ERROR
            EXIT PARAGRAPH
        END-IF
        IF SCAN-BYTES(Q:2) NOT = CRLF
            MOVE 3 TO NF-ERROR
            EXIT PARAGRAPH
        END-IF
        ADD 2 TO Q
        IF NF-PART-COUNT = 256
            MOVE 4 TO NF-ERROR
            EXIT PARAGRAPH
        END-IF
        ADD 1 TO NF-PART-COUNT
        MOVE NF-PART-COUNT TO N
        MOVE ZERO TO NF-NAME-AT(N) NF-NAME-LEN(N) NF-FILENAME-AT(N) NF-FILENAME-LEN(N)
            NF-TYPE-AT(N) NF-TYPE-LEN(N) NF-DATA-AT(N) NF-DATA-LEN(N)
        MOVE "N" TO NF-FILE-FLAG(N)
        PERFORM READ-PART-HEADERS
        IF NF-ERROR NOT = 0
            EXIT PARAGRAPH
        END-IF
        *> its bytes run to the next delimiter. A part with no bytes may end with
        *> its headers, RFC 2046's body-part: the line end that looked like the
        *> empty line after them is then the delimiter's own
        MOVE Q TO SEARCH-FROM
        SUBTRACT 2 FROM SEARCH-FROM
        PERFORM FIND-DELIM
        IF FOUND-AT = 0
            MOVE 3 TO NF-ERROR
            EXIT PARAGRAPH
        END-IF
        MOVE Q TO NF-DATA-AT(N)
        IF FOUND-AT < Q
            MOVE ZERO TO NF-DATA-LEN(N)
        ELSE
            MOVE FOUND-AT TO NF-DATA-LEN(N)
            SUBTRACT Q FROM NF-DATA-LEN(N)
        END-IF
        MOVE FOUND-AT TO P
        ADD 2 TO P
    END-PERFORM.

READ-PART-HEADERS.
    *> header lines from Q to the empty one; Q is left on the part's first byte
    MOVE "N" TO DISPOSITION-SEEN NAME-SEEN
    PERFORM FOREVER
        IF Q <= LAST-PAIR AND SCAN-BYTES(Q:2) = CRLF
            ADD 2 TO Q
            EXIT PERFORM
        END-IF
        MOVE Q TO E
        PERFORM UNTIL E > LAST-PAIR
            IF SCAN-BYTES(E:2) = CRLF
                EXIT PERFORM
            END-IF
            ADD 1 TO E
        END-PERFORM
        IF E > LAST-PAIR
            MOVE 3 TO NF-ERROR                  *> the headers never end
            EXIT PARAGRAPH
        END-IF
        MOVE Q TO C
        PERFORM UNTIL C >= E OR SCAN-BYTES(C:1) = ":"
            ADD 1 TO C
        END-PERFORM
        IF C >= E
            MOVE 3 TO NF-ERROR                  *> a line that is no header
            EXIT PARAGRAPH
        END-IF
        MOVE C TO WORD-LEN
        SUBTRACT Q FROM WORD-LEN
        *> the value: after the colon, without spaces or tabs at either end
        MOVE C TO P
        ADD 1 TO P
        MOVE E TO SCAN-END
        PERFORM SKIP-SPACES
        PERFORM UNTIL SCAN-END <= P
            IF SCAN-BYTES(SCAN-END - 1:1) NOT = " " AND SCAN-BYTES(SCAN-END - 1:1) NOT = X"09"
                EXIT PERFORM
            END-IF
            SUBTRACT 1 FROM SCAN-END
        END-PERFORM
        IF WORD-LEN = 19 OR WORD-LEN = 12
            MOVE SCAN-BYTES(Q:WORD-LEN) TO WORD
            INSPECT WORD CONVERTING UPPER-LETTERS TO LOWER-LETTERS
            EVALUATE WORD
                WHEN "content-disposition"
                    PERFORM READ-DISPOSITION
                    IF NF-ERROR NOT = 0
                        EXIT PARAGRAPH
                    END-IF
                WHEN "content-type"
                    MOVE P TO NF-TYPE-AT(N)
                    MOVE SCAN-END TO NF-TYPE-LEN(N)
                    SUBTRACT P FROM NF-TYPE-LEN(N)
            END-EVALUATE
        END-IF
        MOVE E TO Q
        ADD 2 TO Q
    END-PERFORM
    IF NAME-SEEN = "N"
        MOVE 3 TO NF-ERROR                      *> no form-data name: not a form's part
    END-IF.

READ-DISPOSITION.
    *> form-data; name="..."; filename="..." - other parameters are passed over
    IF DISPOSITION-SEEN = "Y"
        MOVE 3 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    MOVE "Y" TO DISPOSITION-SEEN
    MOVE P TO L
    PERFORM UNTIL L >= SCAN-END OR SCAN-BYTES(L:1) = ";" OR SCAN-BYTES(L:1) = " "
               OR SCAN-BYTES(L:1) = X"09"
        ADD 1 TO L
    END-PERFORM
    MOVE L TO WORD-LEN
    SUBTRACT P FROM WORD-LEN
    IF WORD-LEN NOT = 9
        MOVE 3 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    MOVE SCAN-BYTES(P:9) TO WORD
    INSPECT WORD CONVERTING UPPER-LETTERS TO LOWER-LETTERS
    IF WORD NOT = "form-data"
        MOVE 3 TO NF-ERROR
        EXIT PARAGRAPH
    END-IF
    MOVE L TO P
    PERFORM FOREVER
        PERFORM NEXT-PARAM
        IF PARAM-STATUS = 1
            EXIT PERFORM
        END-IF
        IF PARAM-STATUS = 2
            MOVE 3 TO NF-ERROR
            EXIT PARAGRAPH
        END-IF
        IF PARAM-NAME-LEN = 4 OR PARAM-NAME-LEN = 8
            MOVE SCAN-BYTES(PARAM-NAME-AT:PARAM-NAME-LEN) TO WORD
            INSPECT WORD CONVERTING UPPER-LETTERS TO LOWER-LETTERS
            EVALUATE WORD
                WHEN "name"
                    IF NAME-SEEN = "Y"
                        MOVE 3 TO NF-ERROR      *> two names: which one?
                        EXIT PARAGRAPH
                    END-IF
                    MOVE "Y" TO NAME-SEEN
                    MOVE PARAM-VALUE-AT TO NF-NAME-AT(N)
                    MOVE PARAM-VALUE-LEN TO NF-NAME-LEN(N)
                WHEN "filename"
                    IF NF-FILE(N)
                        MOVE 3 TO NF-ERROR
                        EXIT PARAGRAPH
                    END-IF
                    SET NF-FILE(N) TO TRUE
                    MOVE PARAM-VALUE-AT TO NF-FILENAME-AT(N)
                    MOVE PARAM-VALUE-LEN TO NF-FILENAME-LEN(N)
            END-EVALUATE
        END-IF
    END-PERFORM.

NEXT-PARAM.
    *> SCAN-BYTES from P, before SCAN-END: the next "; name=value", the value a
    *> token or a quoted string, given without its quotes. Empty parameters, as in
    *> ";;", are passed over. PARAM-STATUS 0 for one, 1 when there is none left, 2
    *> for anything else.
    PERFORM SKIP-SPACES
    IF P >= SCAN-END
        MOVE 1 TO PARAM-STATUS
        EXIT PARAGRAPH
    END-IF
    IF SCAN-BYTES(P:1) NOT = ";"
        MOVE 2 TO PARAM-STATUS
        EXIT PARAGRAPH
    END-IF
    PERFORM UNTIL P >= SCAN-END
        IF SCAN-BYTES(P:1) NOT = ";" AND SCAN-BYTES(P:1) NOT = " "
           AND SCAN-BYTES(P:1) NOT = X"09"
            EXIT PERFORM
        END-IF
        ADD 1 TO P
    END-PERFORM
    IF P >= SCAN-END
        MOVE 1 TO PARAM-STATUS                  *> a ";" ends the list
        EXIT PARAGRAPH
    END-IF
    MOVE P TO PARAM-NAME-AT
    PERFORM UNTIL P >= SCAN-END OR SCAN-BYTES(P:1) = "=" OR SCAN-BYTES(P:1) = ";"
               OR SCAN-BYTES(P:1) = " " OR SCAN-BYTES(P:1) = X"09" OR SCAN-BYTES(P:1) = '"'
        ADD 1 TO P
    END-PERFORM
    MOVE P TO PARAM-NAME-LEN
    SUBTRACT PARAM-NAME-AT FROM PARAM-NAME-LEN
    IF PARAM-NAME-LEN = 0 OR P >= SCAN-END
        MOVE 2 TO PARAM-STATUS
        EXIT PARAGRAPH
    END-IF
    IF SCAN-BYTES(P:1) NOT = "="
        MOVE 2 TO PARAM-STATUS
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO P
    IF P < SCAN-END AND SCAN-BYTES(P:1) = '"'
        ADD 1 TO P
        MOVE P TO PARAM-VALUE-AT
        MOVE "N" TO QUOTE-CLOSED
        PERFORM UNTIL QUOTE-CLOSED = "Y"
            PERFORM UNTIL P >= SCAN-END OR SCAN-BYTES(P:1) = '"'
                ADD 1 TO P
            END-PERFORM
            IF P >= SCAN-END
                MOVE 2 TO PARAM-STATUS          *> the quote never closes
                EXIT PARAGRAPH
            END-IF
            MOVE "Y" TO QUOTE-CLOSED
            IF P > PARAM-VALUE-AT
                IF SCAN-BYTES(P - 1:1) = "\"
                    *> \" then more of the value: an escaped quote, Go's way
                    MOVE P TO Z
                    ADD 1 TO Z
                    PERFORM UNTIL Z >= SCAN-END
                        IF SCAN-BYTES(Z:1) NOT = " " AND SCAN-BYTES(Z:1) NOT = X"09"
                            EXIT PERFORM
                        END-IF
                        ADD 1 TO Z
                    END-PERFORM
                    IF Z < SCAN-END
                        IF SCAN-BYTES(Z:1) NOT = ";"
                            MOVE "N" TO QUOTE-CLOSED
                            ADD 1 TO P
                        END-IF
                    END-IF
                END-IF
            END-IF
        END-PERFORM
        MOVE P TO PARAM-VALUE-LEN
        SUBTRACT PARAM-VALUE-AT FROM PARAM-VALUE-LEN
        ADD 1 TO P
    ELSE
        MOVE P TO PARAM-VALUE-AT
        PERFORM UNTIL P >= SCAN-END OR SCAN-BYTES(P:1) = ";" OR SCAN-BYTES(P:1) = " "
                   OR SCAN-BYTES(P:1) = X"09"
            ADD 1 TO P
        END-PERFORM
        MOVE P TO PARAM-VALUE-LEN
        SUBTRACT PARAM-VALUE-AT FROM PARAM-VALUE-LEN
    END-IF
    MOVE 0 TO PARAM-STATUS.

SKIP-SPACES.
    PERFORM UNTIL P >= SCAN-END
        IF SCAN-BYTES(P:1) NOT = " " AND SCAN-BYTES(P:1) NOT = X"09"
            EXIT PERFORM
        END-IF
        ADD 1 TO P
    END-PERFORM.

FIND-DELIM.
    *> the first delimiter at or after SEARCH-FROM: CR LF "--" boundary, found by
    *> memmem, then "--" or spaces and a line end; FOUND-AT is on its CR, 0 when
    *> there is none. The same bytes followed by anything else are a part's data.
    PERFORM FOREVER
        MOVE ZERO TO FOUND-AT
        MOVE BODY-LEN TO HAY-LEN
        SUBTRACT SEARCH-FROM FROM HAY-LEN
        ADD 1 TO HAY-LEN
        IF HAY-LEN < DELIM-LEN
            EXIT PARAGRAPH
        END-IF
        MOVE SEARCH-FROM TO L
        SUBTRACT 1 FROM L
        SET HAY-PTR TO NEC-BODY-PTR
        SET HAY-PTR UP BY L
        CALL "memmem" USING BY VALUE HAY-PTR BY VALUE HAY-LEN BY REFERENCE DELIM
            BY VALUE DELIM-LEN RETURNING FOUND-PTR
        IF FOUND-NUM = 0                        *> NULL: cobc compares a POINTER to
            EXIT PARAGRAPH                      *> NULL by its low 32 bits only
        END-IF
        MOVE FOUND-NUM TO DISTANCE
        SUBTRACT BASE-NUM FROM DISTANCE
        MOVE DISTANCE TO FOUND-AT
        ADD 1 TO FOUND-AT
        MOVE FOUND-AT TO AFTER-AT
        ADD DELIM-LEN TO AFTER-AT
        IF AFTER-AT <= LAST-PAIR AND SCAN-BYTES(AFTER-AT:2) = "--"
            EXIT PARAGRAPH
        END-IF
        PERFORM UNTIL AFTER-AT > BODY-LEN
            IF SCAN-BYTES(AFTER-AT:1) NOT = " " AND SCAN-BYTES(AFTER-AT:1) NOT = X"09"
                EXIT PERFORM
            END-IF
            ADD 1 TO AFTER-AT
        END-PERFORM
        IF AFTER-AT <= LAST-PAIR AND SCAN-BYTES(AFTER-AT:2) = CRLF
            EXIT PARAGRAPH
        END-IF
        MOVE FOUND-AT TO SEARCH-FROM
        ADD 1 TO SEARCH-FROM
    END-PERFORM.

END PROGRAM nec-form-parse.
