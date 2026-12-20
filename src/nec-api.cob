>>SOURCE FORMAT FREE
*> nec-api - what a handler calls: add to the body, a number, a header; read a
*> number from bytes, a request's header; answer later.
*>
*> -int numbers are BINARY-LONG, -num ones and milliseconds BINARY-DOUBLE, lengths
*> BINARY-LONG; all passed BY REFERENCE, the COBOL default.

*> nec-write ctx data len: len bytes of data to the end of the body.
*> nec-write-int ctx int: int, a BINARY-LONG, in decimal, to the body.
*> nec-write-num ctx num: num, a BINARY-DOUBLE, in decimal, to the body.
*>
*> Programs called for every request use no COMPUTE, MULTIPLY, DIVIDE or GIVING:
*> a program that does, anywhere, allocates GMP numbers on every call.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-write.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 CALL-RESULT             USAGE POINTER.
01 NEED                    BINARY-LONG.
01 NEW-CAP                 BINARY-LONG.
01 ADD-PTR                 USAGE POINTER.
01 ADD-LEN                 BINARY-LONG.
01 N                       BINARY-DOUBLE.
01 N-PARTS REDEFINES N.
   05 N-LOW                BINARY-LONG.     *> N itself, when 0 <= N < 2^31
   05 FILLER               BINARY-LONG.
01 N-ABS                   BINARY-DOUBLE.
01 TEXT-BUF                PIC X(24).
01 T                       BINARY-LONG.
01 DIGIT                   BINARY-LONG.
01 POWER-I                 BINARY-LONG.
01 ONE                     BINARY-LONG VALUE 1.
01 SIZE-4096               BINARY-LONG VALUE 4096.
01 STATUS-500              BINARY-SHORT UNSIGNED VALUE 500.
01 STARTED                 PIC X.
01 DIGIT-CHARS             PIC X(10) VALUE "0123456789".
01 QUAD-TABLE.
   05 QUAD                 PIC X(4) OCCURS 10000.
01 SET-UP-DONE             PIC X VALUE "N".
01 ND                      BINARY-LONG.
01 ONE-L                   BINARY-LONG VALUE 1.
01 TWO-L                   BINARY-LONG VALUE 2.
01 THREE-L                 BINARY-LONG VALUE 3.
01 FOUR-L                  BINARY-LONG VALUE 4.
01 D1                      BINARY-LONG.
01 D2                      BINARY-LONG.
01 D3                      BINARY-LONG.
01 D4                      BINARY-LONG.
01 POWERS-LIST.
   05 FILLER BINARY-DOUBLE VALUE 1000000000000000000.
   05 FILLER BINARY-DOUBLE VALUE 100000000000000000.
   05 FILLER BINARY-DOUBLE VALUE 10000000000000000.
   05 FILLER BINARY-DOUBLE VALUE 1000000000000000.
   05 FILLER BINARY-DOUBLE VALUE 100000000000000.
   05 FILLER BINARY-DOUBLE VALUE 10000000000000.
   05 FILLER BINARY-DOUBLE VALUE 1000000000000.
   05 FILLER BINARY-DOUBLE VALUE 100000000000.
   05 FILLER BINARY-DOUBLE VALUE 10000000000.
   05 FILLER BINARY-DOUBLE VALUE 1000000000.
   05 FILLER BINARY-DOUBLE VALUE 100000000.
   05 FILLER BINARY-DOUBLE VALUE 10000000.
   05 FILLER BINARY-DOUBLE VALUE 1000000.
   05 FILLER BINARY-DOUBLE VALUE 100000.
   05 FILLER BINARY-DOUBLE VALUE 10000.
   05 FILLER BINARY-DOUBLE VALUE 1000.
   05 FILLER BINARY-DOUBLE VALUE 100.
   05 FILLER BINARY-DOUBLE VALUE 10.
   05 FILLER BINARY-DOUBLE VALUE 1.
01 POWERS REDEFINES POWERS-LIST.
   05 POWER                BINARY-DOUBLE OCCURS 19.
01 POWERS32-LIST.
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
01 POWERS32 REDEFINES POWERS32-LIST.
   05 POWER32              BINARY-LONG OCCURS 10.
LINKAGE SECTION.
COPY "necronomicon.cpy".
01 W-DATA                  PIC X(268435456).
01 W-LEN                   BINARY-LONG.
01 W-NUM                   BINARY-DOUBLE.
01 W-INT                   BINARY-LONG.
01 SINK-BYTES              PIC X(268435456).
01 ADD-BYTES               PIC X(268435456).
PROCEDURE DIVISION USING NEC-CTX W-DATA W-LEN.
    SET ADD-PTR TO ADDRESS OF W-DATA
    MOVE W-LEN TO ADD-LEN
    PERFORM ADD-BYTES-TO-BODY
    GOBACK.

ENTRY "nec-write-int" USING NEC-CTX W-INT.
    MOVE ZERO TO N
    ADD W-INT TO N
    PERFORM WRITE-N
    GOBACK.

ENTRY "nec-write-num" USING NEC-CTX W-NUM.
    MOVE W-NUM TO N
    PERFORM WRITE-N
    GOBACK.

WRITE-N.
    MOVE ZERO TO T
    IF SET-UP-DONE NOT = "Y"
        PERFORM SET-UP-QUAD
    END-IF
    IF N >= 0 AND N < 10000
        MOVE NS-LEN OF NEC-OUT TO NEED
        ADD 16 TO NEED
        IF NEED > NS-CAP OF NEC-OUT
            PERFORM GROW-BODY
            IF NEED > NS-CAP OF NEC-OUT
                EXIT PARAGRAPH
            END-IF
        END-IF
        SET ADDRESS OF SINK-BYTES TO NS-PTR OF NEC-OUT
        EVALUATE TRUE
            WHEN N-LOW < 10   MOVE ONE-L TO ND
            WHEN N-LOW < 100  MOVE TWO-L TO ND
            WHEN N-LOW < 1000 MOVE THREE-L TO ND
            WHEN OTHER        MOVE FOUR-L TO ND
        END-EVALUATE
        MOVE QUAD(N-LOW + 1)(5 - ND:ND) TO SINK-BYTES(NS-LEN OF NEC-OUT + 1:ND)
        ADD ND TO NS-LEN OF NEC-OUT
        EXIT PARAGRAPH
    END-IF
    IF N >= 0 AND N < 2147483648
        *> the usual: 32 bits, where SUBTRACT is plain C, written straight into the
        *> body from the number's highest power of ten down
        MOVE NS-LEN OF NEC-OUT TO NEED
        ADD 16 TO NEED
        IF NEED > NS-CAP OF NEC-OUT
            PERFORM GROW-BODY
            IF NEED > NS-CAP OF NEC-OUT
                EXIT PARAGRAPH
            END-IF
        END-IF
        SET ADDRESS OF SINK-BYTES TO NS-PTR OF NEC-OUT
        MOVE NS-LEN OF NEC-OUT TO T
        ADD 1 TO T
        MOVE ZERO TO POWER-I
        EVALUATE TRUE
            WHEN N-LOW < 10         ADD 10 TO POWER-I
            WHEN N-LOW < 100        ADD 9 TO POWER-I
            WHEN N-LOW < 1000       ADD 8 TO POWER-I
            WHEN N-LOW < 10000      ADD 7 TO POWER-I
            WHEN N-LOW < 100000     ADD 6 TO POWER-I
            WHEN N-LOW < 1000000    ADD 5 TO POWER-I
            WHEN N-LOW < 10000000   ADD 4 TO POWER-I
            WHEN N-LOW < 100000000  ADD 3 TO POWER-I
            WHEN N-LOW < 1000000000 ADD 2 TO POWER-I
            WHEN OTHER              ADD 1 TO POWER-I
        END-EVALUATE
        PERFORM UNTIL POWER-I > 10
            MOVE ZERO TO DIGIT
            PERFORM UNTIL N-LOW < POWER32(POWER-I)
                SUBTRACT POWER32(POWER-I) FROM N-LOW
                ADD 1 TO DIGIT
            END-PERFORM
            MOVE DIGIT-CHARS(DIGIT + 1:1) TO SINK-BYTES(T:1)
            ADD 1 TO T POWER-I
        END-PERFORM
        SUBTRACT 1 FROM T
        MOVE T TO NS-LEN OF NEC-OUT
        EXIT PARAGRAPH
    END-IF
    *> negative, or past 32 bits: the long way, through libcob's arithmetic
    IF N < 0
        ADD 1 TO T
        MOVE "-" TO TEXT-BUF(T:1)
        MOVE N TO N-ABS
        MOVE ZERO TO N
        SUBTRACT N-ABS FROM N
    END-IF
    MOVE "N" TO STARTED
    PERFORM VARYING POWER-I FROM ONE BY 1 UNTIL POWER-I > 19
        MOVE ZERO TO DIGIT
        PERFORM UNTIL N < POWER(POWER-I)
            SUBTRACT POWER(POWER-I) FROM N
            ADD 1 TO DIGIT
        END-PERFORM
        IF DIGIT > 0 OR STARTED = "Y" OR POWER-I = 19
            ADD 1 TO T
            MOVE DIGIT-CHARS(DIGIT + 1:1) TO TEXT-BUF(T:1)
            MOVE "Y" TO STARTED
        END-IF
    END-PERFORM
    SET ADD-PTR TO ADDRESS OF TEXT-BUF
    MOVE T TO ADD-LEN
    PERFORM ADD-BYTES-TO-BODY.

SET-UP-QUAD.
    MOVE ZERO TO T
    PERFORM VARYING D1 FROM 1 BY 1 UNTIL D1 > 10
      PERFORM VARYING D2 FROM 1 BY 1 UNTIL D2 > 10
        PERFORM VARYING D3 FROM 1 BY 1 UNTIL D3 > 10
          PERFORM VARYING D4 FROM 1 BY 1 UNTIL D4 > 10
            ADD 1 TO T
            MOVE DIGIT-CHARS(D1:1) TO QUAD(T)(1:1)
            MOVE DIGIT-CHARS(D2:1) TO QUAD(T)(2:1)
            MOVE DIGIT-CHARS(D3:1) TO QUAD(T)(3:1)
            MOVE DIGIT-CHARS(D4:1) TO QUAD(T)(4:1)
          END-PERFORM
        END-PERFORM
      END-PERFORM
    END-PERFORM
    MOVE ZERO TO T
    MOVE "Y" TO SET-UP-DONE.

ADD-BYTES-TO-BODY.
    IF ADD-LEN <= 0
        EXIT PARAGRAPH
    END-IF
    MOVE NS-LEN OF NEC-OUT TO NEED
    ADD ADD-LEN TO NEED
    IF NEED > NS-CAP OF NEC-OUT
        PERFORM GROW-BODY
        IF NEED > NS-CAP OF NEC-OUT
            EXIT PARAGRAPH
        END-IF
    END-IF
    SET ADDRESS OF SINK-BYTES TO NS-PTR OF NEC-OUT
    SET ADDRESS OF ADD-BYTES TO ADD-PTR
    CALL "memcpy" USING BY REFERENCE SINK-BYTES(NS-LEN OF NEC-OUT + 1:)
        BY REFERENCE ADD-BYTES BY VALUE ADD-LEN RETURNING CALL-RESULT
    ADD ADD-LEN TO NS-LEN OF NEC-OUT.

GROW-BODY.
    *> room for NEED bytes: the body's buffer, doubled until it is enough
    MOVE NS-CAP OF NEC-OUT TO NEW-CAP
    IF NEW-CAP < 4096
        MOVE SIZE-4096 TO NEW-CAP
    END-IF
    PERFORM UNTIL NEW-CAP >= NEED
        ADD NEW-CAP TO NEW-CAP
    END-PERFORM
    CALL "realloc" USING BY VALUE NS-PTR OF NEC-OUT BY VALUE NEW-CAP RETURNING CALL-RESULT
    IF CALL-RESULT = NULL
        *> no memory: the body stops growing, and the response becomes a 500
        MOVE STATUS-500 TO NEC-STATUS
        MOVE "Y" TO NEC-CLOSE
        MOVE NS-CAP OF NEC-OUT TO NEED
        EXIT PARAGRAPH
    END-IF
    SET NS-PTR OF NEC-OUT TO CALL-RESULT
    MOVE NEW-CAP TO NS-CAP OF NEC-OUT.
END PROGRAM nec-write.

*> nec-write-text ctx text: a literal or field, all of it, to the body.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-write-text.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 T-LEN                   BINARY-LONG.
LINKAGE SECTION.
COPY "necronomicon.cpy".
01 T-TEXT                  PIC X ANY LENGTH.
PROCEDURE DIVISION USING NEC-CTX T-TEXT.
    MOVE FUNCTION LENGTH(T-TEXT) TO T-LEN
    CALL "nec-write" USING NEC-CTX T-TEXT T-LEN
    GOBACK.
END PROGRAM nec-write-text.

*> nec-to-num text len num ok: the whole number in the first len bytes of text,
*> maybe negative; ok is Y when that is all they hold, N otherwise.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-to-num.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 Q                       BINARY-LONG.
01 N32                     BINARY-LONG.
01 N32-COPY                BINARY-LONG.
01 N64-COPY                BINARY-DOUBLE.
01 DIGITS-SEEN             BINARY-LONG.
01 IS-NEG                  PIC X.
01 ONE                     BINARY-LONG VALUE 1.
01 CH-X                    PIC X.
01 CH-N REDEFINES CH-X     BINARY-CHAR UNSIGNED.
LINKAGE SECTION.
01 N-TEXT                  PIC X(268435456).
01 N-LEN                   BINARY-LONG.
01 N-NUM                   BINARY-DOUBLE.
01 N-OK                    PIC X.
PROCEDURE DIVISION USING N-TEXT N-LEN N-NUM N-OK.
    MOVE ZERO TO N32 DIGITS-SEEN
    MOVE "N" TO N-OK IS-NEG
    MOVE 1 TO Q
    IF N-LEN > 0 AND N-TEXT(1:1) = "-"
        MOVE "Y" TO IS-NEG
        ADD 1 TO Q
    END-IF
    *> nine digits in 32 bits, where ADD is plain C: ten times a number is taken as
    *> double it, double that, add the number, double the sum
    PERFORM UNTIL Q > N-LEN OR N-TEXT(Q:1) < "0" OR N-TEXT(Q:1) > "9" OR DIGITS-SEEN = 9
        MOVE N32 TO N32-COPY
        ADD N32 TO N32
        ADD N32 TO N32
        ADD N32-COPY TO N32
        ADD N32 TO N32
        MOVE N-TEXT(Q:1) TO CH-X
        ADD CH-N TO N32
        SUBTRACT 48 FROM N32
        ADD 1 TO Q DIGITS-SEEN
    END-PERFORM
    IF IS-NEG = "Y"
        MOVE ZERO TO N32-COPY
        SUBTRACT N32 FROM N32-COPY
        MOVE N32-COPY TO N32
    END-IF
    MOVE ZERO TO N-NUM
    ADD N32 TO N-NUM
    *> more than nine: the long way, through libcob's arithmetic
    PERFORM UNTIL Q > N-LEN OR N-TEXT(Q:1) < "0" OR N-TEXT(Q:1) > "9" OR DIGITS-SEEN > 18
        MOVE N-NUM TO N64-COPY
        ADD N-NUM TO N-NUM
        ADD N-NUM TO N-NUM
        ADD N64-COPY TO N-NUM
        ADD N-NUM TO N-NUM
        MOVE N-TEXT(Q:1) TO CH-X
        IF IS-NEG = "Y"
            SUBTRACT CH-N FROM N-NUM
            ADD 48 TO N-NUM
        ELSE
            ADD CH-N TO N-NUM
            SUBTRACT 48 FROM N-NUM
        END-IF
        ADD 1 TO Q DIGITS-SEEN
    END-PERFORM
    IF Q > N-LEN AND DIGITS-SEEN > 0 AND DIGITS-SEEN <= 18
        MOVE "Y" TO N-OK
    ELSE
        MOVE ZERO TO N-NUM
    END-IF
    GOBACK.
END PROGRAM nec-to-num.

*> nec-to-int text len int ok: as nec-to-num, into a BINARY-LONG, for numbers of
*> nine digits at most; ok is N past that.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-to-int.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 Q                       BINARY-LONG.
01 N32-COPY                BINARY-LONG.
01 DIGITS-SEEN             BINARY-LONG.
01 IS-NEG                  PIC X.
01 ONE                     BINARY-LONG VALUE 1.
01 CH-X                    PIC X.
01 CH-N REDEFINES CH-X     BINARY-CHAR UNSIGNED.
LINKAGE SECTION.
01 I-TEXT                  PIC X(268435456).
01 I-LEN                   BINARY-LONG.
01 I-INT                   BINARY-LONG.
01 I-OK                    PIC X.
PROCEDURE DIVISION USING I-TEXT I-LEN I-INT I-OK.
    MOVE ZERO TO I-INT DIGITS-SEEN
    MOVE "N" TO I-OK IS-NEG
    MOVE ONE TO Q
    IF I-LEN > 0 AND I-TEXT(1:1) = "-"
        MOVE "Y" TO IS-NEG
        ADD 1 TO Q
    END-IF
    PERFORM UNTIL Q > I-LEN OR I-TEXT(Q:1) < "0" OR I-TEXT(Q:1) > "9" OR DIGITS-SEEN = 10
        MOVE I-INT TO N32-COPY
        ADD I-INT TO I-INT
        ADD I-INT TO I-INT
        ADD N32-COPY TO I-INT
        ADD I-INT TO I-INT
        MOVE I-TEXT(Q:1) TO CH-X
        ADD CH-N TO I-INT
        SUBTRACT 48 FROM I-INT
        ADD 1 TO Q DIGITS-SEEN
    END-PERFORM
    IF Q > I-LEN AND DIGITS-SEEN > 0 AND DIGITS-SEEN <= 9
        MOVE "Y" TO I-OK
        IF IS-NEG = "Y"
            MOVE ZERO TO N32-COPY
            SUBTRACT I-INT FROM N32-COPY
            MOVE N32-COPY TO I-INT
        END-IF
    ELSE
        MOVE ZERO TO I-INT
    END-IF
    GOBACK.
END PROGRAM nec-to-int.

*> nec-sleep ctx ms: answer this request later, ms a BINARY-DOUBLE. The handler returns, and is
*> called again with NEC-RESUMED once ms milliseconds have passed - not sooner -
*> with NEC-STATE as it left it; the request itself is gone by then.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-sleep.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
01 S-MS                    BINARY-DOUBLE.
PROCEDURE DIVISION USING NEC-CTX S-MS.
    IF S-MS < 0
        MOVE ZERO TO NEC-SLEEP-MS
    ELSE
        MOVE S-MS TO NEC-SLEEP-MS
    END-IF
    GOBACK.
END PROGRAM nec-sleep.

*> nec-header ctx name value: a header line for the response.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-header.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 NAME-LEN                BINARY-LONG.
01 VALUE-LEN               BINARY-LONG.
01 H-AT                    BINARY-LONG.
01 TALLY-N                 BINARY-LONG.
LINKAGE SECTION.
COPY "necronomicon.cpy".
01 H-NAME                  PIC X ANY LENGTH.
01 H-VALUE                 PIC X ANY LENGTH.
PROCEDURE DIVISION USING NEC-CTX H-NAME H-VALUE.
    MOVE FUNCTION LENGTH(H-NAME) TO NAME-LEN
    MOVE FUNCTION LENGTH(H-VALUE) TO VALUE-LEN
    *> a CR or LF would end the header early, and start another of the sender's
    *> choosing: such a header is not added
    MOVE ZERO TO TALLY-N
    INSPECT H-NAME TALLYING TALLY-N FOR ALL X"0D" ALL X"0A"
    INSPECT H-VALUE TALLYING TALLY-N FOR ALL X"0D" ALL X"0A"
    IF TALLY-N > 0
        DISPLAY "necronomicon: a header with CR or LF in it is not added" UPON SYSERR
        GOBACK
    END-IF
    MOVE NEC-HEADERS-LEN TO H-AT
    ADD NAME-LEN TO H-AT
    ADD VALUE-LEN TO H-AT
    IF H-AT > 2044
        DISPLAY "necronomicon: response headers over 2048 bytes" UPON SYSERR
        GOBACK
    END-IF
    MOVE NEC-HEADERS-LEN TO H-AT
    ADD 1 TO H-AT
    MOVE H-NAME TO NEC-HEADERS(H-AT:NAME-LEN)
    ADD NAME-LEN TO H-AT
    MOVE ": " TO NEC-HEADERS(H-AT:2)
    ADD 2 TO H-AT
    MOVE H-VALUE TO NEC-HEADERS(H-AT:VALUE-LEN)
    ADD VALUE-LEN TO H-AT
    MOVE X"0D0A" TO NEC-HEADERS(H-AT:2)
    ADD 1 TO H-AT
    MOVE H-AT TO NEC-HEADERS-LEN
    GOBACK.
END PROGRAM nec-header.

*> nec-find-header ctx name at len: the request header's value, in any case of
*> its name: NEC-REQ-BYTES(at:len); at is 0 when the request has none.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-find-header.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 NAME-LEN                BINARY-LONG.
01 HI                      BINARY-LONG.
01 WANT                    PIC X(64).
01 SEEN                    PIC X(64).
01 UPPER-LETTERS           PIC X(26) VALUE "ABCDEFGHIJKLMNOPQRSTUVWXYZ".
01 LOWER-LETTERS           PIC X(26) VALUE "abcdefghijklmnopqrstuvwxyz".
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
01 F-NAME                  PIC X ANY LENGTH.
01 F-AT                    BINARY-LONG.
01 F-LEN                   BINARY-LONG.
PROCEDURE DIVISION USING NEC-CTX F-NAME F-AT F-LEN.
    MOVE ZERO TO F-AT F-LEN
    MOVE FUNCTION LENGTH(F-NAME) TO NAME-LEN
    IF NAME-LEN > 64 OR NEC-REQ-PTR = NULL
        GOBACK
    END-IF
    MOVE SPACES TO WANT
    MOVE F-NAME TO WANT
    INSPECT WANT CONVERTING UPPER-LETTERS TO LOWER-LETTERS
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    PERFORM VARYING HI FROM 1 BY 1 UNTIL HI > NEC-HEADER-COUNT
        IF NEC-NAME-LEN(HI) = NAME-LEN
            MOVE SPACES TO SEEN
            MOVE NEC-REQ-BYTES(NEC-NAME-AT(HI):NAME-LEN) TO SEEN
            INSPECT SEEN CONVERTING UPPER-LETTERS TO LOWER-LETTERS
            IF SEEN = WANT
                MOVE NEC-VALUE-AT(HI) TO F-AT
                MOVE NEC-VALUE-LEN(HI) TO F-LEN
                GOBACK
            END-IF
        END-IF
    END-PERFORM
    GOBACK.
END PROGRAM nec-find-header.

*> nec-use-after handler: a program called with NEC-CTX after every route's
*> handler, in the order added; it may change the response before it is written.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-use-after.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 HANDLER-COPY            PIC X(64).
LINKAGE SECTION.
01 U-HANDLER               PIC X ANY LENGTH.
PROCEDURE DIVISION USING U-HANDLER.
    MOVE SPACES TO HANDLER-COPY
    MOVE U-HANDLER TO HANDLER-COPY
    CALL "nec-core-use-after" USING HANDLER-COPY
    GOBACK.
END PROGRAM nec-use-after.

*> nec-json-body ctx doc: the request's body, parsed into a JSON document; the
*> document's NJ-ERROR says whether it was JSON.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-body.
DATA DIVISION.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
01 J-DOC.
   COPY "nec-json.cpy".
PROCEDURE DIVISION USING NEC-CTX J-DOC.
    SET ADDRESS OF NEC-BODY-BYTES TO NEC-BODY-PTR
    CALL "nec-json-parse" USING J-DOC NEC-BODY-BYTES NEC-BODY-LEN
    GOBACK.
END PROGRAM nec-json-body.

*> nec-write-file ctx path: a file's bytes, all of them, to the body; 404 when it
*> cannot be read.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-write-file.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 CALL-RESULT             USAGE POINTER.
01 CALL-RESULT-PARTS REDEFINES CALL-RESULT.
   05 RESULT               BINARY-LONG.
   05 FILLER               BINARY-LONG.
01 PATH-Z                  PIC X(4097).
01 FILE-FD                 BINARY-LONG.
01 CHUNK                   PIC X(65536).
01 CHUNK-LEN               BINARY-LONG.
01 STATUS-404              BINARY-SHORT UNSIGNED VALUE 404.
LINKAGE SECTION.
COPY "necronomicon.cpy".
01 F-PATH                  PIC X ANY LENGTH.
PROCEDURE DIVISION USING NEC-CTX F-PATH.
    MOVE LOW-VALUES TO PATH-Z
    MOVE FUNCTION LENGTH(FUNCTION TRIM(F-PATH TRAILING)) TO CHUNK-LEN
    IF CHUNK-LEN > 4096
        MOVE STATUS-404 TO NEC-STATUS
        GOBACK
    END-IF
    MOVE F-PATH(1:CHUNK-LEN) TO PATH-Z(1:CHUNK-LEN)
    CALL "open" USING BY REFERENCE PATH-Z BY VALUE 524288 RETURNING CALL-RESULT
    MOVE RESULT TO FILE-FD
    IF FILE-FD < 0
        MOVE STATUS-404 TO NEC-STATUS
        GOBACK
    END-IF
    PERFORM FOREVER
        CALL "read" USING BY VALUE FILE-FD BY REFERENCE CHUNK BY VALUE 65536
            RETURNING CALL-RESULT
        IF RESULT <= 0
            EXIT PERFORM
        END-IF
        MOVE RESULT TO CHUNK-LEN
        CALL "nec-write" USING NEC-CTX CHUNK CHUNK-LEN
    END-PERFORM
    CALL "close" USING BY VALUE FILE-FD RETURNING CALL-RESULT
    GOBACK.
END PROGRAM nec-write-file.

*> nec-url-decode text len out out-len ok: text(1:len) with each %XY - two hex
*> digits, in either case - turned into the byte it stands for, into out: out-len
*> bytes, never more than len. out needs room for len bytes; it may be text
*> itself, and out-len may be len. ok is N, and out-len 0, when a % is not
*> followed by two hex digits. A + stays a +: that it means a space in an HTML
*> form's query is the caller's to say. What decodes may hold any byte - "/",
*> "..", NUL - so a decoded path parameter is not a safe file name.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-url-decode.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 Q                       BINARY-LONG.
01 IN-LEN                  BINARY-LONG.
01 LAST-Q                  BINARY-LONG.
01 NIBBLE                  BINARY-LONG.
01 BYTE-VALUE              BINARY-LONG.
01 CH-X                    PIC X.
01 CH-N REDEFINES CH-X     BINARY-CHAR UNSIGNED.
01 SIXTEENS-VALUES.
   05 FILLER               BINARY-LONG VALUE 0.
   05 FILLER               BINARY-LONG VALUE 16.
   05 FILLER               BINARY-LONG VALUE 32.
   05 FILLER               BINARY-LONG VALUE 48.
   05 FILLER               BINARY-LONG VALUE 64.
   05 FILLER               BINARY-LONG VALUE 80.
   05 FILLER               BINARY-LONG VALUE 96.
   05 FILLER               BINARY-LONG VALUE 112.
   05 FILLER               BINARY-LONG VALUE 128.
   05 FILLER               BINARY-LONG VALUE 144.
   05 FILLER               BINARY-LONG VALUE 160.
   05 FILLER               BINARY-LONG VALUE 176.
   05 FILLER               BINARY-LONG VALUE 192.
   05 FILLER               BINARY-LONG VALUE 208.
   05 FILLER               BINARY-LONG VALUE 224.
   05 FILLER               BINARY-LONG VALUE 240.
01 SIXTEENS REDEFINES SIXTEENS-VALUES.
   05 SIXTEEN-TIMES        BINARY-LONG OCCURS 16.
LINKAGE SECTION.
01 U-TEXT                  PIC X(268435456).
01 U-LEN                   BINARY-LONG.
01 U-OUT                   PIC X(268435456).
01 U-OUT-LEN               BINARY-LONG.
01 U-OK                    PIC X.
PROCEDURE DIVISION USING U-TEXT U-LEN U-OUT U-OUT-LEN U-OK.
    MOVE U-LEN TO IN-LEN                        *> before out-len, which may be it
    MOVE ZERO TO U-OUT-LEN
    MOVE "Y" TO U-OK
    MOVE 1 TO Q
    PERFORM UNTIL Q > IN-LEN
        ADD 1 TO U-OUT-LEN
        IF U-TEXT(Q:1) NOT = "%"
            MOVE U-TEXT(Q:1) TO U-OUT(U-OUT-LEN:1)
            ADD 1 TO Q
        ELSE
            MOVE Q TO LAST-Q
            ADD 2 TO LAST-Q
            IF LAST-Q > IN-LEN
                PERFORM REFUSE
                GOBACK
            END-IF
            ADD 1 TO Q
            PERFORM READ-NIBBLE
            IF NIBBLE < 0
                PERFORM REFUSE
                GOBACK
            END-IF
            MOVE SIXTEEN-TIMES(NIBBLE + 1) TO BYTE-VALUE
            ADD 1 TO Q
            PERFORM READ-NIBBLE
            IF NIBBLE < 0
                PERFORM REFUSE
                GOBACK
            END-IF
            ADD NIBBLE TO BYTE-VALUE
            MOVE BYTE-VALUE TO CH-N
            MOVE CH-X TO U-OUT(U-OUT-LEN:1)
            ADD 1 TO Q
        END-IF
    END-PERFORM
    GOBACK.

REFUSE.
    MOVE "N" TO U-OK
    MOVE ZERO TO U-OUT-LEN.

READ-NIBBLE.
    MOVE U-TEXT(Q:1) TO CH-X
    MOVE CH-N TO NIBBLE
    EVALUATE TRUE
        WHEN CH-X >= "0" AND CH-X <= "9"
            SUBTRACT 48 FROM NIBBLE
        WHEN CH-X >= "a" AND CH-X <= "f"
            SUBTRACT 87 FROM NIBBLE
        WHEN CH-X >= "A" AND CH-X <= "F"
            SUBTRACT 55 FROM NIBBLE
        WHEN OTHER
            MOVE -1 TO NIBBLE
    END-EVALUATE.
END PROGRAM nec-url-decode.

*> nec-query-next ctx pos found name-at name-len value-at value-len: the query's
*> name=value pairs one at a time, all of them, as they came - a name twice is two
*> pairs. pos is 0 for the first, then what the call before left in it: each call
*> moves it past the pair it gives. found is N when none is left. The name and the value are offsets into the
*> request's bytes (NEC-REQ-BYTES), not decoded: nec-url-decode decodes them.
*> value-at is 0 for a pair with no "=". Empty pairs, as in "a=1&&b=2", are passed
*> over.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-query-next.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 QS                      BINARY-LONG.
01 QUERY-END               BINARY-LONG.
LINKAGE SECTION.
COPY "necronomicon.cpy".
COPY "nec-views.cpy".
01 Q-POS                   BINARY-LONG.
01 Q-FOUND                 PIC X.
01 Q-NAME-AT               BINARY-LONG.
01 Q-NAME-LEN              BINARY-LONG.
01 Q-VALUE-AT              BINARY-LONG.
01 Q-VALUE-LEN             BINARY-LONG.
PROCEDURE DIVISION USING NEC-CTX Q-POS Q-FOUND Q-NAME-AT Q-NAME-LEN Q-VALUE-AT
        Q-VALUE-LEN.
    MOVE "N" TO Q-FOUND
    MOVE ZERO TO Q-NAME-AT Q-NAME-LEN Q-VALUE-AT Q-VALUE-LEN
    IF NEC-QUERY-AT = 0 OR Q-POS < 0
        GOBACK
    END-IF
    IF Q-POS >= NEC-QUERY-LEN
        MOVE NEC-QUERY-LEN TO Q-POS
        GOBACK
    END-IF
    SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
    MOVE NEC-QUERY-AT TO QUERY-END
    ADD NEC-QUERY-LEN TO QUERY-END              *> one past the query
    MOVE NEC-QUERY-AT TO QS
    ADD Q-POS TO QS
    PERFORM UNTIL QS >= QUERY-END
        IF NEC-REQ-BYTES(QS:1) NOT = "&"
            EXIT PERFORM
        END-IF
        ADD 1 TO QS
    END-PERFORM
    IF QS >= QUERY-END
        MOVE NEC-QUERY-LEN TO Q-POS
        GOBACK
    END-IF
    MOVE "Y" TO Q-FOUND
    MOVE QS TO Q-NAME-AT
    PERFORM UNTIL QS >= QUERY-END
        IF NEC-REQ-BYTES(QS:1) = "=" OR NEC-REQ-BYTES(QS:1) = "&"
            EXIT PERFORM
        END-IF
        ADD 1 TO QS
    END-PERFORM
    MOVE QS TO Q-NAME-LEN
    SUBTRACT Q-NAME-AT FROM Q-NAME-LEN
    IF QS < QUERY-END
        IF NEC-REQ-BYTES(QS:1) = "="
            ADD 1 TO QS
            MOVE QS TO Q-VALUE-AT
            PERFORM UNTIL QS >= QUERY-END
                IF NEC-REQ-BYTES(QS:1) = "&"
                    EXIT PERFORM
                END-IF
                ADD 1 TO QS
            END-PERFORM
            MOVE QS TO Q-VALUE-LEN
            SUBTRACT Q-VALUE-AT FROM Q-VALUE-LEN
        END-IF
    END-IF
    MOVE QS TO Q-POS
    SUBTRACT NEC-QUERY-AT FROM Q-POS
    GOBACK.
END PROGRAM nec-query-next.
