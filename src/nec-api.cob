>>SOURCE FORMAT FREE
*> nec-api - what a handler calls: add to the body, a number, a header; read a
*> number from bytes, a request's header; answer later.
*>
*> Numbers are BINARY-DOUBLE, lengths and milliseconds BINARY-LONG, all passed
*> BY REFERENCE, the COBOL default.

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
01 STARTED                 PIC X.
01 DIGIT-CHARS             PIC X(10) VALUE "0123456789".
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
    IF N >= 0 AND N < 2147483648
        *> the usual: 32 bits, where SUBTRACT is plain C, written straight into the
        *> body from the number's highest power of ten down
        MOVE NS-LEN OF NEC-OUT TO NEED
        ADD 16 TO NEED
        IF NEED > NS-CAP OF NEC-OUT
            PERFORM GROW-BODY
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

ADD-BYTES-TO-BODY.
    IF ADD-LEN <= 0
        EXIT PARAGRAPH
    END-IF
    MOVE NS-LEN OF NEC-OUT TO NEED
    ADD ADD-LEN TO NEED
    IF NEED > NS-CAP OF NEC-OUT
        PERFORM GROW-BODY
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
    *> nine digits in 32 bits, where ADD is plain C: ten times a number is its
    *> double, doubled twice, plus its double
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
LINKAGE SECTION.
COPY "necronomicon.cpy".
01 H-NAME                  PIC X ANY LENGTH.
01 H-VALUE                 PIC X ANY LENGTH.
PROCEDURE DIVISION USING NEC-CTX H-NAME H-VALUE.
    MOVE FUNCTION LENGTH(H-NAME) TO NAME-LEN
    MOVE FUNCTION LENGTH(H-VALUE) TO VALUE-LEN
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
