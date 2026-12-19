>>SOURCE FORMAT FREE
*> nec-json.cob - Necronomicon's JSON: a document of nodes (copy/nec-json.cpy,
*> copy/nec-json-nodes.cpy), read from text and written back as text.
*>
*>   nec-json-parse       USING doc text text-len
*>   nec-json-write       USING doc node sink            (copy/nec-sink.cpy)
*>   nec-json-new         USING doc type node
*>   nec-json-add         USING doc parent key key-len type node
*>   nec-json-set-string  USING doc node text text-len
*>   nec-json-find        USING doc object key key-len node
*>   nec-json-free        USING doc
*>   nec-json-room        USING doc nodes slots bytes stack
*>
*> The text is read strictly (RFC 8259). A document owns what it holds: keys
*> and strings are copied into its bytes, unescaped. A number is held the way
*> COBOL holds one: an integer as a 64-bit binary, and a number with a fraction
*> or an exponent as an exact decimal - a 64-bit mantissa and a power of ten,
*> NJ-INT-VALUE x 10 ** NJ-LEN - so a number is written back as the same
*> number it was read as, with no binary rounding in between.
*>
*> Written for what GnuCOBOL compiles to plain C. What runs for every byte or
*> node keeps to binary subscripts, reference modification, comparisons with
*> literals, ADD and SUBTRACT of 32-bit values and MOVEs between items of one
*> size. It stays away from what goes through libcob: COMPUTE, MULTIPLY and
*> DIVIDE (decimal arithmetic on GMP), a MOVE of a numeric literal or between
*> numbers of different sizes, the intrinsic functions, and a CALL that
*> RETURNS into a binary item.

*> ---------------------------------------------------------------------------
*> nec-json-room: room for NEED-NODES more nodes, NEED-SLOTS more slots,
*> NEED-BYTES more bytes and NEED-STACK entries of work space (4 bytes each).
*> A table that must grow takes twice its size, or what is needed if that is
*> more. When memory runs out NJ-ERROR is 7 and nothing has moved.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-room.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 WANT                BINARY-LONG.
01 CAP-NOW             BINARY-LONG.
01 NEW-CAP             BINARY-LONG.
01 NEW-SIZE            BINARY-DOUBLE.
01 NEW-PTR             USAGE POINTER.
LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
01 NEED-NODES          BINARY-LONG.
01 NEED-SLOTS          BINARY-LONG.
01 NEED-BYTES          BINARY-LONG.
01 NEED-STACK          BINARY-LONG.
PROCEDURE DIVISION USING J-DOC NEED-NODES NEED-SLOTS NEED-BYTES NEED-STACK.
ROOM-MAIN.
    MOVE NJ-NODE-COUNT TO WANT
    ADD NEED-NODES TO WANT
    IF WANT > NJ-NODE-CAP
        MOVE NJ-NODE-CAP TO CAP-NOW
        PERFORM NEW-CAPACITY
        COMPUTE NEW-SIZE = NEW-CAP * 24
        CALL "realloc" USING BY VALUE NJ-NODES-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            MOVE 7 TO NJ-ERROR
            GOBACK
        END-IF
        SET NJ-NODES-PTR TO NEW-PTR
        MOVE NEW-CAP TO NJ-NODE-CAP
    END-IF
    MOVE NJ-SLOT-COUNT TO WANT
    ADD NEED-SLOTS TO WANT
    IF WANT > NJ-SLOT-CAP
        MOVE NJ-SLOT-CAP TO CAP-NOW
        PERFORM NEW-CAPACITY
        COMPUTE NEW-SIZE = NEW-CAP * 4
        CALL "realloc" USING BY VALUE NJ-SLOTS-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            MOVE 7 TO NJ-ERROR
            GOBACK
        END-IF
        SET NJ-SLOTS-PTR TO NEW-PTR
        MOVE NEW-CAP TO NJ-SLOT-CAP
    END-IF
    MOVE NJ-BYTE-COUNT TO WANT
    ADD NEED-BYTES TO WANT
    IF WANT > NJ-BYTE-CAP
        MOVE NJ-BYTE-CAP TO CAP-NOW
        PERFORM NEW-CAPACITY
        MOVE ZERO TO NEW-SIZE
        ADD NEW-CAP TO NEW-SIZE
        CALL "realloc" USING BY VALUE NJ-BYTES-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            MOVE 7 TO NJ-ERROR
            GOBACK
        END-IF
        SET NJ-BYTES-PTR TO NEW-PTR
        MOVE NEW-CAP TO NJ-BYTE-CAP
    END-IF
    IF NEED-STACK > NJ-STACK-CAP
        MOVE NJ-STACK-CAP TO CAP-NOW
        MOVE NEED-STACK TO WANT
        PERFORM NEW-CAPACITY
        COMPUTE NEW-SIZE = NEW-CAP * 4
        CALL "realloc" USING BY VALUE NJ-STACK-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            MOVE 7 TO NJ-ERROR
            GOBACK
        END-IF
        SET NJ-STACK-PTR TO NEW-PTR
        MOVE NEW-CAP TO NJ-STACK-CAP
    END-IF
    GOBACK.

NEW-CAPACITY.
    MOVE CAP-NOW TO NEW-CAP
    ADD CAP-NOW TO NEW-CAP
    IF NEW-CAP < WANT
        MOVE WANT TO NEW-CAP
    END-IF
    IF NEW-CAP < 64
        MOVE 64 TO NEW-CAP
    END-IF.

END PROGRAM nec-json-room.

*> ---------------------------------------------------------------------------
*> nec-json-parse: the document TEXT(1:TEXT-LEN) holds, read into DOC. What DOC
*> held before is dropped (its memory is kept). On success NJ-ROOT is the root
*> node and NJ-ERROR 0; otherwise NJ-ROOT is 0, NJ-ERROR says why and
*> NJ-ERROR-AT where.
*>
*> One pass, left to right, with a stack of the containers open: a value is
*> made a node when it starts, and a container's children - which follow one
*> another on a stack of their own while it is open - are moved into slots of
*> their own, in order, when it closes. The tables are made big enough for
*> any document of the text's length before reading starts (a node or a slot
*> takes at least one byte of text, and unescaping never makes a string
*> longer), so nothing is checked for room while reading.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-parse.
DATA DIVISION.
WORKING-STORAGE SECTION.
78 MAX-DEPTH           VALUE 1024.
78 E-END               VALUE 1.
78 E-SYNTAX            VALUE 2.
78 E-NUMBER            VALUE 3.
78 E-STRING            VALUE 4.
78 E-DEEP              VALUE 5.
78 E-TRAILING          VALUE 6.
78 E-MEMORY            VALUE 7.
01 ONE                 BINARY-LONG VALUE 1.
01 ZERO-LONG           BINARY-LONG VALUE 0.
01 CALL-RESULT         USAGE POINTER.
01 CALL-RESULT-PARTS REDEFINES CALL-RESULT.
   05 RESULT           BINARY-LONG.
   05 FILLER           BINARY-LONG.

01 LEN                 BINARY-LONG.         *> the text's length
01 LAST-4              BINARY-LONG.         *> the last place "true" or "null" can start
01 LAST-5              BINARY-LONG.         *> "false"
01 LAST-6              BINARY-LONG.         *> a \uXXXX's backslash, from its u
01 NEED                BINARY-LONG.
01 NEED-SLOTS          BINARY-LONG.
01 NEED-BYTES          BINARY-LONG.
01 NEED-STACK          BINARY-LONG.
01 P                   BINARY-LONG.         *> where reading is
01 S                   BINARY-LONG.
01 L                   BINARY-LONG.
01 ERR                 BINARY-LONG.
01 N                   BINARY-LONG.         *> the nodes made so far
01 VAL-NODE            BINARY-LONG.         *> the value just read whole
01 OPENED              PIC X.               *> Y: the value read opened a container
01 DONE                PIC X.
01 SLOT-COUNT          BINARY-LONG.
01 BYTE-POS            BINARY-LONG.         *> the next free byte
01 CS-TOP              BINARY-LONG.         *> children of open containers, stacked
01 CNT                 BINARY-LONG.
01 CNT4                BINARY-LONG.
01 FROM-AT             BINARY-LONG.
01 TO-AT               BINARY-LONG.
01 DEPTH               BINARY-LONG.
01 FRAMES.
   05 FRAME OCCURS 1024.
      10 FR-NODE       BINARY-LONG.
      10 FR-BASE       BINARY-LONG.         *> CS-TOP when it opened
      10 FR-KIND       PIC X.               *> a: array, o: object
01 KEY-AT              BINARY-LONG.         *> the key of the member being read
01 KEY-LEN             BINARY-LONG.
01 KEY-PLAIN           PIC X.
01 STR-AT              BINARY-LONG.         *> the string just read
01 STR-LEN             BINARY-LONG.
01 STR-PLAIN           PIC X.               *> P: nothing in it needs escaping
01 CH-X                PIC X.
01 CH-N REDEFINES CH-X BINARY-CHAR UNSIGNED.
01 CH-CLASS            PIC X.
*> what a byte is inside a string: . content, Q the closing quote, B a
*> backslash, C a control byte; position v + 1 is byte v
01 STR-CLASSES         PIC X(256) VALUE
        "CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC..Q............................."
      & "............................B..................................."
      & "................................................................"
      & "................................................................".
*> the same for writing: E a byte that is written escaped
01 ESC-CLASSES         PIC X(256) VALUE
        "EEEEEEEEEEEEEEEEEEEEEEEEEEEEEEEE..E............................."
      & "............................E..................................."
      & "................................................................"
      & "................................................................".

*> numbers
01 NUM-AT              BINARY-LONG.
01 INT-AT              BINARY-LONG.
01 INT-END             BINARY-LONG.
01 FRAC-AT             BINARY-LONG.
01 FRAC-END            BINARY-LONG.
01 EXP-AT              BINARY-LONG.
01 EXP-LAST            BINARY-LONG.
01 NEG                 PIC X.
01 EXP-NEG             PIC X.
01 IS-REAL             PIC X.
01 EXPV                BINARY-LONG.         *> the exponent written
01 POW                 BINARY-LONG.         *> the power of ten of the digits kept
01 LI                  BINARY-LONG.         *> digits kept from the integer part
01 MS                  BINARY-LONG.         *> where the kept fraction digits start
01 LF                  BINARY-LONG.
01 SIG                 BINARY-LONG.
01 FRAC-DIGITS                  BINARY-LONG.
01 A                   BINARY-LONG.
01 A2                  BINARY-LONG.
01 NUM9-TEXT           PIC X(9).
01 NUM9 REDEFINES NUM9-TEXT PIC 9(9).
01 NUM18S-TEXT.
   05 NUM18S-SIGN      PIC X.
   05 NUM18S-DIGITS    PIC X(18).
01 NUM18S REDEFINES NUM18S-TEXT PIC S9(18) SIGN LEADING SEPARATE.
*> numbers past 18 digits, through the C library: rare
01 FB-TEXT             PIC X(520).
01 FB-OUT              PIC X(48).
01 FB-FORMAT-IN        PIC X(4) VALUE Z"%lf".
01 FB-FORMAT-OUT       PIC X(6) VALUE Z"%.17g".
01 FB-DOUBLE           USAGE COMP-2.
01 FB-I                BINARY-LONG.
01 FB-INT-AT           BINARY-LONG.
01 FB-INT-LEN          BINARY-LONG.
01 FB-FRAC-AT          BINARY-LONG.
01 FB-FRAC-LEN         BINARY-LONG.

*> \u escapes
01 H3                  BINARY-LONG.
01 H2                  BINARY-LONG.
01 H1                  BINARY-LONG.
01 H0                  BINARY-LONG.
01 L2                  BINARY-LONG.
01 L1                  BINARY-LONG.
01 L0                  BINARY-LONG.
01 U2                  BINARY-LONG.
01 U1                  BINARY-LONG.
01 BV                  BINARY-LONG.         *> a byte's value, being made
01 HEX-VALUES.
   05 HEX-VAL          BINARY-LONG OCCURS 256.
01 SMALL-TABLES.
   05 TIMES-4          BINARY-LONG OCCURS 16.
   05 TIMES-16         BINARY-LONG OCCURS 16.
   05 SHR-2            BINARY-LONG OCCURS 16.
   05 AND-3            BINARY-LONG OCCURS 16.
01 BYTE-LIST.
   05 BYTE-CHAR        PIC X OCCURS 256.
01 SET-UP-DONE         PIC X VALUE "N".
01 I                   BINARY-LONG.

LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
COPY "nec-json-nodes.cpy".
01 J-TEXT              PIC X(268435456).
01 J-LEN               BINARY-LONG.
01 J-STACK.
   05 J-CS             BINARY-LONG OCCURS 67108864.
01 J-STACK-BYTES       PIC X(268435456).
01 J-SLOT-BYTES        PIC X(268435456).

PROCEDURE DIVISION USING J-DOC J-TEXT J-LEN.
PARSE-MAIN.
    IF SET-UP-DONE NOT = "Y"
        PERFORM SET-UP
    END-IF
    MOVE ZERO TO NJ-ROOT NJ-ERROR NJ-ERROR-AT NJ-NODE-COUNT NJ-SLOT-COUNT NJ-BYTE-COUNT
    MOVE J-LEN TO LEN
    IF LEN < 0
        MOVE ZERO TO LEN
    END-IF
    MOVE LEN TO NEED
    ADD 16 TO NEED
    MOVE NEED TO NEED-SLOTS NEED-BYTES NEED-STACK
    CALL "nec-json-room" USING J-DOC NEED NEED-SLOTS NEED-BYTES NEED-STACK
    IF NJ-ERROR NOT = ZERO
        GOBACK
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR
    SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR
    SET ADDRESS OF J-SLOT-BYTES TO NJ-SLOTS-PTR
    SET ADDRESS OF NJ-BYTES TO NJ-BYTES-PTR
    SET ADDRESS OF J-STACK TO NJ-STACK-PTR
    SET ADDRESS OF J-STACK-BYTES TO NJ-STACK-PTR
    MOVE LEN TO LAST-4
    SUBTRACT 3 FROM LAST-4
    MOVE LEN TO LAST-5
    SUBTRACT 4 FROM LAST-5
    MOVE LEN TO LAST-6
    SUBTRACT 6 FROM LAST-6
    MOVE ONE TO P
    MOVE ONE TO BYTE-POS
    MOVE ZERO TO N SLOT-COUNT CS-TOP DEPTH ERR VAL-NODE KEY-AT KEY-LEN
    MOVE "P" TO KEY-PLAIN
    PERFORM SKIP-WS
    PERFORM PARSE-TEXT
    MOVE N TO NJ-NODE-COUNT
    MOVE SLOT-COUNT TO NJ-SLOT-COUNT
    MOVE BYTE-POS TO NJ-BYTE-COUNT
    SUBTRACT 1 FROM NJ-BYTE-COUNT
    IF ERR NOT = ZERO
        MOVE ERR TO NJ-ERROR
        MOVE P TO NJ-ERROR-AT
        MOVE ZERO TO NJ-ROOT
    ELSE
        MOVE VAL-NODE TO NJ-ROOT
    END-IF
    GOBACK.

SET-UP.
    *> the hex digits' values, -1 for any other byte; the tables that split a
    *> hex digit's bits; every byte, by its value
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 256
        MOVE -1 TO HEX-VAL(I)
        MOVE FUNCTION CHAR(I) TO BYTE-CHAR(I)
    END-PERFORM
    PERFORM VARYING I FROM 49 BY 1 UNTIL I > 58
        COMPUTE HEX-VAL(I) = I - 49
    END-PERFORM
    PERFORM VARYING I FROM 66 BY 1 UNTIL I > 71
        COMPUTE HEX-VAL(I) = I - 56
    END-PERFORM
    PERFORM VARYING I FROM 98 BY 1 UNTIL I > 103
        COMPUTE HEX-VAL(I) = I - 88
    END-PERFORM
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 16
        COMPUTE TIMES-4(I) = (I - 1) * 4
        COMPUTE TIMES-16(I) = (I - 1) * 16
        COMPUTE SHR-2(I) = (I - 1) / 4
        COMPUTE AND-3(I) = FUNCTION MOD(I - 1, 4)
    END-PERFORM
    MOVE "Y" TO SET-UP-DONE.

PARSE-TEXT.
    *> Values one after another. A value that opens a container is followed by
    *> the container's end or its first member; any other is whole, and
    *> AFTER-VALUE says what comes next.
    PERFORM FOREVER
        PERFORM PARSE-VALUE
        IF ERR NOT = ZERO
            EXIT PERFORM
        END-IF
        IF OPENED = "Y"
            PERFORM SKIP-WS
            IF P > LEN
                MOVE E-END TO ERR
                EXIT PERFORM
            END-IF
            IF FR-KIND(DEPTH) = "o"
                IF J-TEXT(P:1) = "}"
                    PERFORM CLOSE-CONTAINER
                ELSE
                    PERFORM PARSE-KEY
                    IF ERR NOT = ZERO
                        EXIT PERFORM
                    END-IF
                    EXIT PERFORM CYCLE
                END-IF
            ELSE
                IF J-TEXT(P:1) = "]"
                    PERFORM CLOSE-CONTAINER
                ELSE
                    MOVE ZERO TO KEY-AT KEY-LEN
                    EXIT PERFORM CYCLE
                END-IF
            END-IF
        END-IF
        PERFORM AFTER-VALUE
        IF ERR NOT = ZERO OR DONE = "Y"
            EXIT PERFORM
        END-IF
    END-PERFORM.

AFTER-VALUE.
    *> VAL-NODE is whole. At depth 0 it is the document; inside a container it
    *> joins the container's children, and then a comma means another value and
    *> a closing bracket closes the container - itself a whole value then.
    MOVE "N" TO DONE
    PERFORM FOREVER
        IF DEPTH = 0
            PERFORM SKIP-WS
            IF P <= LEN
                MOVE E-TRAILING TO ERR
            END-IF
            MOVE "Y" TO DONE
            EXIT PERFORM
        END-IF
        ADD 1 TO CS-TOP
        MOVE VAL-NODE TO J-CS(CS-TOP)
        PERFORM SKIP-WS
        IF P > LEN
            MOVE E-END TO ERR
            EXIT PERFORM
        END-IF
        EVALUATE J-TEXT(P:1)
            WHEN ","
                ADD 1 TO P
                PERFORM SKIP-WS
                IF FR-KIND(DEPTH) = "o"
                    PERFORM PARSE-KEY
                ELSE
                    MOVE ZERO TO KEY-AT KEY-LEN
                END-IF
                EXIT PERFORM
            WHEN "]"
                IF FR-KIND(DEPTH) NOT = "a"
                    MOVE E-SYNTAX TO ERR
                    EXIT PERFORM
                END-IF
                PERFORM CLOSE-CONTAINER
            WHEN "}"
                IF FR-KIND(DEPTH) NOT = "o"
                    MOVE E-SYNTAX TO ERR
                    EXIT PERFORM
                END-IF
                PERFORM CLOSE-CONTAINER
            WHEN OTHER
                MOVE E-SYNTAX TO ERR
                EXIT PERFORM
        END-EVALUATE
    END-PERFORM.

CLOSE-CONTAINER.
    *> P is at the closing bracket of the innermost container: its children,
    *> on top of the stack, go to slots of their own, in order
    MOVE FR-NODE(DEPTH) TO VAL-NODE
    MOVE CS-TOP TO CNT
    SUBTRACT FR-BASE(DEPTH) FROM CNT
    MOVE SLOT-COUNT TO NJ-AT(VAL-NODE)
    ADD 1 TO NJ-AT(VAL-NODE)
    MOVE CNT TO NJ-LEN(VAL-NODE)
    IF CNT > 0
        MOVE CNT TO CNT4
        ADD CNT4 TO CNT4
        ADD CNT4 TO CNT4
        MOVE FR-BASE(DEPTH) TO FROM-AT
        ADD FROM-AT TO FROM-AT
        ADD FROM-AT TO FROM-AT
        ADD 1 TO FROM-AT
        MOVE SLOT-COUNT TO TO-AT
        ADD TO-AT TO TO-AT
        ADD TO-AT TO TO-AT
        ADD 1 TO TO-AT
        MOVE J-STACK-BYTES(FROM-AT:CNT4) TO J-SLOT-BYTES(TO-AT:CNT4)
        ADD CNT TO SLOT-COUNT
        MOVE FR-BASE(DEPTH) TO CS-TOP
    END-IF
    SUBTRACT 1 FROM DEPTH
    ADD 1 TO P.

PARSE-VALUE.
    *> the value at P becomes node N, with the key read for it
    MOVE "N" TO OPENED
    IF P > LEN
        MOVE E-END TO ERR
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO N
    MOVE N TO VAL-NODE
    MOVE KEY-AT TO NJ-KEY-AT(N)
    MOVE KEY-LEN TO NJ-KEY-LEN(N)
    MOVE KEY-PLAIN TO NJ-KEY-PLAIN(N)
    MOVE "P" TO NJ-STR-PLAIN(N)
    MOVE ZERO TO NJ-LEN(N) NJ-INT-VALUE(N)
    EVALUATE J-TEXT(P:1)
        WHEN '"'
            PERFORM PARSE-STRING
            SET NJ-STRING(N) TO TRUE
            MOVE STR-AT TO NJ-AT(N)
            MOVE STR-LEN TO NJ-LEN(N)
            MOVE STR-PLAIN TO NJ-STR-PLAIN(N)
        WHEN "{"
            IF DEPTH >= MAX-DEPTH
                MOVE E-DEEP TO ERR
                EXIT PARAGRAPH
            END-IF
            SET NJ-OBJECT(N) TO TRUE
            ADD 1 TO DEPTH
            MOVE N TO FR-NODE(DEPTH)
            MOVE CS-TOP TO FR-BASE(DEPTH)
            MOVE "o" TO FR-KIND(DEPTH)
            ADD 1 TO P
            MOVE "Y" TO OPENED
        WHEN "["
            IF DEPTH >= MAX-DEPTH
                MOVE E-DEEP TO ERR
                EXIT PARAGRAPH
            END-IF
            SET NJ-ARRAY(N) TO TRUE
            ADD 1 TO DEPTH
            MOVE N TO FR-NODE(DEPTH)
            MOVE CS-TOP TO FR-BASE(DEPTH)
            MOVE "a" TO FR-KIND(DEPTH)
            ADD 1 TO P
            MOVE "Y" TO OPENED
        WHEN "t"
            IF P <= LAST-4 AND J-TEXT(P:4) = "true"
                SET NJ-TRUE(N) TO TRUE
                ADD 4 TO P
            ELSE
                MOVE E-SYNTAX TO ERR
            END-IF
        WHEN "f"
            IF P <= LAST-5 AND J-TEXT(P:5) = "false"
                SET NJ-FALSE(N) TO TRUE
                ADD 5 TO P
            ELSE
                MOVE E-SYNTAX TO ERR
            END-IF
        WHEN "n"
            IF P <= LAST-4 AND J-TEXT(P:4) = "null"
                SET NJ-NULL(N) TO TRUE
                ADD 4 TO P
            ELSE
                MOVE E-SYNTAX TO ERR
            END-IF
        WHEN "-"
        WHEN "0" THRU "9"
            PERFORM PARSE-NUMBER
        WHEN OTHER
            MOVE E-SYNTAX TO ERR
    END-EVALUATE.

PARSE-KEY.
    *> a member's key and its colon; P is left at its value
    IF P > LEN
        MOVE E-END TO ERR
        EXIT PARAGRAPH
    END-IF
    IF J-TEXT(P:1) NOT = '"'
        MOVE E-SYNTAX TO ERR
        EXIT PARAGRAPH
    END-IF
    PERFORM PARSE-STRING
    IF ERR NOT = ZERO
        EXIT PARAGRAPH
    END-IF
    MOVE STR-AT TO KEY-AT
    MOVE STR-LEN TO KEY-LEN
    MOVE STR-PLAIN TO KEY-PLAIN
    PERFORM SKIP-WS
    IF P > LEN
        MOVE E-END TO ERR
        EXIT PARAGRAPH
    END-IF
    IF J-TEXT(P:1) NOT = ":"
        MOVE E-SYNTAX TO ERR
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO P
    PERFORM SKIP-WS.

SKIP-WS.
    *> past space, tab, LF and CR; every byte a token starts with is above space
    PERFORM UNTIL P > LEN
        IF J-TEXT(P:1) > SPACE
            EXIT PERFORM
        END-IF
        IF J-TEXT(P:1) NOT = SPACE AND J-TEXT(P:1) NOT = X"0A"
           AND J-TEXT(P:1) NOT = X"0D" AND J-TEXT(P:1) NOT = X"09"
            EXIT PERFORM
        END-IF
        ADD 1 TO P
    END-PERFORM.

*> ── Strings ──────────────────────────────────────────────────────────────

PARSE-STRING.
    *> the string whose quote is at P, unescaped into the bytes: STR-AT,
    *> STR-LEN, and STR-PLAIN P when nothing in it needs escaping on the way
    *> out. P is left past the closing quote.
    ADD 1 TO P
    MOVE P TO S
    MOVE BYTE-POS TO STR-AT
    MOVE "P" TO STR-PLAIN
    PERFORM SCAN-STRING
    IF P > LEN
        MOVE E-END TO ERR
        EXIT PARAGRAPH
    END-IF
    IF CH-X = '"'
        *> no escape before the closing quote: the usual
        MOVE P TO L
        SUBTRACT S FROM L
        IF L > 0
            MOVE J-TEXT(S:L) TO NJ-BYTES(BYTE-POS:L)
            ADD L TO BYTE-POS
        END-IF
        MOVE L TO STR-LEN
        ADD 1 TO P
        EXIT PARAGRAPH
    END-IF
    PERFORM PARSE-ESCAPED-STRING.

SCAN-STRING.
    *> to the first byte at P that is not plain content: a quote, a backslash
    *> or a control byte, left in CH-X
    PERFORM UNTIL P > LEN
        MOVE J-TEXT(P:1) TO CH-X
        IF STR-CLASSES(CH-N + 1:1) NOT = "."
            EXIT PERFORM
        END-IF
        ADD 1 TO P
    END-PERFORM.

PARSE-ESCAPED-STRING.
    *> runs of plain content between escapes; S is where the run at hand starts
    PERFORM FOREVER
        MOVE P TO L
        SUBTRACT S FROM L
        IF L > 0
            MOVE J-TEXT(S:L) TO NJ-BYTES(BYTE-POS:L)
            ADD L TO BYTE-POS
        END-IF
        MOVE STR-CLASSES(CH-N + 1:1) TO CH-CLASS
        EVALUATE CH-CLASS
            WHEN "Q"
                MOVE BYTE-POS TO STR-LEN
                SUBTRACT STR-AT FROM STR-LEN
                ADD 1 TO P
                EXIT PERFORM
            WHEN "B"
                PERFORM PARSE-ESCAPE
                IF ERR NOT = ZERO
                    EXIT PERFORM
                END-IF
            WHEN OTHER
                MOVE E-STRING TO ERR
                EXIT PERFORM
        END-EVALUATE
        MOVE P TO S
        PERFORM SCAN-STRING
        IF P > LEN
            MOVE E-END TO ERR
            EXIT PERFORM
        END-IF
    END-PERFORM.

PARSE-ESCAPE.
    *> the escape whose backslash is at P, its character appended; P is left
    *> past it
    ADD 1 TO P
    IF P > LEN
        MOVE E-END TO ERR
        EXIT PARAGRAPH
    END-IF
    EVALUATE J-TEXT(P:1)
        WHEN '"'
            MOVE '"' TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "\"
            MOVE "\" TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "/"
            MOVE "/" TO NJ-BYTES(BYTE-POS:1)
        WHEN "b"
            MOVE X"08" TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "f"
            MOVE X"0C" TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "n"
            MOVE X"0A" TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "r"
            MOVE X"0D" TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "t"
            MOVE X"09" TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "u"
            PERFORM PARSE-UNICODE
            IF ERR = ZERO
                ADD 1 TO P
            END-IF
            EXIT PARAGRAPH
        WHEN OTHER
            MOVE E-STRING TO ERR
            EXIT PARAGRAPH
    END-EVALUATE
    ADD 1 TO BYTE-POS
    ADD 1 TO P.

PARSE-UNICODE.
    *> \uXXXX at P (its u), as UTF-8; a high surrogate takes the low one that
    *> must follow it. A lone surrogate is refused. P is left at the last hex
    *> digit read.
    IF P > LAST-5
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE J-TEXT(P + 1:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO H3
    MOVE J-TEXT(P + 2:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO H2
    MOVE J-TEXT(P + 3:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO H1
    MOVE J-TEXT(P + 4:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO H0
    IF H3 < 0 OR H2 < 0 OR H1 < 0 OR H0 < 0
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    ADD 4 TO P
    IF H3 = 13 AND H2 >= 8
        IF H2 >= 12
            MOVE E-STRING TO ERR                *> a low surrogate first
            EXIT PARAGRAPH
        END-IF
        PERFORM PARSE-LOW-SURROGATE
        EXIT PARAGRAPH
    END-IF
    EVALUATE TRUE
        WHEN H3 = 0 AND H2 = 0 AND H1 < 8
            *> one byte
            MOVE TIMES-16(H1 + 1) TO BV
            ADD H0 TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS:1)
            ADD 1 TO BYTE-POS
            IF ESC-CLASSES(BV + 1:1) = "E"
                MOVE SPACE TO STR-PLAIN
            END-IF
        WHEN H3 = 0 AND H2 < 8
            *> two: 110yyyyy 10zzzzzz
            MOVE 192 TO BV
            ADD TIMES-4(H2 + 1) TO BV
            ADD SHR-2(H1 + 1) TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS:1)
            MOVE 128 TO BV
            ADD TIMES-16(AND-3(H1 + 1) + 1) TO BV
            ADD H0 TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 1:1)
            ADD 2 TO BYTE-POS
        WHEN OTHER
            *> three: 1110xxxx 10yyyyyy 10zzzzzz
            MOVE 224 TO BV
            ADD H3 TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS:1)
            MOVE 128 TO BV
            ADD TIMES-4(H2 + 1) TO BV
            ADD SHR-2(H1 + 1) TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 1:1)
            MOVE 128 TO BV
            ADD TIMES-16(AND-3(H1 + 1) + 1) TO BV
            ADD H0 TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 2:1)
            ADD 3 TO BYTE-POS
    END-EVALUATE.

PARSE-LOW-SURROGATE.
    *> P is at the last hex digit of a high surrogate, D800 to DBFF: a \uDC00
    *> to \uDFFF must follow. The pair is a code point past FFFF, four bytes of
    *> UTF-8, made from the hex digits: the code point less 10000 is the high
    *> surrogate's 10 bits then the low one's, and U = those high 10 bits + 64
    *> (that is, + 10000 shifted) gives 11110uuu 10uuuuuu 10uullll 10llllll.
    IF P > LAST-6
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    IF J-TEXT(P + 1:2) NOT = "\u"
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE J-TEXT(P + 3:1) TO CH-X
    IF HEX-VAL(CH-N + 1) NOT = 13
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE J-TEXT(P + 4:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO L2
    MOVE J-TEXT(P + 5:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO L1
    MOVE J-TEXT(P + 6:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO L0
    IF L2 < 12 OR L1 < 0 OR L0 < 0
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    ADD 6 TO P
    *> U's hex digits: (H2 - 8, H1, H0) + 040
    MOVE H2 TO U2
    SUBTRACT 8 FROM U2
    MOVE H1 TO U1
    ADD 4 TO U1
    IF U1 >= 16
        SUBTRACT 16 FROM U1
        ADD 1 TO U2
    END-IF
    SUBTRACT 12 FROM L2
    MOVE 240 TO BV
    ADD U2 TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS:1)
    MOVE 128 TO BV
    ADD TIMES-4(U1 + 1) TO BV
    ADD SHR-2(H0 + 1) TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 1:1)
    MOVE 128 TO BV
    ADD TIMES-16(AND-3(H0 + 1) + 1) TO BV
    ADD TIMES-4(L2 + 1) TO BV
    ADD SHR-2(L1 + 1) TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 2:1)
    MOVE 128 TO BV
    ADD TIMES-16(AND-3(L1 + 1) + 1) TO BV
    ADD L0 TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 3:1)
    ADD 4 TO BYTE-POS.

*> ── Numbers ──────────────────────────────────────────────────────────────

PARSE-NUMBER.
    *> -? (0 | [1-9][0-9]*) (. [0-9]+)? ([eE] [+-]? [0-9]+)?
    MOVE P TO NUM-AT
    MOVE "N" TO NEG IS-REAL
    IF J-TEXT(P:1) = "-"
        MOVE "Y" TO NEG
        ADD 1 TO P
        IF P > LEN
            MOVE E-NUMBER TO ERR
            EXIT PARAGRAPH
        END-IF
    END-IF
    MOVE P TO INT-AT
    IF J-TEXT(P:1) = "0"
        ADD 1 TO P
    ELSE
        IF J-TEXT(P:1) < "1" OR J-TEXT(P:1) > "9"
            MOVE E-NUMBER TO ERR
            EXIT PARAGRAPH
        END-IF
        PERFORM SCAN-DIGITS
    END-IF
    MOVE P TO INT-END FRAC-AT FRAC-END
    IF P <= LEN
        IF J-TEXT(P:1) = "."
            ADD 1 TO P
            MOVE P TO FRAC-AT
            PERFORM SCAN-DIGITS
            IF P = FRAC-AT
                MOVE E-NUMBER TO ERR
                EXIT PARAGRAPH
            END-IF
            MOVE P TO FRAC-END
            MOVE "Y" TO IS-REAL
        END-IF
    END-IF
    MOVE ZERO TO EXPV
    IF P <= LEN
        IF J-TEXT(P:1) = "e" OR J-TEXT(P:1) = "E"
            MOVE "Y" TO IS-REAL
            PERFORM PARSE-EXPONENT
            IF ERR NOT = ZERO
                EXIT PARAGRAPH
            END-IF
        END-IF
    END-IF
    IF IS-REAL = "N"
        PERFORM MAKE-INT
    ELSE
        PERFORM MAKE-REAL
    END-IF.

SCAN-DIGITS.
    PERFORM UNTIL P > LEN
        IF J-TEXT(P:1) < "0" OR J-TEXT(P:1) > "9"
            EXIT PERFORM
        END-IF
        ADD 1 TO P
    END-PERFORM.

PARSE-EXPONENT.
    *> P is at the e: its sign and digits, into EXPV; past six digits it is
    *> out of any range a number is written in
    ADD 1 TO P
    MOVE "N" TO EXP-NEG
    IF P <= LEN
        IF J-TEXT(P:1) = "+"
            ADD 1 TO P
        ELSE
            IF J-TEXT(P:1) = "-"
                MOVE "Y" TO EXP-NEG
                ADD 1 TO P
            END-IF
        END-IF
    END-IF
    MOVE P TO EXP-AT
    PERFORM SCAN-DIGITS
    IF P = EXP-AT
        MOVE E-NUMBER TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE P TO EXP-LAST
    SUBTRACT 1 FROM EXP-LAST
    PERFORM UNTIL EXP-AT >= EXP-LAST
        IF J-TEXT(EXP-AT:1) NOT = "0"
            EXIT PERFORM
        END-IF
        ADD 1 TO EXP-AT
    END-PERFORM
    MOVE P TO L
    SUBTRACT EXP-AT FROM L
    IF L > 6
        MOVE E-NUMBER TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE ALL "0" TO NUM9-TEXT
    MOVE J-TEXT(EXP-AT:L) TO NUM9-TEXT(10 - L:L)
    MOVE ZERO TO EXPV
    ADD NUM9 TO EXPV
    IF EXP-NEG = "Y"
        MOVE ZERO TO A2
        SUBTRACT EXPV FROM A2
        MOVE A2 TO EXPV
    END-IF.

MAKE-INT.
    *> the digits INT-AT to INT-END, signed: up to 9 through a 32-bit number,
    *> up to 18 through a signed decimal field, more as a real
    MOVE INT-END TO L
    SUBTRACT INT-AT FROM L
    SET NJ-INT(N) TO TRUE
    IF L <= 9
        MOVE ALL "0" TO NUM9-TEXT
        MOVE J-TEXT(INT-AT:L) TO NUM9-TEXT(10 - L:L)
        MOVE ZERO TO A
        ADD NUM9 TO A
        IF NEG = "Y"
            MOVE ZERO TO A2
            SUBTRACT A FROM A2
            MOVE A2 TO A
        END-IF
        MOVE ZERO TO NJ-INT-VALUE(N)
        ADD A TO NJ-INT-VALUE(N)
        EXIT PARAGRAPH
    END-IF
    IF L <= 18
        MOVE ALL "0" TO NUM18S-DIGITS
        IF NEG = "Y"
            MOVE "-" TO NUM18S-SIGN
        ELSE
            MOVE "+" TO NUM18S-SIGN
        END-IF
        MOVE J-TEXT(INT-AT:L) TO NUM18S-DIGITS(19 - L:L)
        MOVE NUM18S TO NJ-INT-VALUE(N)
        EXIT PARAGRAPH
    END-IF
    PERFORM FALLBACK-REAL.

MAKE-REAL.
    *> the significant digits - the integer part's, unless it is the 0 alone,
    *> then the fraction's, leading zeros left out when nothing came before -
    *> as the mantissa, and the power of ten that puts its point back
    SET NJ-REAL(N) TO TRUE
    MOVE INT-END TO LI
    SUBTRACT INT-AT FROM LI
    MOVE FRAC-AT TO MS
    IF LI = 1 AND J-TEXT(INT-AT:1) = "0"
        MOVE ZERO TO LI
        PERFORM UNTIL MS >= FRAC-END
            IF J-TEXT(MS:1) NOT = "0"
                EXIT PERFORM
            END-IF
            ADD 1 TO MS
        END-PERFORM
    END-IF
    MOVE FRAC-END TO LF
    SUBTRACT MS FROM LF
    MOVE LI TO SIG
    ADD LF TO SIG
    MOVE FRAC-END TO FRAC-DIGITS
    SUBTRACT FRAC-AT FROM FRAC-DIGITS
    MOVE EXPV TO POW
    SUBTRACT FRAC-DIGITS FROM POW
    IF SIG = 0
        MOVE ZERO TO NJ-INT-VALUE(N) NJ-LEN(N)
        EXIT PARAGRAPH
    END-IF
    MOVE POW TO NJ-LEN(N)
    IF SIG <= 9
        MOVE ALL "0" TO NUM9-TEXT
        IF LI > 0
            MOVE J-TEXT(INT-AT:LI) TO NUM9-TEXT(10 - SIG:LI)
        END-IF
        IF LF > 0
            MOVE J-TEXT(MS:LF) TO NUM9-TEXT(10 - LF:LF)
        END-IF
        MOVE ZERO TO A
        ADD NUM9 TO A
        IF NEG = "Y"
            MOVE ZERO TO A2
            SUBTRACT A FROM A2
            MOVE A2 TO A
        END-IF
        MOVE ZERO TO NJ-INT-VALUE(N)
        ADD A TO NJ-INT-VALUE(N)
        EXIT PARAGRAPH
    END-IF
    IF SIG <= 18
        MOVE ALL "0" TO NUM18S-DIGITS
        IF NEG = "Y"
            MOVE "-" TO NUM18S-SIGN
        ELSE
            MOVE "+" TO NUM18S-SIGN
        END-IF
        IF LI > 0
            MOVE J-TEXT(INT-AT:LI) TO NUM18S-DIGITS(19 - SIG:LI)
        END-IF
        IF LF > 0
            MOVE J-TEXT(MS:LF) TO NUM18S-DIGITS(19 - LF:LF)
        END-IF
        MOVE NUM18S TO NJ-INT-VALUE(N)
        EXIT PARAGRAPH
    END-IF
    PERFORM FALLBACK-REAL.

FALLBACK-REAL.
    *> More significant digits than 18: the C library reads the number as a
    *> double, and its 17 significant digits - enough to give that double
    *> back - become the mantissa. A number too large for a double is refused.
    SET NJ-REAL(N) TO TRUE
    MOVE P TO L
    SUBTRACT NUM-AT FROM L
    IF L > 512
        MOVE E-NUMBER TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE J-TEXT(NUM-AT:L) TO FB-TEXT(1:L)
    MOVE LOW-VALUE TO FB-TEXT(L + 1:1)
    CALL "sscanf" USING BY REFERENCE FB-TEXT BY REFERENCE FB-FORMAT-IN
        BY REFERENCE FB-DOUBLE RETURNING CALL-RESULT
    IF RESULT NOT = 1
        MOVE E-NUMBER TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE SPACES TO FB-OUT
    CALL "snprintf" USING BY REFERENCE FB-OUT BY VALUE 40 BY REFERENCE FB-FORMAT-OUT
        BY VALUE FB-DOUBLE RETURNING CALL-RESULT
    *> [-]d[.ddd][e[+-]dd], at most 17 significant digits; inf or nan is refused
    MOVE 1 TO FB-I
    MOVE "+" TO NUM18S-SIGN
    IF FB-OUT(1:1) = "-"
        MOVE "-" TO NUM18S-SIGN
        ADD 1 TO FB-I
    END-IF
    IF FB-OUT(FB-I:1) < "0" OR FB-OUT(FB-I:1) > "9"
        MOVE E-NUMBER TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE FB-I TO FB-INT-AT
    PERFORM UNTIL FB-OUT(FB-I:1) < "0" OR FB-OUT(FB-I:1) > "9"
        ADD 1 TO FB-I
    END-PERFORM
    COMPUTE FB-INT-LEN = FB-I - FB-INT-AT
    MOVE ZERO TO FB-FRAC-LEN FRAC-DIGITS
    MOVE FB-I TO FB-FRAC-AT
    IF FB-OUT(FB-I:1) = "."
        ADD 1 TO FB-I
        MOVE FB-I TO FB-FRAC-AT
        PERFORM UNTIL FB-OUT(FB-I:1) < "0" OR FB-OUT(FB-I:1) > "9"
            ADD 1 TO FB-I
        END-PERFORM
        COMPUTE FB-FRAC-LEN = FB-I - FB-FRAC-AT
        MOVE FB-FRAC-LEN TO FRAC-DIGITS
    END-IF
    MOVE ZERO TO EXPV
    IF FB-OUT(FB-I:1) = "e"
        ADD 1 TO FB-I
        MOVE "N" TO EXP-NEG
        IF FB-OUT(FB-I:1) = "-"
            MOVE "Y" TO EXP-NEG
        END-IF
        ADD 1 TO FB-I
        PERFORM UNTIL FB-OUT(FB-I:1) < "0" OR FB-OUT(FB-I:1) > "9"
            COMPUTE EXPV = EXPV * 10 + FUNCTION NUMVAL(FB-OUT(FB-I:1))
            ADD 1 TO FB-I
        END-PERFORM
        IF EXP-NEG = "Y"
            COMPUTE EXPV = 0 - EXPV
        END-IF
    END-IF
    *> the significant digits: 0.000ddd keeps only the ddd
    IF FB-INT-LEN = 1 AND FB-OUT(FB-INT-AT:1) = "0"
        MOVE ZERO TO FB-INT-LEN
        PERFORM UNTIL FB-FRAC-LEN = 0
            IF FB-OUT(FB-FRAC-AT:1) NOT = "0"
                EXIT PERFORM
            END-IF
            ADD 1 TO FB-FRAC-AT
            SUBTRACT 1 FROM FB-FRAC-LEN
        END-PERFORM
    END-IF
    MOVE ALL "0" TO NUM18S-DIGITS
    IF FB-INT-LEN > 0
        MOVE FB-OUT(FB-INT-AT:FB-INT-LEN)
            TO NUM18S-DIGITS(19 - FB-INT-LEN - FB-FRAC-LEN:FB-INT-LEN)
    END-IF
    IF FB-FRAC-LEN > 0
        MOVE FB-OUT(FB-FRAC-AT:FB-FRAC-LEN) TO NUM18S-DIGITS(19 - FB-FRAC-LEN:FB-FRAC-LEN)
    END-IF
    MOVE NUM18S TO NJ-INT-VALUE(N)
    COMPUTE NJ-LEN(N) = EXPV - FRAC-DIGITS
    IF NJ-INT-VALUE(N) = ZERO
        MOVE ZERO TO NJ-LEN(N)
    END-IF.

END PROGRAM nec-json-parse.

*> ---------------------------------------------------------------------------
*> nec-json-write: NODE of DOC, and all under it, as compact JSON text added
*> to SINK. A node number that is not one of DOC's writes null.
*>
*> Depth first, with a stack of the containers being written in DOC's work
*> space. A string parse or a builder found nothing to escape in (NJ-STR-PLAIN,
*> NJ-KEY-PLAIN) goes out in one move; any other is escaped byte by byte. A
*> number's digits come without dividing: an integer that fits 32 bits from a
*> cascade of comparisons, four digits at a time from a table at the end; a
*> wider one through a signed decimal field.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-write.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 ONE                 BINARY-LONG VALUE 1.
01 TWO                 BINARY-LONG VALUE 2.
01 THREE               BINARY-LONG VALUE 3.
01 FOUR                BINARY-LONG VALUE 4.
01 FIVE                BINARY-LONG VALUE 5.
01 SIX                 BINARY-LONG VALUE 6.
01 SEVEN               BINARY-LONG VALUE 7.
01 EIGHT               BINARY-LONG VALUE 8.
01 NINE                BINARY-LONG VALUE 9.
01 FORTY-EIGHT         BINARY-LONG VALUE 48.
01 NEW-PTR             USAGE POINTER.
01 NEW-SIZE            BINARY-DOUBLE.
01 NEED                BINARY-LONG.
01 NEED-6              BINARY-LONG.
01 WANT                BINARY-LONG.
01 W                   BINARY-LONG.         *> bytes in the sink
01 N                   BINARY-LONG.         *> the node being written
01 C                   BINARY-LONG.
01 I                   BINARY-LONG.
01 SP                  BINARY-LONG.         *> containers open
01 STACK-NEED          BINARY-LONG.
01 ZERO-LONG           BINARY-LONG VALUE 0.
01 S-AT                BINARY-LONG.         *> a string to write: where and how long
01 S-LEN               BINARY-LONG.
01 S-PLAIN             PIC X.
01 Q                   BINARY-LONG.
01 Q-END               BINARY-LONG.
01 RUN-AT              BINARY-LONG.
01 RUN-LEN             BINARY-LONG.
01 ESC-LEN             BINARY-LONG.
01 CH-X                PIC X.
01 CH-N REDEFINES CH-X BINARY-CHAR UNSIGNED.
01 ESC-CLASSES         PIC X(256) VALUE
        "EEEEEEEEEEEEEEEEEEEEEEEEEEEEEEEE..E............................."
      & "............................E..................................."
      & "................................................................"
      & "................................................................".
01 ESC-TABLE.
   05 ESC-TEXT         PIC X(6) OCCURS 256.
01 ESC-SIZES.
   05 ESC-SIZE         BINARY-LONG OCCURS 256.
01 HEX-DIGITS          PIC X(16) VALUE "0123456789abcdef".

*> numbers
01 IV                  BINARY-DOUBLE.
01 IV-PARTS REDEFINES IV.
   05 IV-LO            BINARY-LONG.
   05 IV-HI            BINARY-LONG.
01 A                   BINARY-LONG.
01 K                   BINARY-LONG.
01 NEG                 PIC X.
01 DIGBUF              PIC X(24).
01 ND                  BINARY-LONG.
01 XBUF                PIC X(24).          *> a real's exponent's digits
01 XND                 BINARY-LONG.
01 X                   BINARY-LONG.
01 POW                 BINARY-LONG.
01 PP                  BINARY-LONG.
01 RL                  BINARY-LONG.
01 NUM19S-TEXT.
   05 NUM19S-SIGN      PIC X.
   05 NUM19S-DIGITS    PIC X(19).
01 NUM19S REDEFINES NUM19S-TEXT PIC S9(19) SIGN LEADING SEPARATE.
*> four digits for each number below 10000: "0000" to "9999"
01 QUAD-TABLE.
   05 QUAD             PIC X(4) OCCURS 10000.
*> d x 10 ** k for k 4 to 8 (rows 4 to 8) and d 1 to 9
01 MUL-LIST.
   05 FILLER BINARY-LONG OCCURS 27 VALUE 0.
   05 FILLER BINARY-LONG VALUE 10000.
   05 FILLER BINARY-LONG VALUE 20000.
   05 FILLER BINARY-LONG VALUE 30000.
   05 FILLER BINARY-LONG VALUE 40000.
   05 FILLER BINARY-LONG VALUE 50000.
   05 FILLER BINARY-LONG VALUE 60000.
   05 FILLER BINARY-LONG VALUE 70000.
   05 FILLER BINARY-LONG VALUE 80000.
   05 FILLER BINARY-LONG VALUE 90000.
   05 FILLER BINARY-LONG VALUE 100000.
   05 FILLER BINARY-LONG VALUE 200000.
   05 FILLER BINARY-LONG VALUE 300000.
   05 FILLER BINARY-LONG VALUE 400000.
   05 FILLER BINARY-LONG VALUE 500000.
   05 FILLER BINARY-LONG VALUE 600000.
   05 FILLER BINARY-LONG VALUE 700000.
   05 FILLER BINARY-LONG VALUE 800000.
   05 FILLER BINARY-LONG VALUE 900000.
   05 FILLER BINARY-LONG VALUE 1000000.
   05 FILLER BINARY-LONG VALUE 2000000.
   05 FILLER BINARY-LONG VALUE 3000000.
   05 FILLER BINARY-LONG VALUE 4000000.
   05 FILLER BINARY-LONG VALUE 5000000.
   05 FILLER BINARY-LONG VALUE 6000000.
   05 FILLER BINARY-LONG VALUE 7000000.
   05 FILLER BINARY-LONG VALUE 8000000.
   05 FILLER BINARY-LONG VALUE 9000000.
   05 FILLER BINARY-LONG VALUE 10000000.
   05 FILLER BINARY-LONG VALUE 20000000.
   05 FILLER BINARY-LONG VALUE 30000000.
   05 FILLER BINARY-LONG VALUE 40000000.
   05 FILLER BINARY-LONG VALUE 50000000.
   05 FILLER BINARY-LONG VALUE 60000000.
   05 FILLER BINARY-LONG VALUE 70000000.
   05 FILLER BINARY-LONG VALUE 80000000.
   05 FILLER BINARY-LONG VALUE 90000000.
   05 FILLER BINARY-LONG VALUE 100000000.
   05 FILLER BINARY-LONG VALUE 200000000.
   05 FILLER BINARY-LONG VALUE 300000000.
   05 FILLER BINARY-LONG VALUE 400000000.
   05 FILLER BINARY-LONG VALUE 500000000.
   05 FILLER BINARY-LONG VALUE 600000000.
   05 FILLER BINARY-LONG VALUE 700000000.
   05 FILLER BINARY-LONG VALUE 800000000.
   05 FILLER BINARY-LONG VALUE 900000000.
   05 FILLER BINARY-LONG OCCURS 9 VALUE 0.
01 MUL-TABLE REDEFINES MUL-LIST.
   05 MUL-ROW OCCURS 9.
      10 MUL           BINARY-LONG OCCURS 9.
01 SET-UP-DONE         PIC X VALUE "N".
01 D1                  BINARY-LONG.
01 D2                  BINARY-LONG.
01 D3                  BINARY-LONG.
01 D4                  BINARY-LONG.
01 DIGIT-CHARS         PIC X(10) VALUE "0123456789".

LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
COPY "nec-json-nodes.cpy".
01 J-NODE              BINARY-LONG.
01 J-SINK.
   COPY "nec-sink.cpy".
01 J-OUT               PIC X(268435456).
01 J-FRAMES.
   05 J-FRAME OCCURS 33554432.
      10 JF-NODE       BINARY-LONG.
      10 JF-NEXT       BINARY-LONG.

PROCEDURE DIVISION USING J-DOC J-NODE J-SINK.
WRITE-MAIN.
    IF SET-UP-DONE NOT = "Y"
        PERFORM SET-UP
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR
    SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR
    SET ADDRESS OF NJ-BYTES TO NJ-BYTES-PTR
    SET ADDRESS OF J-OUT TO NS-PTR
    MOVE NS-LEN TO W
    MOVE J-NODE TO N
    IF N < 1 OR N > NJ-NODE-COUNT
        MOVE 8 TO NEED
        PERFORM ROOM
        MOVE "null" TO J-OUT(W + 1:4)
        ADD 4 TO W
        MOVE W TO NS-LEN
        GOBACK
    END-IF
    MOVE ZERO TO SP
    SET ADDRESS OF J-FRAMES TO NJ-STACK-PTR
    PERFORM NODE-NEED
    PERFORM ROOM
    PERFORM WRITE-VALUE
    PERFORM UNTIL SP = 0
        MOVE JF-NODE(SP) TO C
        MOVE JF-NEXT(SP) TO I
        IF I >= NJ-LEN(C)
            MOVE TWO TO NEED
            PERFORM ROOM
            IF NJ-OBJECT(C)
                MOVE "}" TO J-OUT(W + 1:1)
            ELSE
                MOVE "]" TO J-OUT(W + 1:1)
            END-IF
            ADD 1 TO W
            SUBTRACT 1 FROM SP
        ELSE
            ADD 1 TO JF-NEXT(SP)
            MOVE NJ-SLOT(NJ-AT(C) + I) TO N
            PERFORM NODE-NEED
            PERFORM ROOM
            IF I > 0
                MOVE "," TO J-OUT(W + 1:1)
                ADD 1 TO W
            END-IF
            IF NJ-OBJECT(C)
                MOVE NJ-KEY-AT(N) TO S-AT
                MOVE NJ-KEY-LEN(N) TO S-LEN
                MOVE NJ-KEY-PLAIN(N) TO S-PLAIN
                PERFORM WRITE-STRING
                MOVE ":" TO J-OUT(W + 1:1)
                ADD 1 TO W
            END-IF
            PERFORM WRITE-VALUE
        END-IF
    END-PERFORM
    MOVE W TO NS-LEN
    GOBACK.

SET-UP.
    *> "0000" to "9999"; how each byte that must be escaped is written
    MOVE ZERO TO I
    PERFORM VARYING D1 FROM 1 BY 1 UNTIL D1 > 10
      PERFORM VARYING D2 FROM 1 BY 1 UNTIL D2 > 10
        PERFORM VARYING D3 FROM 1 BY 1 UNTIL D3 > 10
          PERFORM VARYING D4 FROM 1 BY 1 UNTIL D4 > 10
            ADD 1 TO I
            MOVE DIGIT-CHARS(D1:1) TO QUAD(I)(1:1)
            MOVE DIGIT-CHARS(D2:1) TO QUAD(I)(2:1)
            MOVE DIGIT-CHARS(D3:1) TO QUAD(I)(3:1)
            MOVE DIGIT-CHARS(D4:1) TO QUAD(I)(4:1)
          END-PERFORM
        END-PERFORM
      END-PERFORM
    END-PERFORM
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 256
        MOVE SPACES TO ESC-TEXT(I)
        MOVE ZERO TO ESC-SIZE(I)
    END-PERFORM
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 32
        MOVE "\u00" TO ESC-TEXT(I)(1:4)
        COMPUTE D1 = (I - 1) / 16 + 1
        COMPUTE D2 = FUNCTION MOD(I - 1, 16) + 1
        MOVE HEX-DIGITS(D1:1) TO ESC-TEXT(I)(5:1)
        MOVE HEX-DIGITS(D2:1) TO ESC-TEXT(I)(6:1)
        MOVE 6 TO ESC-SIZE(I)
    END-PERFORM
    MOVE "\b" TO ESC-TEXT(9)
    MOVE 2 TO ESC-SIZE(9)
    MOVE "\t" TO ESC-TEXT(10)
    MOVE 2 TO ESC-SIZE(10)
    MOVE "\n" TO ESC-TEXT(11)
    MOVE 2 TO ESC-SIZE(11)
    MOVE "\f" TO ESC-TEXT(13)
    MOVE 2 TO ESC-SIZE(13)
    MOVE "\r" TO ESC-TEXT(14)
    MOVE 2 TO ESC-SIZE(14)
    MOVE '\"' TO ESC-TEXT(35)
    MOVE 2 TO ESC-SIZE(35)
    MOVE "\\" TO ESC-TEXT(93)
    MOVE 2 TO ESC-SIZE(93)
    MOVE "Y" TO SET-UP-DONE.

ROOM.
    *> room in the sink for NEED more bytes
    MOVE W TO WANT
    ADD NEED TO WANT
    IF WANT > NS-CAP
        PERFORM GROW-SINK
    END-IF.

GROW-SINK.
    MOVE NS-CAP TO NEED
    ADD NS-CAP TO NEED
    IF NEED < WANT
        MOVE WANT TO NEED
    END-IF
    IF NEED < 4096
        MOVE 4096 TO NEED
    END-IF
    MOVE ZERO TO NEW-SIZE
    ADD NEED TO NEW-SIZE
    CALL "realloc" USING BY VALUE NS-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
    IF NEW-PTR = NULL
        DISPLAY "nec-json-write: out of memory" UPON SYSERR
        STOP RUN
    END-IF
    SET NS-PTR TO NEW-PTR
    MOVE NEED TO NS-CAP
    SET ADDRESS OF J-OUT TO NS-PTR.

NODE-NEED.
    *> the most node N can take, its key and a comma before it included: six
    *> bytes for each byte of key or string (\u00XX), and room for the rest
    MOVE FORTY-EIGHT TO NEED
    IF NJ-STRING(N)
        MOVE NJ-LEN(N) TO NEED-6
        ADD NEED-6 TO NEED-6
        ADD NJ-LEN(N) TO NEED-6
        ADD NEED-6 TO NEED-6
        ADD NEED-6 TO NEED
    END-IF
    MOVE NJ-KEY-LEN(N) TO NEED-6
    ADD NEED-6 TO NEED-6
    ADD NJ-KEY-LEN(N) TO NEED-6
    ADD NEED-6 TO NEED-6
    ADD NEED-6 TO NEED.

WRITE-VALUE.
    *> node N, room made by the caller: a scalar whole, a container its
    *> opening bracket (and a frame for its children, or its closing bracket
    *> when it has none)
    EVALUATE NJ-TYPE(N)
        WHEN "s"
            MOVE NJ-AT(N) TO S-AT
            MOVE NJ-LEN(N) TO S-LEN
            MOVE NJ-STR-PLAIN(N) TO S-PLAIN
            PERFORM WRITE-STRING
        WHEN "i"
            PERFORM WRITE-INT
        WHEN "o"
            MOVE "{" TO J-OUT(W + 1:1)
            ADD 1 TO W
            IF NJ-LEN(N) = 0
                MOVE "}" TO J-OUT(W + 1:1)
                ADD 1 TO W
            ELSE
                PERFORM PUSH-FRAME
            END-IF
        WHEN "a"
            MOVE "[" TO J-OUT(W + 1:1)
            ADD 1 TO W
            IF NJ-LEN(N) = 0
                MOVE "]" TO J-OUT(W + 1:1)
                ADD 1 TO W
            ELSE
                PERFORM PUSH-FRAME
            END-IF
        WHEN "r"
            PERFORM WRITE-REAL
        WHEN "t"
            MOVE "true" TO J-OUT(W + 1:4)
            ADD 4 TO W
        WHEN "f"
            MOVE "false" TO J-OUT(W + 1:5)
            ADD 5 TO W
        WHEN OTHER
            MOVE "null" TO J-OUT(W + 1:4)
            ADD 4 TO W
    END-EVALUATE.

PUSH-FRAME.
    ADD 1 TO SP
    MOVE SP TO STACK-NEED
    ADD SP TO STACK-NEED
    IF STACK-NEED > NJ-STACK-CAP
        ADD 64 TO STACK-NEED
        CALL "nec-json-room" USING J-DOC BY CONTENT ZERO-LONG ZERO-LONG ZERO-LONG
            BY REFERENCE STACK-NEED
        IF NJ-ERROR NOT = ZERO
            DISPLAY "nec-json-write: out of memory" UPON SYSERR
            STOP RUN
        END-IF
        SET ADDRESS OF J-FRAMES TO NJ-STACK-PTR
    END-IF
    MOVE N TO JF-NODE(SP)
    MOVE ZERO TO JF-NEXT(SP).

WRITE-STRING.
    *> S-LEN bytes at S-AT, quoted; room is made by the caller
    MOVE '"' TO J-OUT(W + 1:1)
    ADD 1 TO W
    IF S-PLAIN = "P"
        IF S-LEN > 0
            MOVE NJ-BYTES(S-AT:S-LEN) TO J-OUT(W + 1:S-LEN)
            ADD S-LEN TO W
        END-IF
    ELSE
        PERFORM WRITE-ESCAPED
    END-IF
    MOVE '"' TO J-OUT(W + 1:1)
    ADD 1 TO W.

WRITE-ESCAPED.
    MOVE S-AT TO Q
    MOVE S-AT TO RUN-AT
    MOVE S-AT TO Q-END
    ADD S-LEN TO Q-END
    PERFORM UNTIL Q >= Q-END
        MOVE NJ-BYTES(Q:1) TO CH-X
        IF ESC-CLASSES(CH-N + 1:1) = "E"
            MOVE Q TO RUN-LEN
            SUBTRACT RUN-AT FROM RUN-LEN
            IF RUN-LEN > 0
                MOVE NJ-BYTES(RUN-AT:RUN-LEN) TO J-OUT(W + 1:RUN-LEN)
                ADD RUN-LEN TO W
            END-IF
            MOVE ESC-SIZE(CH-N + 1) TO ESC-LEN
            MOVE ESC-TEXT(CH-N + 1)(1:ESC-LEN) TO J-OUT(W + 1:ESC-LEN)
            ADD ESC-LEN TO W
            MOVE Q TO RUN-AT
            ADD 1 TO RUN-AT
        END-IF
        ADD 1 TO Q
    END-PERFORM
    MOVE Q-END TO RUN-LEN
    SUBTRACT RUN-AT FROM RUN-LEN
    IF RUN-LEN > 0
        MOVE NJ-BYTES(RUN-AT:RUN-LEN) TO J-OUT(W + 1:RUN-LEN)
        ADD RUN-LEN TO W
    END-IF.

WRITE-INT.
    MOVE NJ-INT-VALUE(N) TO IV
    PERFORM DIGITS-OF-IV
    IF NEG = "Y"
        MOVE "-" TO J-OUT(W + 1:1)
        ADD 1 TO W
    END-IF
    MOVE DIGBUF(1:ND) TO J-OUT(W + 1:ND)
    ADD ND TO W.

WRITE-REAL.
    *> NJ-INT-VALUE x 10 ** NJ-LEN: plain when its first digit's place is
    *> between 10 ** -5 and 10 ** 16, else d.ddde+x; always with a point or an
    *> e, so that it reads back as a real
    MOVE NJ-INT-VALUE(N) TO IV
    IF IV = ZERO
        MOVE "0.0" TO J-OUT(W + 1:3)
        ADD 3 TO W
        EXIT PARAGRAPH
    END-IF
    PERFORM DIGITS-OF-IV
    IF NEG = "Y"
        MOVE "-" TO J-OUT(W + 1:1)
        ADD 1 TO W
    END-IF
    MOVE NJ-LEN(N) TO POW
    MOVE ND TO X
    SUBTRACT 1 FROM X
    ADD POW TO X
    IF X < -5 OR X > 16
        MOVE DIGBUF(1:1) TO J-OUT(W + 1:1)
        MOVE "." TO J-OUT(W + 2:1)
        ADD 2 TO W
        IF ND > 1
            MOVE ND TO RL
            SUBTRACT 1 FROM RL
            MOVE DIGBUF(2:RL) TO J-OUT(W + 1:RL)
            ADD RL TO W
        ELSE
            MOVE "0" TO J-OUT(W + 1:1)
            ADD 1 TO W
        END-IF
        MOVE "e" TO J-OUT(W + 1:1)
        ADD 1 TO W
        IF X < 0
            MOVE "-" TO J-OUT(W + 1:1)
            ADD 1 TO W
            MOVE ZERO TO A
            SUBTRACT X FROM A
        ELSE
            MOVE X TO A
        END-IF
        PERFORM DIGITS-OF-A
        MOVE DIGBUF(1:ND) TO J-OUT(W + 1:ND)
        ADD ND TO W
        EXIT PARAGRAPH
    END-IF
    IF POW >= 0
        MOVE DIGBUF(1:ND) TO J-OUT(W + 1:ND)
        ADD ND TO W
        IF POW > 0
            MOVE ALL "0" TO J-OUT(W + 1:POW)
            ADD POW TO W
        END-IF
        MOVE ".0" TO J-OUT(W + 1:2)
        ADD 2 TO W
        EXIT PARAGRAPH
    END-IF
    MOVE ND TO PP
    ADD POW TO PP
    IF PP > 0
        MOVE DIGBUF(1:PP) TO J-OUT(W + 1:PP)
        ADD PP TO W
        MOVE "." TO J-OUT(W + 1:1)
        ADD 1 TO W
        MOVE ND TO RL
        SUBTRACT PP FROM RL
        MOVE DIGBUF(PP + 1:RL) TO J-OUT(W + 1:RL)
        ADD RL TO W
    ELSE
        MOVE "0." TO J-OUT(W + 1:2)
        ADD 2 TO W
        IF PP < 0
            MOVE ZERO TO RL
            SUBTRACT PP FROM RL
            MOVE ALL "0" TO J-OUT(W + 1:RL)
            ADD RL TO W
        END-IF
        MOVE DIGBUF(1:ND) TO J-OUT(W + 1:ND)
        ADD ND TO W
    END-IF.

DIGITS-OF-IV.
    *> IV's digits into DIGBUF(1:ND), its sign into NEG. Within 32 bits they
    *> come from DIGITS-OF-A; a wider number goes through a decimal field.
    MOVE "N" TO NEG
    IF IV-HI = 0 AND IV-LO >= 0
        MOVE IV-LO TO A
        PERFORM DIGITS-OF-A
        EXIT PARAGRAPH
    END-IF
    IF IV-HI = -1 AND IV-LO < 0 AND IV-LO > -2147483648
        MOVE "Y" TO NEG
        MOVE ZERO TO A
        SUBTRACT IV-LO FROM A
        PERFORM DIGITS-OF-A
        EXIT PARAGRAPH
    END-IF
    MOVE IV TO NUM19S
    IF NUM19S-SIGN = "-"
        MOVE "Y" TO NEG
    END-IF
    MOVE 1 TO K
    PERFORM UNTIL K >= 19
        IF NUM19S-DIGITS(K:1) NOT = "0"
            EXIT PERFORM
        END-IF
        ADD 1 TO K
    END-PERFORM
    MOVE 20 TO ND
    SUBTRACT K FROM ND
    MOVE NUM19S-DIGITS(K:ND) TO DIGBUF(1:ND).

DIGITS-OF-A.
    *> A (0 to 2^31 - 1) in decimal, into DIGBUF(1:ND), with no divisions:
    *> below 10000 straight from the table; above, each digit from 10 ** 9
    *> down to 10 ** 4 by comparisons with its multiples, then the last four
    *> from the table
    IF A < 10000
        EVALUATE TRUE
            WHEN A < 10
                MOVE ONE TO ND
            WHEN A < 100
                MOVE TWO TO ND
            WHEN A < 1000
                MOVE THREE TO ND
            WHEN OTHER
                MOVE FOUR TO ND
        END-EVALUATE
        MOVE QUAD(A + 1)(5 - ND:ND) TO DIGBUF(1:ND)
        EXIT PARAGRAPH
    END-IF
    EVALUATE TRUE
        WHEN A < 100000
            MOVE FOUR TO K
        WHEN A < 1000000
            MOVE FIVE TO K
        WHEN A < 10000000
            MOVE SIX TO K
        WHEN A < 100000000
            MOVE SEVEN TO K
        WHEN A < 1000000000
            MOVE EIGHT TO K
        WHEN OTHER
            MOVE NINE TO K
    END-EVALUATE
    MOVE ZERO TO ND
    IF K = 9
        *> 10 ** 9: 0, 1 or 2 below 2^31
        ADD 1 TO ND
        EVALUATE TRUE
            WHEN A >= 2000000000
                MOVE "2" TO DIGBUF(ND:1)
                SUBTRACT 2000000000 FROM A
            WHEN A >= 1000000000
                MOVE "1" TO DIGBUF(ND:1)
                SUBTRACT 1000000000 FROM A
            WHEN OTHER
                MOVE "0" TO DIGBUF(ND:1)
        END-EVALUATE
        MOVE EIGHT TO K
    END-IF
    PERFORM UNTIL K < 4
        PERFORM CASCADE-DIGIT
        SUBTRACT 1 FROM K
    END-PERFORM
    MOVE QUAD(A + 1) TO DIGBUF(ND + 1:4)
    ADD 4 TO ND.

CASCADE-DIGIT.
    *> the digit of A at 10 ** K, below 10 ** (K + 1): A is left without it
    ADD 1 TO ND
    IF A < MUL(K, 5)
        IF A < MUL(K, 2)
            IF A < MUL(K, 1)
                MOVE "0" TO DIGBUF(ND:1)
            ELSE
                MOVE "1" TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 1) FROM A
            END-IF
        ELSE
            IF A < MUL(K, 3)
                MOVE "2" TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 2) FROM A
            ELSE
                IF A < MUL(K, 4)
                    MOVE "3" TO DIGBUF(ND:1)
                    SUBTRACT MUL(K, 3) FROM A
                ELSE
                    MOVE "4" TO DIGBUF(ND:1)
                    SUBTRACT MUL(K, 4) FROM A
                END-IF
            END-IF
        END-IF
    ELSE
        IF A < MUL(K, 7)
            IF A < MUL(K, 6)
                MOVE "5" TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 5) FROM A
            ELSE
                MOVE "6" TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 6) FROM A
            END-IF
        ELSE
            IF A < MUL(K, 8)
                MOVE "7" TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 7) FROM A
            ELSE
                IF A < MUL(K, 9)
                    MOVE "8" TO DIGBUF(ND:1)
                    SUBTRACT MUL(K, 8) FROM A
                ELSE
                    MOVE "9" TO DIGBUF(ND:1)
                    SUBTRACT MUL(K, 9) FROM A
                END-IF
            END-IF
        END-IF
    END-IF.

END PROGRAM nec-json-write.

*> ---------------------------------------------------------------------------
*> nec-json-new: a node of TYPE (one of the NJ-TYPE codes: n f t i r s a o)
*> with no parent, empty or zero; its number in NODE.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-new.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 ONE                 BINARY-LONG VALUE 1.
01 ZERO-LONG           BINARY-LONG VALUE 0.
01 N                   BINARY-LONG.
LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
COPY "nec-json-nodes.cpy".
01 J-TYPE              PIC X.
01 J-NODE              BINARY-LONG.
PROCEDURE DIVISION USING J-DOC J-TYPE J-NODE.
NEW-MAIN.
    MOVE ZERO TO J-NODE
    CALL "nec-json-room" USING J-DOC BY CONTENT ONE ZERO-LONG ZERO-LONG ZERO-LONG
    IF NJ-ERROR NOT = ZERO
        GOBACK
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR
    ADD 1 TO NJ-NODE-COUNT
    MOVE NJ-NODE-COUNT TO N
    MOVE J-TYPE TO NJ-TYPE(N)
    MOVE "P" TO NJ-KEY-PLAIN(N) NJ-STR-PLAIN(N)
    MOVE ZERO TO NJ-KEY-AT(N) NJ-KEY-LEN(N) NJ-LEN(N) NJ-INT-VALUE(N)
    MOVE N TO J-NODE
    GOBACK.
END PROGRAM nec-json-new.

*> ---------------------------------------------------------------------------
*> nec-json-add: a node of TYPE added as the last child of PARENT, an array
*> or an object; KEY(1:KEY-LEN) is its key in an object (KEY-LEN 0 in an
*> array). The parent's children are moved to the end of the slots first,
*> unless they are there already. Its number in NODE, 0 when PARENT is not a
*> container of DOC's.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-add.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 ONE                 BINARY-LONG VALUE 1.
01 ZERO-LONG           BINARY-LONG VALUE 0.
01 N                   BINARY-LONG.
01 PAR                 BINARY-LONG.
01 CNT                 BINARY-LONG.
01 NEED-SLOTS          BINARY-LONG.
01 LAST-AT             BINARY-LONG.
01 I                   BINARY-LONG.
01 CH-X                PIC X.
01 CH-N REDEFINES CH-X BINARY-CHAR UNSIGNED.
01 ESC-CLASSES         PIC X(256) VALUE
        "EEEEEEEEEEEEEEEEEEEEEEEEEEEEEEEE..E............................."
      & "............................E..................................."
      & "................................................................"
      & "................................................................".
LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
COPY "nec-json-nodes.cpy".
01 J-PARENT            BINARY-LONG.
01 J-KEY               PIC X(268435456).
01 J-KEY-LEN           BINARY-LONG.
01 J-TYPE              PIC X.
01 J-NODE              BINARY-LONG.
PROCEDURE DIVISION USING J-DOC J-PARENT J-KEY J-KEY-LEN J-TYPE J-NODE.
ADD-MAIN.
    MOVE ZERO TO J-NODE
    MOVE J-PARENT TO PAR
    IF PAR < 1 OR PAR > NJ-NODE-COUNT
        GOBACK
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR
    IF NOT NJ-ARRAY(PAR) AND NOT NJ-OBJECT(PAR)
        GOBACK
    END-IF
    MOVE NJ-LEN(PAR) TO NEED-SLOTS
    ADD 1 TO NEED-SLOTS
    CALL "nec-json-room" USING J-DOC ONE NEED-SLOTS J-KEY-LEN ZERO-LONG
    IF NJ-ERROR NOT = ZERO
        GOBACK
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR
    SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR
    SET ADDRESS OF NJ-BYTES TO NJ-BYTES-PTR
    ADD 1 TO NJ-NODE-COUNT
    MOVE NJ-NODE-COUNT TO N
    MOVE J-TYPE TO NJ-TYPE(N)
    MOVE "P" TO NJ-KEY-PLAIN(N) NJ-STR-PLAIN(N)
    MOVE ZERO TO NJ-KEY-AT(N) NJ-KEY-LEN(N) NJ-LEN(N) NJ-INT-VALUE(N)
    IF J-KEY-LEN > 0
        MOVE NJ-BYTE-COUNT TO NJ-KEY-AT(N)
        ADD 1 TO NJ-KEY-AT(N)
        MOVE J-KEY-LEN TO NJ-KEY-LEN(N)
        MOVE J-KEY(1:J-KEY-LEN) TO NJ-BYTES(NJ-KEY-AT(N):J-KEY-LEN)
        ADD J-KEY-LEN TO NJ-BYTE-COUNT
        PERFORM VARYING I FROM 1 BY 1 UNTIL I > J-KEY-LEN
            MOVE J-KEY(I:1) TO CH-X
            IF ESC-CLASSES(CH-N + 1:1) = "E"
                MOVE SPACE TO NJ-KEY-PLAIN(N)
                EXIT PERFORM
            END-IF
        END-PERFORM
    END-IF
    *> the parent's children last in the slots, then this one after them
    MOVE NJ-LEN(PAR) TO CNT
    IF CNT = 0
        MOVE NJ-SLOT-COUNT TO NJ-AT(PAR)
        ADD 1 TO NJ-AT(PAR)
    ELSE
        MOVE NJ-AT(PAR) TO LAST-AT
        ADD CNT TO LAST-AT
        SUBTRACT 1 FROM LAST-AT
        IF LAST-AT NOT = NJ-SLOT-COUNT
            PERFORM VARYING I FROM 1 BY 1 UNTIL I > CNT
                MOVE NJ-SLOT(NJ-AT(PAR) + I - 1) TO NJ-SLOT(NJ-SLOT-COUNT + I)
            END-PERFORM
            MOVE NJ-SLOT-COUNT TO NJ-AT(PAR)
            ADD 1 TO NJ-AT(PAR)
            ADD CNT TO NJ-SLOT-COUNT
        END-IF
    END-IF
    ADD 1 TO NJ-SLOT-COUNT
    MOVE N TO NJ-SLOT(NJ-SLOT-COUNT)
    ADD 1 TO NJ-LEN(PAR)
    MOVE N TO J-NODE
    GOBACK.
END PROGRAM nec-json-add.

*> ---------------------------------------------------------------------------
*> nec-json-set-string: NODE becomes the string TEXT(1:TEXT-LEN), copied.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-set-string.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 ZERO-LONG           BINARY-LONG VALUE 0.
01 N                   BINARY-LONG.
01 I                   BINARY-LONG.
01 CH-X                PIC X.
01 CH-N REDEFINES CH-X BINARY-CHAR UNSIGNED.
01 ESC-CLASSES         PIC X(256) VALUE
        "EEEEEEEEEEEEEEEEEEEEEEEEEEEEEEEE..E............................."
      & "............................E..................................."
      & "................................................................"
      & "................................................................".
LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
COPY "nec-json-nodes.cpy".
01 J-NODE              BINARY-LONG.
01 J-TEXT              PIC X(268435456).
01 J-LEN               BINARY-LONG.
PROCEDURE DIVISION USING J-DOC J-NODE J-TEXT J-LEN.
SET-STRING-MAIN.
    MOVE J-NODE TO N
    IF N < 1 OR N > NJ-NODE-COUNT
        GOBACK
    END-IF
    CALL "nec-json-room" USING J-DOC BY CONTENT ZERO-LONG ZERO-LONG
        BY REFERENCE J-LEN BY CONTENT ZERO-LONG
    IF NJ-ERROR NOT = ZERO
        GOBACK
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR
    SET ADDRESS OF NJ-BYTES TO NJ-BYTES-PTR
    SET NJ-STRING(N) TO TRUE
    MOVE "P" TO NJ-STR-PLAIN(N)
    MOVE ZERO TO NJ-INT-VALUE(N)
    MOVE NJ-BYTE-COUNT TO NJ-AT(N)
    ADD 1 TO NJ-AT(N)
    MOVE J-LEN TO NJ-LEN(N)
    IF J-LEN > 0
        MOVE J-TEXT(1:J-LEN) TO NJ-BYTES(NJ-AT(N):J-LEN)
        ADD J-LEN TO NJ-BYTE-COUNT
        PERFORM VARYING I FROM 1 BY 1 UNTIL I > J-LEN
            MOVE J-TEXT(I:1) TO CH-X
            IF ESC-CLASSES(CH-N + 1:1) = "E"
                MOVE SPACE TO NJ-STR-PLAIN(N)
                EXIT PERFORM
            END-IF
        END-PERFORM
    END-IF
    GOBACK.
END PROGRAM nec-json-set-string.

*> ---------------------------------------------------------------------------
*> nec-json-find: the member of OBJECT whose key is KEY(1:KEY-LEN), in NODE;
*> 0 when there is none.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-find.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 OBJ                 BINARY-LONG.
01 I                   BINARY-LONG.
01 M                   BINARY-LONG.
LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
COPY "nec-json-nodes.cpy".
01 J-OBJECT            BINARY-LONG.
01 J-KEY               PIC X(268435456).
01 J-KEY-LEN           BINARY-LONG.
01 J-NODE              BINARY-LONG.
PROCEDURE DIVISION USING J-DOC J-OBJECT J-KEY J-KEY-LEN J-NODE.
FIND-MAIN.
    MOVE ZERO TO J-NODE
    MOVE J-OBJECT TO OBJ
    IF OBJ < 1 OR OBJ > NJ-NODE-COUNT
        GOBACK
    END-IF
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR
    SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR
    SET ADDRESS OF NJ-BYTES TO NJ-BYTES-PTR
    IF NOT NJ-OBJECT(OBJ)
        GOBACK
    END-IF
    PERFORM VARYING I FROM 0 BY 1 UNTIL I >= NJ-LEN(OBJ)
        MOVE NJ-SLOT(NJ-AT(OBJ) + I) TO M
        IF NJ-KEY-LEN(M) = J-KEY-LEN
            IF J-KEY-LEN = 0
                MOVE M TO J-NODE
                GOBACK
            END-IF
            IF NJ-BYTES(NJ-KEY-AT(M):J-KEY-LEN) = J-KEY(1:J-KEY-LEN)
                MOVE M TO J-NODE
                GOBACK
            END-IF
        END-IF
    END-PERFORM
    GOBACK.
END PROGRAM nec-json-find.

*> ---------------------------------------------------------------------------
*> nec-json-free: DOC's memory given back; DOC is empty, as new.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-free.
DATA DIVISION.
LINKAGE SECTION.
01 J-DOC.
   COPY "nec-json.cpy".
PROCEDURE DIVISION USING J-DOC.
FREE-MAIN.
    IF NJ-NODES-PTR NOT = NULL
        CALL "free" USING BY VALUE NJ-NODES-PTR
    END-IF
    IF NJ-SLOTS-PTR NOT = NULL
        CALL "free" USING BY VALUE NJ-SLOTS-PTR
    END-IF
    IF NJ-BYTES-PTR NOT = NULL
        CALL "free" USING BY VALUE NJ-BYTES-PTR
    END-IF
    IF NJ-STACK-PTR NOT = NULL
        CALL "free" USING BY VALUE NJ-STACK-PTR
    END-IF
    SET NJ-NODES-PTR NJ-SLOTS-PTR NJ-BYTES-PTR NJ-STACK-PTR TO NULL
    MOVE ZERO TO NJ-ROOT NJ-ERROR NJ-ERROR-AT NJ-NODE-COUNT NJ-NODE-CAP
        NJ-SLOT-COUNT NJ-SLOT-CAP NJ-BYTE-COUNT NJ-BYTE-CAP NJ-STACK-CAP
    GOBACK.
END PROGRAM nec-json-free.
