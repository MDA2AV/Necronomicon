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
*> Written for what GnuCOBOL compiles to plain C. Reading and writing run as
*> state machines of paragraphs joined by GO TO, a jump, where a PERFORM would
*> push a frame and return through an indirect one. What runs for every byte
*> or node keeps to binary subscripts, reference modification, comparisons
*> with literals, ADD and SUBTRACT of 32-bit values and MOVEs between items of
*> one size, and these programs hold no decimal arithmetic at all: a program
*> with any COMPUTE, MULTIPLY or DIVIDE in it allocates GMP numbers on every
*> call, used or not. Nor does anything move a literal into a reference-
*> modified item (libcob's cob_move): the bytes written are fields.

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
78 MAX-ENTRIES         VALUE 80000000.      *> 24 bytes each still within 2^31
01 WANT                BINARY-LONG.
01 CAP-NOW             BINARY-LONG.
01 NEW-CAP             BINARY-LONG.
01 BYTES-32            BINARY-LONG.
01 BYTES-8             BINARY-LONG.
01 NEW-SIZE            BINARY-DOUBLE.
01 NEW-PTR             USAGE POINTER.
01 SIXTY-FOUR          BINARY-LONG VALUE 64.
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
        *> 24 bytes a node: 8 + 16
        MOVE NEW-CAP TO BYTES-32
        ADD BYTES-32 TO BYTES-32
        ADD BYTES-32 TO BYTES-32
        ADD BYTES-32 TO BYTES-32
        MOVE BYTES-32 TO BYTES-8
        ADD BYTES-8 TO BYTES-32
        ADD BYTES-8 TO BYTES-32
        MOVE ZERO TO NEW-SIZE
        ADD BYTES-32 TO NEW-SIZE
        CALL "realloc" USING BY VALUE NJ-NODES-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            GO TO OUT-OF-MEMORY
        END-IF
        SET NJ-NODES-PTR TO NEW-PTR
        MOVE NEW-CAP TO NJ-NODE-CAP
    END-IF
    MOVE NJ-SLOT-COUNT TO WANT
    ADD NEED-SLOTS TO WANT
    IF WANT > NJ-SLOT-CAP
        MOVE NJ-SLOT-CAP TO CAP-NOW
        PERFORM NEW-CAPACITY
        PERFORM SIZE-TIMES-4
        CALL "realloc" USING BY VALUE NJ-SLOTS-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            GO TO OUT-OF-MEMORY
        END-IF
        SET NJ-SLOTS-PTR TO NEW-PTR
        MOVE NEW-CAP TO NJ-SLOT-CAP
    END-IF
    MOVE NJ-BYTE-COUNT TO WANT
    ADD NEED-BYTES TO WANT
    ADD 64 TO WANT
    IF WANT > NJ-BYTE-CAP
        MOVE NJ-BYTE-CAP TO CAP-NOW
        PERFORM NEW-CAPACITY
        MOVE ZERO TO NEW-SIZE
        ADD NEW-CAP TO NEW-SIZE
        CALL "realloc" USING BY VALUE NJ-BYTES-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            GO TO OUT-OF-MEMORY
        END-IF
        SET NJ-BYTES-PTR TO NEW-PTR
        MOVE NEW-CAP TO NJ-BYTE-CAP
    END-IF
    IF NEED-STACK > NJ-STACK-CAP
        MOVE NJ-STACK-CAP TO CAP-NOW
        MOVE NEED-STACK TO WANT
        PERFORM NEW-CAPACITY
        PERFORM SIZE-TIMES-4
        CALL "realloc" USING BY VALUE NJ-STACK-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
        IF NEW-PTR = NULL
            GO TO OUT-OF-MEMORY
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
    IF NEW-CAP < SIXTY-FOUR
        MOVE SIXTY-FOUR TO NEW-CAP
    END-IF
    IF NEW-CAP > MAX-ENTRIES
        GO TO OUT-OF-MEMORY
    END-IF.

SIZE-TIMES-4.
    MOVE NEW-CAP TO BYTES-32
    ADD BYTES-32 TO BYTES-32
    ADD BYTES-32 TO BYTES-32
    MOVE ZERO TO NEW-SIZE
    ADD BYTES-32 TO NEW-SIZE.

OUT-OF-MEMORY.
    MOVE 7 TO NJ-ERROR
    GOBACK.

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
01 E-END               BINARY-LONG VALUE 1.
01 E-SYNTAX            BINARY-LONG VALUE 2.
01 E-NUMBER            BINARY-LONG VALUE 3.
01 E-STRING            BINARY-LONG VALUE 4.
01 E-DEEP              BINARY-LONG VALUE 5.
01 E-TRAILING          BINARY-LONG VALUE 6.
01 ONE                 BINARY-LONG VALUE 1.
01 MINUS-ONE           BINARY-LONG VALUE -1.
01 TEN                 BINARY-LONG VALUE 10.

01 LEN                 BINARY-LONG.         *> the text's length
01 TEXT-OFFSET         BINARY-LONG.         *> where the text's copy is in the work space
01 TEXT-PTR            USAGE POINTER.
01 ZERO-PAD            PIC X(64) VALUE LOW-VALUES.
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
*> what a new node starts as: the key read for it, no value yet. One MOVE.
01 NODE-TEMPLATE.
   05 NT-TYPE          PIC X.
   05 NT-KEY-PLAIN     PIC X.
   05 NT-STR-PLAIN     PIC X.
   05 FILLER           PIC X.
   05 NT-KEY-AT        BINARY-LONG.
   05 NT-KEY-LEN       BINARY-LONG.
   05 NT-LEN           BINARY-LONG.
   05 NT-VALUE         BINARY-DOUBLE.
01 STR-AT              BINARY-LONG.         *> the string just read
01 STR-LEN             BINARY-LONG.
01 STR-PLAIN           PIC X.               *> P: nothing in it needs escaping
01 CH-X                PIC X.
01 CH-N REDEFINES CH-X BINARY-CHAR UNSIGNED.
01 CH-CLASS            PIC X.
*> an escape's character, as a field (a literal moved into a reference-
*> modified item goes through cob_move)
01 CH-QUOTE            PIC X VALUE '"'.
01 CH-BACKSLASH        PIC X VALUE "\".
01 CH-SLASH            PIC X VALUE "/".
01 CH-BS               PIC X VALUE X"08".
01 CH-FF               PIC X VALUE X"0C".
01 CH-NL               PIC X VALUE X"0A".
01 CH-CR               PIC X VALUE X"0D".
01 CH-TAB              PIC X VALUE X"09".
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
01 FRAC-DIGITS         BINARY-LONG.
01 A                   BINARY-LONG.
01 A2                  BINARY-LONG.
01 NUM9-TEXT           PIC X(9).
01 NUM9 REDEFINES NUM9-TEXT PIC 9(9).
01 NUM18S-TEXT.
   05 NUM18S-SIGN      PIC X.
   05 NUM18S-DIGITS    PIC X(18).
01 NUM18S REDEFINES NUM18S-TEXT PIC S9(18) SIGN LEADING SEPARATE.
01 WIDE-MANTISSA       BINARY-DOUBLE.
01 WIDE-POWER          BINARY-LONG.
01 WIDE-STATUS         BINARY-LONG.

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
01 C128                BINARY-LONG VALUE 128.
01 C192                BINARY-LONG VALUE 192.
01 C224                BINARY-LONG VALUE 224.
01 C240                BINARY-LONG VALUE 240.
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
01 V                   BINARY-LONG.
01 V4                  BINARY-LONG.
01 V16                 BINARY-LONG.
01 VSHR                BINARY-LONG.
01 VAND                BINARY-LONG.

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
01 T-TEXT              PIC X(268435456).    *> the text, copied, and zeros after it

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
    *> nodes, slots and the children's stack: one for each byte of text and
    *> 16 more; bytes: the text's and 64 more, so that a short string can be
    *> copied 32 bytes at a time. The work space also holds the text, copied,
    *> with 64 zero bytes after it: a zero byte is no whitespace, no token and
    *> no string content, so every scan stops at it and none counts bytes.
    MOVE LEN TO NEED
    ADD 16 TO NEED
    MOVE NEED TO NEED-SLOTS
    MOVE LEN TO NEED-BYTES
    ADD 64 TO NEED-BYTES
    MOVE NEED TO NEED-STACK
    ADD NEED TO NEED-STACK
    ADD 64 TO NEED-STACK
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
    MOVE NEED TO TEXT-OFFSET
    ADD TEXT-OFFSET TO TEXT-OFFSET
    ADD TEXT-OFFSET TO TEXT-OFFSET
    SET TEXT-PTR TO NJ-STACK-PTR
    SET TEXT-PTR UP BY TEXT-OFFSET
    SET ADDRESS OF T-TEXT TO TEXT-PTR
    IF LEN > 0
        MOVE J-TEXT(1:LEN) TO T-TEXT(1:LEN)
    END-IF
    MOVE ZERO-PAD TO T-TEXT(LEN + 1:64)
    MOVE ONE TO P
    MOVE ONE TO BYTE-POS
    MOVE ZERO TO N SLOT-COUNT CS-TOP DEPTH ERR VAL-NODE
    MOVE SPACES TO NODE-TEMPLATE
    MOVE "P" TO NT-KEY-PLAIN NT-STR-PLAIN
    MOVE ZERO TO NT-KEY-AT NT-KEY-LEN NT-LEN NT-VALUE
    PERFORM VALUE-START THRU PARSE-EXIT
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
    *> the hex digits' values (-1 for any other byte); the bits of a hex
    *> digit, split; every byte, by its value
    MOVE ZERO TO CH-N
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 256
        MOVE MINUS-ONE TO HEX-VAL(I)
        MOVE CH-X TO BYTE-CHAR(I)
        IF I < 256
            ADD 1 TO CH-N
        END-IF
    END-PERFORM
    MOVE ZERO TO V
    PERFORM VARYING I FROM 49 BY 1 UNTIL I > 58
        MOVE V TO HEX-VAL(I)
        ADD 1 TO V
    END-PERFORM
    MOVE TEN TO V
    PERFORM VARYING I FROM 66 BY 1 UNTIL I > 71
        MOVE V TO HEX-VAL(I)
        ADD 1 TO V
    END-PERFORM
    MOVE TEN TO V
    PERFORM VARYING I FROM 98 BY 1 UNTIL I > 103
        MOVE V TO HEX-VAL(I)
        ADD 1 TO V
    END-PERFORM
    MOVE ZERO TO V4 V16 VSHR VAND
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 16
        MOVE V4 TO TIMES-4(I)
        ADD 4 TO V4
        MOVE V16 TO TIMES-16(I)
        ADD 16 TO V16
        MOVE VSHR TO SHR-2(I)
        MOVE VAND TO AND-3(I)
        ADD 1 TO VAND
        IF VAND = 4
            MOVE ZERO TO VAND
            ADD 1 TO VSHR
        END-IF
    END-PERFORM
    MOVE "Y" TO SET-UP-DONE.

*> ── The reader: a state machine ───────────────────────────────────────────
*> VALUE-START reads a value; AFTER-VALUE puts a whole one in its container
*> and reads on; MEMBER-KEY reads an object member's key. Every way out goes
*> through PARSE-EXIT. Past the text there are zero bytes, so nothing reads
*> beyond it; whether a stop was the text's end is asked only on the way out.

VALUE-START.
    *> a value at P: node N
    IF T-TEXT(P:1) <= SPACE
        PERFORM SKIP-WS
    END-IF
    ADD 1 TO N
    MOVE NODE-TEMPLATE TO NJ-NODE(N)
    MOVE N TO VAL-NODE
    MOVE T-TEXT(P:1) TO CH-X
    EVALUATE CH-X
        WHEN '"'
            *> a string: the usual one has no escape and is copied whole
            ADD 1 TO P
            MOVE P TO S
            MOVE T-TEXT(P:1) TO CH-X
            PERFORM UNTIL STR-CLASSES(CH-N + 1:1) NOT = "."
                ADD 1 TO P
                MOVE T-TEXT(P:1) TO CH-X
            END-PERFORM
            SET NJ-STRING(N) TO TRUE
            IF CH-X = '"'
                MOVE P TO L
                SUBTRACT S FROM L
                MOVE BYTE-POS TO NJ-AT(N)
                MOVE L TO NJ-LEN(N)
                IF L <= 32
                    MOVE T-TEXT(S:32) TO NJ-BYTES(BYTE-POS:32)
                ELSE
                    MOVE T-TEXT(S:L) TO NJ-BYTES(BYTE-POS:L)
                END-IF
                ADD L TO BYTE-POS
                ADD 1 TO P
                GO TO AFTER-VALUE
            END-IF
            MOVE BYTE-POS TO STR-AT
            MOVE "P" TO STR-PLAIN
            PERFORM READ-ESCAPED-STRING
            IF ERR NOT = ZERO
                GO TO PARSE-EXIT
            END-IF
            MOVE STR-AT TO NJ-AT(N)
            MOVE STR-LEN TO NJ-LEN(N)
            MOVE STR-PLAIN TO NJ-STR-PLAIN(N)
            GO TO AFTER-VALUE
        WHEN "0" THRU "9"
        WHEN "-"
            PERFORM PARSE-NUMBER
            IF ERR NOT = ZERO
                GO TO PARSE-EXIT
            END-IF
            GO TO AFTER-VALUE
        WHEN "{"
            GO TO OBJECT-OPEN
        WHEN "["
            GO TO ARRAY-OPEN
        WHEN "t"
            IF T-TEXT(P:4) = "true"
                SET NJ-TRUE(N) TO TRUE
                ADD 4 TO P
                GO TO AFTER-VALUE
            END-IF
        WHEN "f"
            IF T-TEXT(P:5) = "false"
                SET NJ-FALSE(N) TO TRUE
                ADD 5 TO P
                GO TO AFTER-VALUE
            END-IF
        WHEN "n"
            IF T-TEXT(P:4) = "null"
                SET NJ-NULL(N) TO TRUE
                ADD 4 TO P
                GO TO AFTER-VALUE
            END-IF
    END-EVALUATE
    GO TO BAD-BYTE.

OBJECT-OPEN.
    IF DEPTH >= MAX-DEPTH
        MOVE E-DEEP TO ERR
        GO TO PARSE-EXIT
    END-IF
    SET NJ-OBJECT(N) TO TRUE
    ADD 1 TO DEPTH
    MOVE N TO FR-NODE(DEPTH)
    MOVE CS-TOP TO FR-BASE(DEPTH)
    MOVE "o" TO FR-KIND(DEPTH)
    ADD 1 TO P
    IF T-TEXT(P:1) <= SPACE
        PERFORM SKIP-WS
    END-IF
    IF T-TEXT(P:1) = "}"
        PERFORM CLOSE-CONTAINER
        GO TO AFTER-VALUE
    END-IF
    GO TO MEMBER-KEY.

ARRAY-OPEN.
    IF DEPTH >= MAX-DEPTH
        MOVE E-DEEP TO ERR
        GO TO PARSE-EXIT
    END-IF
    SET NJ-ARRAY(N) TO TRUE
    ADD 1 TO DEPTH
    MOVE N TO FR-NODE(DEPTH)
    MOVE CS-TOP TO FR-BASE(DEPTH)
    MOVE "a" TO FR-KIND(DEPTH)
    ADD 1 TO P
    IF T-TEXT(P:1) <= SPACE
        PERFORM SKIP-WS
    END-IF
    IF T-TEXT(P:1) = "]"
        PERFORM CLOSE-CONTAINER
        GO TO AFTER-VALUE
    END-IF
    MOVE ZERO TO NT-KEY-AT NT-KEY-LEN
    GO TO VALUE-START.

AFTER-VALUE.
    *> VAL-NODE is whole. At depth 0 it is the document; inside a container it
    *> joins the container's children, and then a comma means another value and
    *> a closing bracket closes the container - a whole value itself then.
    IF DEPTH = 0
        GO TO DOCUMENT-END
    END-IF
    ADD 1 TO CS-TOP
    MOVE VAL-NODE TO J-CS(CS-TOP).

AFTER-VALUE-NEXT.
    MOVE T-TEXT(P:1) TO CH-X
    IF CH-X = ","
        ADD 1 TO P
        IF FR-KIND(DEPTH) = "o"
            GO TO MEMBER-KEY
        END-IF
        MOVE ZERO TO NT-KEY-AT NT-KEY-LEN
        GO TO VALUE-START
    END-IF
    IF CH-X = "]"
        IF FR-KIND(DEPTH) = "a"
            PERFORM CLOSE-CONTAINER
            GO TO AFTER-VALUE
        END-IF
        GO TO BAD-BYTE
    END-IF
    IF CH-X = "}"
        IF FR-KIND(DEPTH) = "o"
            PERFORM CLOSE-CONTAINER
            GO TO AFTER-VALUE
        END-IF
        GO TO BAD-BYTE
    END-IF
    IF CH-X = SPACE OR CH-X = X"0A" OR CH-X = X"0D" OR CH-X = X"09"
        PERFORM SKIP-WS
        GO TO AFTER-VALUE-NEXT
    END-IF
    GO TO BAD-BYTE.

MEMBER-KEY.
    *> a member's key and its colon; its value follows
    IF T-TEXT(P:1) NOT = '"'
        IF T-TEXT(P:1) <= SPACE
            PERFORM SKIP-WS
        END-IF
        IF T-TEXT(P:1) NOT = '"'
            GO TO BAD-BYTE
        END-IF
    END-IF
    ADD 1 TO P
    MOVE P TO S
    MOVE T-TEXT(P:1) TO CH-X
    PERFORM UNTIL STR-CLASSES(CH-N + 1:1) NOT = "."
        ADD 1 TO P
        MOVE T-TEXT(P:1) TO CH-X
    END-PERFORM
    IF CH-X = '"'
        *> no escape in it: the usual
        MOVE P TO L
        SUBTRACT S FROM L
        MOVE BYTE-POS TO NT-KEY-AT
        MOVE L TO NT-KEY-LEN
        MOVE "P" TO NT-KEY-PLAIN
        IF L <= 32
            MOVE T-TEXT(S:32) TO NJ-BYTES(BYTE-POS:32)
        ELSE
            MOVE T-TEXT(S:L) TO NJ-BYTES(BYTE-POS:L)
        END-IF
        ADD L TO BYTE-POS
        ADD 1 TO P
    ELSE
        MOVE BYTE-POS TO STR-AT
        MOVE "P" TO STR-PLAIN
        PERFORM READ-ESCAPED-STRING
        IF ERR NOT = ZERO
            GO TO PARSE-EXIT
        END-IF
        MOVE STR-AT TO NT-KEY-AT
        MOVE STR-LEN TO NT-KEY-LEN
        MOVE STR-PLAIN TO NT-KEY-PLAIN
    END-IF
    IF T-TEXT(P:1) = ":"
        ADD 1 TO P
        GO TO VALUE-START
    END-IF
    IF T-TEXT(P:1) <= SPACE
        PERFORM SKIP-WS
    END-IF
    IF T-TEXT(P:1) NOT = ":"
        GO TO BAD-BYTE
    END-IF
    ADD 1 TO P
    GO TO VALUE-START.

DOCUMENT-END.
    PERFORM SKIP-WS
    IF P <= LEN
        MOVE E-TRAILING TO ERR
    END-IF
    GO TO PARSE-EXIT.

BAD-BYTE.
    *> a byte that cannot be where it is - or the end of the text
    IF P > LEN
        MOVE E-END TO ERR
    ELSE
        MOVE E-SYNTAX TO ERR
    END-IF
    GO TO PARSE-EXIT.

PARSE-EXIT.
    EXIT.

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

SKIP-WS.
    *> past space, tab, LF and CR
    PERFORM UNTIL T-TEXT(P:1) NOT = SPACE AND T-TEXT(P:1) NOT = X"0A"
                  AND T-TEXT(P:1) NOT = X"0D" AND T-TEXT(P:1) NOT = X"09"
        ADD 1 TO P
    END-PERFORM.

*> ── Strings ──────────────────────────────────────────────────────────────

READ-ESCAPED-STRING.
    *> runs of plain content between escapes; S is where the run at hand starts
    PERFORM FOREVER
        MOVE P TO L
        SUBTRACT S FROM L
        IF L > 0
            MOVE T-TEXT(S:L) TO NJ-BYTES(BYTE-POS:L)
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
                PERFORM READ-ESCAPE
                IF ERR NOT = ZERO
                    EXIT PERFORM
                END-IF
            WHEN OTHER
                *> a control byte, or the text's end
                IF P > LEN
                    MOVE E-END TO ERR
                ELSE
                    MOVE E-STRING TO ERR
                END-IF
                EXIT PERFORM
        END-EVALUATE
        MOVE P TO S
        MOVE T-TEXT(P:1) TO CH-X
        PERFORM UNTIL STR-CLASSES(CH-N + 1:1) NOT = "."
            ADD 1 TO P
            MOVE T-TEXT(P:1) TO CH-X
        END-PERFORM
    END-PERFORM.

READ-ESCAPE.
    *> the escape whose backslash is at P, its character appended; P is left
    *> past it
    ADD 1 TO P
    EVALUATE T-TEXT(P:1)
        WHEN '"'
            MOVE CH-QUOTE TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "\"
            MOVE CH-BACKSLASH TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "/"
            MOVE CH-SLASH TO NJ-BYTES(BYTE-POS:1)
        WHEN "b"
            MOVE CH-BS TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "f"
            MOVE CH-FF TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "n"
            MOVE CH-NL TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "r"
            MOVE CH-CR TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "t"
            MOVE CH-TAB TO NJ-BYTES(BYTE-POS:1)
            MOVE SPACE TO STR-PLAIN
        WHEN "u"
            PERFORM READ-UNICODE
            IF ERR = ZERO
                ADD 1 TO P
            END-IF
            EXIT PARAGRAPH
        WHEN OTHER
            IF P > LEN
                MOVE E-END TO ERR
            ELSE
                MOVE E-STRING TO ERR
            END-IF
            EXIT PARAGRAPH
    END-EVALUATE
    ADD 1 TO BYTE-POS
    ADD 1 TO P.

READ-UNICODE.
    *> \uXXXX at P (its u), as UTF-8; a high surrogate takes the low one that
    *> must follow it. A lone surrogate is refused. P is left at the last hex
    *> digit read. (Past the text, the zero bytes are no hex digits.)
    MOVE T-TEXT(P + 1:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO H3
    MOVE T-TEXT(P + 2:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO H2
    MOVE T-TEXT(P + 3:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO H1
    MOVE T-TEXT(P + 4:1) TO CH-X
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
        PERFORM READ-LOW-SURROGATE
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
            MOVE C192 TO BV
            ADD TIMES-4(H2 + 1) TO BV
            ADD SHR-2(H1 + 1) TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS:1)
            MOVE C128 TO BV
            ADD TIMES-16(AND-3(H1 + 1) + 1) TO BV
            ADD H0 TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 1:1)
            ADD 2 TO BYTE-POS
        WHEN OTHER
            *> three: 1110xxxx 10yyyyyy 10zzzzzz
            MOVE C224 TO BV
            ADD H3 TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS:1)
            MOVE C128 TO BV
            ADD TIMES-4(H2 + 1) TO BV
            ADD SHR-2(H1 + 1) TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 1:1)
            MOVE C128 TO BV
            ADD TIMES-16(AND-3(H1 + 1) + 1) TO BV
            ADD H0 TO BV
            MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 2:1)
            ADD 3 TO BYTE-POS
    END-EVALUATE.

READ-LOW-SURROGATE.
    *> P is at the last hex digit of a high surrogate, D800 to DBFF: a \uDC00
    *> to \uDFFF must follow. The pair is a code point past FFFF, four bytes of
    *> UTF-8, made from the hex digits: the code point less 10000 is the high
    *> surrogate's 10 bits then the low one's, and U = those high 10 bits + 64
    *> (that is, + 10000 shifted) gives 11110uuu 10uuuuuu 10uullll 10llllll.
    IF T-TEXT(P + 1:2) NOT = "\u"
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE T-TEXT(P + 3:1) TO CH-X
    IF HEX-VAL(CH-N + 1) NOT = 13
        MOVE E-STRING TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE T-TEXT(P + 4:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO L2
    MOVE T-TEXT(P + 5:1) TO CH-X
    MOVE HEX-VAL(CH-N + 1) TO L1
    MOVE T-TEXT(P + 6:1) TO CH-X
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
    MOVE C240 TO BV
    ADD U2 TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS:1)
    MOVE C128 TO BV
    ADD TIMES-4(U1 + 1) TO BV
    ADD SHR-2(H0 + 1) TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 1:1)
    MOVE C128 TO BV
    ADD TIMES-16(AND-3(H0 + 1) + 1) TO BV
    ADD TIMES-4(L2 + 1) TO BV
    ADD SHR-2(L1 + 1) TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 2:1)
    MOVE C128 TO BV
    ADD TIMES-16(AND-3(L1 + 1) + 1) TO BV
    ADD L0 TO BV
    MOVE BYTE-CHAR(BV + 1) TO NJ-BYTES(BYTE-POS + 3:1)
    ADD 4 TO BYTE-POS.

*> ── Numbers ──────────────────────────────────────────────────────────────

PARSE-NUMBER.
    *> -? (0 | [1-9][0-9]*) (. [0-9]+)? ([eE] [+-]? [0-9]+)?
    MOVE P TO NUM-AT
    MOVE "N" TO NEG IS-REAL
    IF T-TEXT(P:1) = "-"
        MOVE "Y" TO NEG
        ADD 1 TO P
    END-IF
    MOVE P TO INT-AT
    IF T-TEXT(P:1) = "0"
        ADD 1 TO P
    ELSE
        IF T-TEXT(P:1) < "1" OR T-TEXT(P:1) > "9"
            MOVE E-NUMBER TO ERR
            EXIT PARAGRAPH
        END-IF
        ADD 1 TO P
        PERFORM UNTIL T-TEXT(P:1) < "0" OR T-TEXT(P:1) > "9"
            ADD 1 TO P
        END-PERFORM
    END-IF
    MOVE P TO INT-END FRAC-AT FRAC-END
    IF T-TEXT(P:1) = "."
        ADD 1 TO P
        MOVE P TO FRAC-AT
        PERFORM UNTIL T-TEXT(P:1) < "0" OR T-TEXT(P:1) > "9"
            ADD 1 TO P
        END-PERFORM
        IF P = FRAC-AT
            MOVE E-NUMBER TO ERR
            EXIT PARAGRAPH
        END-IF
        MOVE P TO FRAC-END
        MOVE "Y" TO IS-REAL
    END-IF
    MOVE ZERO TO EXPV
    IF T-TEXT(P:1) = "e" OR T-TEXT(P:1) = "E"
        MOVE "Y" TO IS-REAL
        PERFORM PARSE-EXPONENT
        IF ERR NOT = ZERO
            EXIT PARAGRAPH
        END-IF
    END-IF
    IF IS-REAL = "N"
        PERFORM MAKE-INT
    ELSE
        PERFORM MAKE-REAL
    END-IF.

PARSE-EXPONENT.
    *> P is at the e: its sign and digits, into EXPV; past six digits it is
    *> out of any range a number is written in
    ADD 1 TO P
    MOVE "N" TO EXP-NEG
    IF T-TEXT(P:1) = "+"
        ADD 1 TO P
    ELSE
        IF T-TEXT(P:1) = "-"
            MOVE "Y" TO EXP-NEG
            ADD 1 TO P
        END-IF
    END-IF
    MOVE P TO EXP-AT
    PERFORM UNTIL T-TEXT(P:1) < "0" OR T-TEXT(P:1) > "9"
        ADD 1 TO P
    END-PERFORM
    IF P = EXP-AT
        MOVE E-NUMBER TO ERR
        EXIT PARAGRAPH
    END-IF
    MOVE P TO EXP-LAST
    SUBTRACT 1 FROM EXP-LAST
    PERFORM UNTIL EXP-AT >= EXP-LAST
        IF T-TEXT(EXP-AT:1) NOT = "0"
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
    MOVE T-TEXT(EXP-AT:L) TO NUM9-TEXT(10 - L:L)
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
        MOVE T-TEXT(INT-AT:L) TO NUM9-TEXT(10 - L:L)
        MOVE ZERO TO A
        ADD NUM9 TO A
        IF NEG = "Y"
            MOVE ZERO TO A2
            SUBTRACT A FROM A2
            MOVE A2 TO A
        END-IF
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
        MOVE T-TEXT(INT-AT:L) TO NUM18S-DIGITS(19 - L:L)
        MOVE NUM18S TO NJ-INT-VALUE(N)
        EXIT PARAGRAPH
    END-IF
    PERFORM WIDE-NUMBER.

MAKE-REAL.
    *> the significant digits - the integer part's, unless it is the 0 alone,
    *> then the fraction's, leading zeros left out when nothing came before -
    *> as the mantissa, and the power of ten that puts its point back
    SET NJ-REAL(N) TO TRUE
    MOVE INT-END TO LI
    SUBTRACT INT-AT FROM LI
    MOVE FRAC-AT TO MS
    IF LI = 1
        IF T-TEXT(INT-AT:1) = "0"
            MOVE ZERO TO LI
            PERFORM UNTIL MS >= FRAC-END
                IF T-TEXT(MS:1) NOT = "0"
                    EXIT PERFORM
                END-IF
                ADD 1 TO MS
            END-PERFORM
        END-IF
    END-IF
    MOVE FRAC-END TO LF
    SUBTRACT MS FROM LF
    MOVE LI TO SIG
    ADD LF TO SIG
    IF SIG = 0
        EXIT PARAGRAPH                          *> zero: mantissa 0, power 0
    END-IF
    MOVE FRAC-END TO FRAC-DIGITS
    SUBTRACT FRAC-AT FROM FRAC-DIGITS
    MOVE EXPV TO POW
    SUBTRACT FRAC-DIGITS FROM POW
    MOVE POW TO NJ-LEN(N)
    IF SIG <= 9
        MOVE ALL "0" TO NUM9-TEXT
        IF LI > 0
            MOVE T-TEXT(INT-AT:LI) TO NUM9-TEXT(10 - SIG:LI)
        END-IF
        IF LF > 0
            MOVE T-TEXT(MS:LF) TO NUM9-TEXT(10 - LF:LF)
        END-IF
        MOVE ZERO TO A
        ADD NUM9 TO A
        IF NEG = "Y"
            MOVE ZERO TO A2
            SUBTRACT A FROM A2
            MOVE A2 TO A
        END-IF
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
            MOVE T-TEXT(INT-AT:LI) TO NUM18S-DIGITS(19 - SIG:LI)
        END-IF
        IF LF > 0
            MOVE T-TEXT(MS:LF) TO NUM18S-DIGITS(19 - LF:LF)
        END-IF
        MOVE NUM18S TO NJ-INT-VALUE(N)
        EXIT PARAGRAPH
    END-IF
    PERFORM WIDE-NUMBER.

WIDE-NUMBER.
    *> more significant digits than 18: nec-json-wide, a program of its own
    MOVE P TO L
    SUBTRACT NUM-AT FROM L
    CALL "nec-json-wide" USING T-TEXT(NUM-AT:L) L WIDE-MANTISSA WIDE-POWER WIDE-STATUS
    IF WIDE-STATUS NOT = ZERO
        MOVE E-NUMBER TO ERR
        EXIT PARAGRAPH
    END-IF
    SET NJ-REAL(N) TO TRUE
    MOVE WIDE-MANTISSA TO NJ-INT-VALUE(N)
    MOVE WIDE-POWER TO NJ-LEN(N).

END PROGRAM nec-json-parse.

*> ---------------------------------------------------------------------------
*> nec-json-wide: a number of more significant digits than 18, TEXT(1:LEN),
*> as a mantissa and a power of ten. The C library reads it as a double, and
*> that double's 17 significant digits - enough to give it back - become the
*> mantissa. STATUS is 3 for what a double cannot hold (an inf), else 0. Rare:
*> it may use what the readers stay away from.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-wide.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 CALL-RESULT         USAGE POINTER.
01 CALL-RESULT-PARTS REDEFINES CALL-RESULT.
   05 RESULT           BINARY-LONG.
   05 FILLER           BINARY-LONG.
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
01 FB-DIGITS           BINARY-LONG.
01 EXPV                BINARY-LONG.
01 EXP-NEG             PIC X.
01 NUM18S-TEXT.
   05 NUM18S-SIGN      PIC X.
   05 NUM18S-DIGITS    PIC X(18).
01 NUM18S REDEFINES NUM18S-TEXT PIC S9(18) SIGN LEADING SEPARATE.
LINKAGE SECTION.
01 J-TEXT              PIC X(520).
01 J-LEN               BINARY-LONG.
01 J-MANTISSA          BINARY-DOUBLE.
01 J-POWER             BINARY-LONG.
01 J-STATUS            BINARY-LONG.
PROCEDURE DIVISION USING J-TEXT J-LEN J-MANTISSA J-POWER J-STATUS.
WIDE-MAIN.
    MOVE 3 TO J-STATUS
    MOVE ZERO TO J-MANTISSA J-POWER
    IF J-LEN > 512 OR J-LEN < 1
        GOBACK
    END-IF
    MOVE J-TEXT(1:J-LEN) TO FB-TEXT(1:J-LEN)
    MOVE LOW-VALUE TO FB-TEXT(J-LEN + 1:1)
    CALL "sscanf" USING BY REFERENCE FB-TEXT BY REFERENCE FB-FORMAT-IN
        BY REFERENCE FB-DOUBLE RETURNING CALL-RESULT
    IF RESULT NOT = 1
        GOBACK
    END-IF
    MOVE SPACES TO FB-OUT
    CALL "snprintf" USING BY REFERENCE FB-OUT BY VALUE 40 BY REFERENCE FB-FORMAT-OUT
        BY VALUE FB-DOUBLE RETURNING CALL-RESULT
    *> [-]d[.ddd][e[+-]dd], at most 17 significant digits; inf or nan refused
    MOVE 1 TO FB-I
    MOVE "+" TO NUM18S-SIGN
    IF FB-OUT(1:1) = "-"
        MOVE "-" TO NUM18S-SIGN
        ADD 1 TO FB-I
    END-IF
    IF FB-OUT(FB-I:1) < "0" OR FB-OUT(FB-I:1) > "9"
        GOBACK
    END-IF
    MOVE FB-I TO FB-INT-AT
    PERFORM UNTIL FB-OUT(FB-I:1) < "0" OR FB-OUT(FB-I:1) > "9"
        ADD 1 TO FB-I
    END-PERFORM
    COMPUTE FB-INT-LEN = FB-I - FB-INT-AT
    MOVE ZERO TO FB-FRAC-LEN FB-DIGITS
    MOVE FB-I TO FB-FRAC-AT
    IF FB-OUT(FB-I:1) = "."
        ADD 1 TO FB-I
        MOVE FB-I TO FB-FRAC-AT
        PERFORM UNTIL FB-OUT(FB-I:1) < "0" OR FB-OUT(FB-I:1) > "9"
            ADD 1 TO FB-I
        END-PERFORM
        COMPUTE FB-FRAC-LEN = FB-I - FB-FRAC-AT
        MOVE FB-FRAC-LEN TO FB-DIGITS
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
    MOVE NUM18S TO J-MANTISSA
    IF J-MANTISSA NOT = ZERO
        COMPUTE J-POWER = EXPV - FB-DIGITS
    END-IF
    MOVE ZERO TO J-STATUS
    GOBACK.
END PROGRAM nec-json-wide.

*> ---------------------------------------------------------------------------
*> nec-json-write: NODE of DOC, and all under it, as compact JSON text added
*> to SINK. A node number that is not one of DOC's writes null.
*>
*> Depth first: a stack of the containers being written, in DOC's work space,
*> and for the innermost one a loop over its children that writes a scalar
*> where it stands and goes into a container. The sink keeps 64 KiB free
*> beyond what is written - one comparison a node - and a key or a string of
*> more than 4 KiB makes room for itself. A string that parse or a builder
*> found nothing to escape in (NJ-STR-PLAIN, NJ-KEY-PLAIN) goes out in one
*> move; any other is escaped byte by byte. A number's digits come without
*> dividing: an integer that fits 32 bits from a cascade of comparisons, four
*> digits at a time from a table at the end; a wider one through a signed
*> decimal field.
*> ---------------------------------------------------------------------------
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-write.
DATA DIVISION.
WORKING-STORAGE SECTION.
78 LONG-STRING         VALUE 4096.
01 MARGIN              BINARY-LONG VALUE 65536.
01 ONE                 BINARY-LONG VALUE 1.
01 TWO                 BINARY-LONG VALUE 2.
01 THREE               BINARY-LONG VALUE 3.
01 FOUR                BINARY-LONG VALUE 4.
01 FIVE                BINARY-LONG VALUE 5.
01 SIX                 BINARY-LONG VALUE 6.
01 SEVEN               BINARY-LONG VALUE 7.
01 EIGHT               BINARY-LONG VALUE 8.
01 TWENTY              BINARY-LONG VALUE 20.
01 ZERO-LONG           BINARY-LONG VALUE 0.
01 NEW-PTR             USAGE POINTER.
01 NEW-SIZE            BINARY-DOUBLE.
01 NEW-CAP             BINARY-LONG.
01 NEED                BINARY-LONG.
01 NEED-6              BINARY-LONG.
01 WANT                BINARY-LONG.
01 ROOM-END            BINARY-LONG.         *> past this many bytes, less than MARGIN is free
01 W                   BINARY-LONG.         *> bytes in the sink
01 N                   BINARY-LONG.         *> the node being written
01 C                   BINARY-LONG.         *> the container whose children are
01 C-TYPE              PIC X.
01 C-LEN               BINARY-LONG.
01 I                   BINARY-LONG.         *> its children written, this one counted
01 SLOT                BINARY-LONG.         *> the next child's slot
01 SP                  BINARY-LONG.         *> containers open
01 STACK-NEED          BINARY-LONG.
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
*> what is written, as fields: a literal moved into a reference-modified item
*> goes through libcob (cob_move), a field of the same size is copied
01 CH-QUOTE            PIC X VALUE '"'.
01 CH-COMMA            PIC X VALUE ",".
01 CH-COLON            PIC X VALUE ":".
01 CH-LBRACE           PIC X VALUE "{".
01 CH-RBRACE           PIC X VALUE "}".
01 CH-LBRACKET         PIC X VALUE "[".
01 CH-RBRACKET         PIC X VALUE "]".
01 CH-MINUS            PIC X VALUE "-".
01 CH-DOT              PIC X VALUE ".".
01 CH-ZERO             PIC X VALUE "0".
01 CH-E                PIC X VALUE "e".
01 QUOTE-COLON         PIC X(2) VALUE '":'.
01 LIT-TRUE            PIC X(4) VALUE "true".
01 LIT-FALSE           PIC X(5) VALUE "false".
01 LIT-NULL            PIC X(4) VALUE "null".
01 LIT-EMPTY-OBJECT    PIC X(2) VALUE "{}".
01 LIT-EMPTY-ARRAY     PIC X(2) VALUE "[]".
01 LIT-ZERO-REAL       PIC X(3) VALUE "0.0".
01 LIT-POINT-ZERO      PIC X(2) VALUE ".0".
01 LIT-ZERO-POINT      PIC X(2) VALUE "0.".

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
01 HI                  BINARY-LONG.
01 LO                  BINARY-LONG.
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
    SET ADDRESS OF J-FRAMES TO NJ-STACK-PTR
    SET ADDRESS OF J-OUT TO NS-PTR
    MOVE NS-LEN TO W
    MOVE ZERO TO NEED
    MOVE NS-CAP TO ROOM-END
    SUBTRACT MARGIN FROM ROOM-END
    IF W > ROOM-END
        PERFORM GROW-SINK
    END-IF
    MOVE J-NODE TO N
    IF N < 1 OR N > NJ-NODE-COUNT
        MOVE LIT-NULL TO J-OUT(W + 1:4)
        ADD 4 TO W
        MOVE W TO NS-LEN
        GOBACK
    END-IF
    MOVE ZERO TO SP
    PERFORM WRITE-ROOT THRU WRITE-EXIT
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
    MOVE ZERO TO HI LO
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > 32
        MOVE "\u00" TO ESC-TEXT(I)(1:4)
        MOVE HEX-DIGITS(HI + 1:1) TO ESC-TEXT(I)(5:1)
        MOVE HEX-DIGITS(LO + 1:1) TO ESC-TEXT(I)(6:1)
        MOVE SIX TO ESC-SIZE(I)
        ADD 1 TO LO
        IF LO = 16
            MOVE ZERO TO LO
            ADD 1 TO HI
        END-IF
    END-PERFORM
    MOVE "\b" TO ESC-TEXT(9)
    MOVE TWO TO ESC-SIZE(9)
    MOVE "\t" TO ESC-TEXT(10)
    MOVE TWO TO ESC-SIZE(10)
    MOVE "\n" TO ESC-TEXT(11)
    MOVE TWO TO ESC-SIZE(11)
    MOVE "\f" TO ESC-TEXT(13)
    MOVE TWO TO ESC-SIZE(13)
    MOVE "\r" TO ESC-TEXT(14)
    MOVE TWO TO ESC-SIZE(14)
    MOVE '\"' TO ESC-TEXT(35)
    MOVE TWO TO ESC-SIZE(35)
    MOVE "\\" TO ESC-TEXT(93)
    MOVE TWO TO ESC-SIZE(93)
    MOVE "Y" TO SET-UP-DONE.

GROW-SINK.
    *> twice the room, or enough for W, NEED and twice MARGIN
    MOVE NS-CAP TO NEW-CAP
    ADD NS-CAP TO NEW-CAP
    MOVE W TO WANT
    ADD MARGIN TO WANT
    ADD MARGIN TO WANT
    ADD NEED TO WANT
    IF NEW-CAP < WANT
        MOVE WANT TO NEW-CAP
    END-IF
    MOVE ZERO TO NEW-SIZE
    ADD NEW-CAP TO NEW-SIZE
    CALL "realloc" USING BY VALUE NS-PTR BY VALUE NEW-SIZE RETURNING NEW-PTR
    IF NEW-PTR = NULL
        DISPLAY "nec-json-write: out of memory" UPON SYSERR
        STOP RUN
    END-IF
    SET NS-PTR TO NEW-PTR
    MOVE NEW-CAP TO NS-CAP
    SET ADDRESS OF J-OUT TO NS-PTR
    MOVE NS-CAP TO ROOM-END
    SUBTRACT MARGIN FROM ROOM-END
    MOVE ZERO TO NEED.

*> ── The writer: a state machine ───────────────────────────────────────────

WRITE-ROOT.
    *> the node asked for: a container is opened, anything else written whole
    IF NJ-OBJECT(N) OR NJ-ARRAY(N)
        IF NJ-LEN(N) > 0
            IF NJ-OBJECT(N)
                MOVE CH-LBRACE TO J-OUT(W + 1:1)
            ELSE
                MOVE CH-LBRACKET TO J-OUT(W + 1:1)
            END-IF
            ADD 1 TO W
            PERFORM PUSH-FRAME
            GO TO NEXT-FRAME
        END-IF
    END-IF
    PERFORM SCALAR-OUT
    GO TO WRITE-EXIT.

NEXT-FRAME.
    *> back to the innermost container open, where it was left
    IF SP = 0
        GO TO WRITE-EXIT
    END-IF
    MOVE JF-NODE(SP) TO C
    MOVE JF-NEXT(SP) TO I
    MOVE NJ-LEN(C) TO C-LEN
    MOVE NJ-AT(C) TO SLOT
    ADD I TO SLOT
    MOVE NJ-TYPE(C) TO C-TYPE.

NEXT-CHILD.
    IF I >= C-LEN
        IF C-TYPE = "o"
            MOVE CH-RBRACE TO J-OUT(W + 1:1)
        ELSE
            MOVE CH-RBRACKET TO J-OUT(W + 1:1)
        END-IF
        ADD 1 TO W
        SUBTRACT 1 FROM SP
        GO TO NEXT-FRAME
    END-IF
    MOVE NJ-SLOT(SLOT) TO N
    ADD 1 TO SLOT
    ADD 1 TO I
    IF W > ROOM-END
        PERFORM GROW-SINK
    END-IF
    IF I > 1
        MOVE CH-COMMA TO J-OUT(W + 1:1)
        ADD 1 TO W
    END-IF
    IF C-TYPE = "o"
        MOVE NJ-KEY-LEN(N) TO S-LEN
        IF NJ-KEY-PLAIN(N) = "P" AND S-LEN <= 32
            *> a short key: 32 bytes moved, the ones past it overwritten next
            MOVE CH-QUOTE TO J-OUT(W + 1:1)
            IF S-LEN > 0
                MOVE NJ-BYTES(NJ-KEY-AT(N):32) TO J-OUT(W + 2:32)
                ADD S-LEN TO W
            END-IF
            MOVE QUOTE-COLON TO J-OUT(W + 2:2)
            ADD 3 TO W
        ELSE
            MOVE NJ-KEY-AT(N) TO S-AT
            MOVE NJ-KEY-PLAIN(N) TO S-PLAIN
            PERFORM WRITE-STRING
            MOVE CH-COLON TO J-OUT(W + 1:1)
            ADD 1 TO W
        END-IF
    END-IF
    EVALUATE NJ-TYPE(N)
        WHEN "i"
            MOVE NJ-INT-VALUE(N) TO IV
            IF IV-HI = 0 AND IV-LO >= 0 AND IV-LO < 10000
                *> below 10000, the usual: straight from the table
                MOVE IV-LO TO A
                EVALUATE TRUE
                    WHEN A < 10
                        MOVE QUAD(A + 1)(4:1) TO J-OUT(W + 1:1)
                        ADD 1 TO W
                    WHEN A < 100
                        MOVE QUAD(A + 1)(3:2) TO J-OUT(W + 1:2)
                        ADD 2 TO W
                    WHEN A < 1000
                        MOVE QUAD(A + 1)(2:3) TO J-OUT(W + 1:3)
                        ADD 3 TO W
                    WHEN OTHER
                        MOVE QUAD(A + 1) TO J-OUT(W + 1:4)
                        ADD 4 TO W
                END-EVALUATE
            ELSE
                PERFORM WRITE-INT
            END-IF
        WHEN "s"
            MOVE NJ-LEN(N) TO S-LEN
            IF NJ-STR-PLAIN(N) = "P" AND S-LEN <= 32
                MOVE CH-QUOTE TO J-OUT(W + 1:1)
                IF S-LEN > 0
                    MOVE NJ-BYTES(NJ-AT(N):32) TO J-OUT(W + 2:32)
                    ADD S-LEN TO W
                END-IF
                MOVE CH-QUOTE TO J-OUT(W + 2:1)
                ADD 2 TO W
            ELSE
                MOVE NJ-AT(N) TO S-AT
                MOVE NJ-STR-PLAIN(N) TO S-PLAIN
                PERFORM WRITE-STRING
            END-IF
        WHEN "o"
            IF NJ-LEN(N) = 0
                MOVE LIT-EMPTY-OBJECT TO J-OUT(W + 1:2)
                ADD 2 TO W
            ELSE
                MOVE CH-LBRACE TO J-OUT(W + 1:1)
                ADD 1 TO W
                MOVE I TO JF-NEXT(SP)
                PERFORM PUSH-FRAME
                GO TO NEXT-FRAME
            END-IF
        WHEN "a"
            IF NJ-LEN(N) = 0
                MOVE LIT-EMPTY-ARRAY TO J-OUT(W + 1:2)
                ADD 2 TO W
            ELSE
                MOVE CH-LBRACKET TO J-OUT(W + 1:1)
                ADD 1 TO W
                MOVE I TO JF-NEXT(SP)
                PERFORM PUSH-FRAME
                GO TO NEXT-FRAME
            END-IF
        WHEN OTHER
            PERFORM SCALAR-OUT
    END-EVALUATE
    GO TO NEXT-CHILD.

WRITE-EXIT.
    EXIT.

PUSH-FRAME.
    *> node N, a container with children, the innermost open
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

SCALAR-OUT.
    *> node N, not a container with children
    EVALUATE NJ-TYPE(N)
        WHEN "i"
            PERFORM WRITE-INT
        WHEN "s"
            MOVE NJ-AT(N) TO S-AT
            MOVE NJ-LEN(N) TO S-LEN
            MOVE NJ-STR-PLAIN(N) TO S-PLAIN
            PERFORM WRITE-STRING
        WHEN "r"
            PERFORM WRITE-REAL
        WHEN "t"
            MOVE LIT-TRUE TO J-OUT(W + 1:4)
            ADD 4 TO W
        WHEN "f"
            MOVE LIT-FALSE TO J-OUT(W + 1:5)
            ADD 5 TO W
        WHEN "o"
            MOVE LIT-EMPTY-OBJECT TO J-OUT(W + 1:2)
            ADD 2 TO W
        WHEN "a"
            MOVE LIT-EMPTY-ARRAY TO J-OUT(W + 1:2)
            ADD 2 TO W
        WHEN OTHER
            MOVE LIT-NULL TO J-OUT(W + 1:4)
            ADD 4 TO W
    END-EVALUATE.

WRITE-STRING.
    *> S-LEN bytes at S-AT, quoted; a long one makes room for itself first
    IF S-LEN > LONG-STRING
        MOVE S-LEN TO NEED-6
        ADD NEED-6 TO NEED-6
        ADD S-LEN TO NEED-6
        ADD NEED-6 TO NEED-6
        MOVE W TO WANT
        ADD NEED-6 TO WANT
        ADD MARGIN TO WANT
        IF WANT > NS-CAP
            MOVE NEED-6 TO NEED
            PERFORM GROW-SINK
        END-IF
    END-IF
    MOVE CH-QUOTE TO J-OUT(W + 1:1)
    ADD 1 TO W
    IF S-PLAIN = "P"
        IF S-LEN > 0
            MOVE NJ-BYTES(S-AT:S-LEN) TO J-OUT(W + 1:S-LEN)
            ADD S-LEN TO W
        END-IF
    ELSE
        PERFORM WRITE-ESCAPED
    END-IF
    MOVE CH-QUOTE TO J-OUT(W + 1:1)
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
        MOVE CH-MINUS TO J-OUT(W + 1:1)
        ADD 1 TO W
    END-IF
    MOVE DIGBUF TO J-OUT(W + 1:24)
    ADD ND TO W.

WRITE-REAL.
    *> NJ-INT-VALUE x 10 ** NJ-LEN: plain when its first digit's place is
    *> between 10 ** -5 and 10 ** 16, else d.ddde+x; always with a point or an
    *> e, so that it reads back as a real
    MOVE NJ-INT-VALUE(N) TO IV
    IF IV = ZERO
        MOVE LIT-ZERO-REAL TO J-OUT(W + 1:3)
        ADD 3 TO W
        EXIT PARAGRAPH
    END-IF
    PERFORM DIGITS-OF-IV
    IF NEG = "Y"
        MOVE CH-MINUS TO J-OUT(W + 1:1)
        ADD 1 TO W
    END-IF
    MOVE NJ-LEN(N) TO POW
    MOVE ND TO X
    SUBTRACT 1 FROM X
    ADD POW TO X
    IF X < -5 OR X > 16
        MOVE DIGBUF(1:1) TO J-OUT(W + 1:1)
        MOVE CH-DOT TO J-OUT(W + 2:1)
        ADD 2 TO W
        IF ND > 1
            MOVE ND TO RL
            SUBTRACT 1 FROM RL
            MOVE DIGBUF(2:RL) TO J-OUT(W + 1:RL)
            ADD RL TO W
        ELSE
            MOVE CH-ZERO TO J-OUT(W + 1:1)
            ADD 1 TO W
        END-IF
        MOVE CH-E TO J-OUT(W + 1:1)
        ADD 1 TO W
        IF X < 0
            MOVE CH-MINUS TO J-OUT(W + 1:1)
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
        MOVE LIT-POINT-ZERO TO J-OUT(W + 1:2)
        ADD 2 TO W
        EXIT PARAGRAPH
    END-IF
    MOVE ND TO PP
    ADD POW TO PP
    IF PP > 0
        MOVE DIGBUF(1:PP) TO J-OUT(W + 1:PP)
        ADD PP TO W
        MOVE CH-DOT TO J-OUT(W + 1:1)
        ADD 1 TO W
        MOVE ND TO RL
        SUBTRACT PP FROM RL
        MOVE DIGBUF(PP + 1:RL) TO J-OUT(W + 1:RL)
        ADD RL TO W
    ELSE
        MOVE LIT-ZERO-POINT TO J-OUT(W + 1:2)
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
    MOVE ONE TO K
    PERFORM UNTIL K >= 19
        IF NUM19S-DIGITS(K:1) NOT = "0"
            EXIT PERFORM
        END-IF
        ADD 1 TO K
    END-PERFORM
    MOVE TWENTY TO ND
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
    MOVE ZERO TO ND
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
            *> 10 ** 9: 1 or 2 below 2^31
            ADD 1 TO ND
            IF A >= 2000000000
                MOVE DIGIT-CHARS(3:1) TO DIGBUF(ND:1)
                SUBTRACT 2000000000 FROM A
            ELSE
                MOVE DIGIT-CHARS(2:1) TO DIGBUF(ND:1)
                SUBTRACT 1000000000 FROM A
            END-IF
            MOVE EIGHT TO K
    END-EVALUATE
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
                MOVE DIGIT-CHARS(1:1) TO DIGBUF(ND:1)
            ELSE
                MOVE DIGIT-CHARS(2:1) TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 1) FROM A
            END-IF
        ELSE
            IF A < MUL(K, 3)
                MOVE DIGIT-CHARS(3:1) TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 2) FROM A
            ELSE
                IF A < MUL(K, 4)
                    MOVE DIGIT-CHARS(4:1) TO DIGBUF(ND:1)
                    SUBTRACT MUL(K, 3) FROM A
                ELSE
                    MOVE DIGIT-CHARS(5:1) TO DIGBUF(ND:1)
                    SUBTRACT MUL(K, 4) FROM A
                END-IF
            END-IF
        END-IF
    ELSE
        IF A < MUL(K, 7)
            IF A < MUL(K, 6)
                MOVE DIGIT-CHARS(6:1) TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 5) FROM A
            ELSE
                MOVE DIGIT-CHARS(7:1) TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 6) FROM A
            END-IF
        ELSE
            IF A < MUL(K, 8)
                MOVE DIGIT-CHARS(8:1) TO DIGBUF(ND:1)
                SUBTRACT MUL(K, 7) FROM A
            ELSE
                IF A < MUL(K, 9)
                    MOVE DIGIT-CHARS(9:1) TO DIGBUF(ND:1)
                    SUBTRACT MUL(K, 8) FROM A
                ELSE
                    MOVE DIGIT-CHARS(10:1) TO DIGBUF(ND:1)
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
