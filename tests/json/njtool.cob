>>SOURCE FORMAT FREE
*> njtool - Necronomicon's JSON from the command line, for the tests:
*>
*>   njtool FILE [K]               FILE parsed and written back to stdout; with
*>                                 K, every array reordered first (REORDER-ARRAYS,
*>                                 the HttpArena json profile's transform). A
*>                                 parse error prints "error CODE at POS" and
*>                                 exits with status 2.
*>   njtool --bench FILE K COUNT   parse, reorder and write, COUNT times
*>   njtool --parse FILE COUNT     parse, COUNT times
*>   njtool --reorder FILE K COUNT parse once, reorder COUNT times
*>   njtool --dataset FILE N COUNT FILE's items, each given a "total", written
*>                                 COUNT times as {"items": the first N, "count": N}
IDENTIFICATION DIVISION.
PROGRAM-ID. njtool.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 CALL-RESULT         USAGE POINTER.
01 CALL-RESULT-PARTS REDEFINES CALL-RESULT.
   05 RESULT           BINARY-LONG.
   05 FILLER           BINARY-LONG.
01 ARG-1               PIC X(1024).
01 ARG-2               PIC X(1024).
01 ARG-3               PIC X(64).
01 ARG-4               PIC X(64).
01 C-PATH              PIC X(1100).
01 FILE-FD             BINARY-LONG.
01 BUF-PTR             USAGE POINTER.
01 BUF-LEN             BINARY-LONG.
01 BUF-CAP             BINARY-LONG.
01 BUF-SIZE            BINARY-DOUBLE.
01 BUF-ROOM            BINARY-LONG.
01 NEW-PTR             USAGE POINTER.
01 ITERATIONS          BINARY-LONG.
01 ITER                BINARY-LONG.
01 WRITTEN             BINARY-LONG.
01 TO-WRITE            BINARY-LONG.
01 SHOWN               PIC -(9)9.
01 DOC.
   COPY "nec-json.cpy".
01 OUT-SINK.
   COPY "nec-sink.cpy".
01 ROOT                BINARY-LONG.

*> --dataset
01 ITEM-COUNT          BINARY-LONG.
01 WANT-ITEMS          BINARY-LONG.
01 RESP                BINARY-LONG.
01 ITEMS-NODE          BINARY-LONG.
01 COUNT-NODE          BINARY-LONG.
01 ITEM                BINARY-LONG.
01 I                   BINARY-LONG.
01 KEY-TEXT            PIC X(16).
01 KEY-LEN             BINARY-LONG.
01 T-INT               PIC X VALUE "i".
01 T-ARRAY             PIC X VALUE "a".
01 T-OBJECT            PIC X VALUE "o".
01 TOTAL-NODES.
   05 TOTAL-NODE       BINARY-LONG OCCURS 64.
01 PRICE-NODE          BINARY-LONG.
01 QTY-NODE            BINARY-LONG.

*> REORDER-ARRAYS' own
01 K                   BINARY-LONG.
01 RO-STAMP            BINARY-LONG VALUE 0.
01 RO-NODE             BINARY-LONG.
01 RO-N                BINARY-LONG.
01 RO-R                BINARY-LONG.
01 RO-LO               BINARY-LONG.
01 RO-HI               BINARY-LONG.
01 RO-T                BINARY-LONG.
01 RO-J                BINARY-LONG.
01 RO-DV               BINARY-LONG.
01 RO-DIVISORS.
   05 RO-DVS           BINARY-LONG OCCURS 32.
01 RO-MOD-CACHE.
   05 RO-CACHED OCCURS 65536.
      10 RO-SEEN       BINARY-LONG.
      10 RO-MOD        BINARY-LONG.

LINKAGE SECTION.
COPY "nec-json-nodes.cpy".
01 FILE-BYTES          PIC X(268435456).

PROCEDURE DIVISION.
MAIN-LINE.
    ACCEPT ARG-1 FROM ARGUMENT-VALUE
    EVALUATE ARG-1
        WHEN "--bench"
            ACCEPT ARG-2 FROM ARGUMENT-VALUE
            ACCEPT ARG-3 FROM ARGUMENT-VALUE
            ACCEPT ARG-4 FROM ARGUMENT-VALUE
            MOVE ARG-2 TO ARG-1
            PERFORM READ-FILE
            MOVE FUNCTION NUMVAL(ARG-3) TO K
            MOVE FUNCTION NUMVAL(ARG-4) TO ITERATIONS
            PERFORM ITERATIONS TIMES
                CALL "nec-json-parse" USING DOC FILE-BYTES BUF-LEN
                IF NJ-ERROR OF DOC NOT = ZERO
                    PERFORM SHOW-ERROR
                END-IF
                PERFORM REORDER-ARRAYS
                MOVE ZERO TO NS-LEN OF OUT-SINK
                MOVE NJ-ROOT OF DOC TO ROOT
                CALL "nec-json-write" USING DOC ROOT OUT-SINK
            END-PERFORM
            PERFORM WRITE-OUT
        WHEN "--reorder"
            ACCEPT ARG-2 FROM ARGUMENT-VALUE
            ACCEPT ARG-3 FROM ARGUMENT-VALUE
            ACCEPT ARG-4 FROM ARGUMENT-VALUE
            MOVE ARG-2 TO ARG-1
            PERFORM READ-FILE
            MOVE FUNCTION NUMVAL(ARG-3) TO K
            MOVE FUNCTION NUMVAL(ARG-4) TO ITERATIONS
            CALL "nec-json-parse" USING DOC FILE-BYTES BUF-LEN
            PERFORM ITERATIONS TIMES
                PERFORM REORDER-ARRAYS
            END-PERFORM
        WHEN "--parse"
            ACCEPT ARG-2 FROM ARGUMENT-VALUE
            ACCEPT ARG-3 FROM ARGUMENT-VALUE
            MOVE ARG-2 TO ARG-1
            PERFORM READ-FILE
            MOVE FUNCTION NUMVAL(ARG-3) TO ITERATIONS
            PERFORM ITERATIONS TIMES
                CALL "nec-json-parse" USING DOC FILE-BYTES BUF-LEN
            END-PERFORM
        WHEN "--dataset"
            ACCEPT ARG-2 FROM ARGUMENT-VALUE
            ACCEPT ARG-3 FROM ARGUMENT-VALUE
            ACCEPT ARG-4 FROM ARGUMENT-VALUE
            MOVE ARG-2 TO ARG-1
            PERFORM READ-FILE
            MOVE FUNCTION NUMVAL(ARG-3) TO WANT-ITEMS
            MOVE FUNCTION NUMVAL(ARG-4) TO ITERATIONS
            PERFORM SET-UP-DATASET
            PERFORM ITERATIONS TIMES
                MOVE ZERO TO NS-LEN OF OUT-SINK
                CALL "nec-json-write" USING DOC RESP OUT-SINK
            END-PERFORM
            PERFORM WRITE-OUT
        WHEN OTHER
            PERFORM READ-FILE
            CALL "nec-json-parse" USING DOC FILE-BYTES BUF-LEN
            IF NJ-ERROR OF DOC NOT = ZERO
                PERFORM SHOW-ERROR
            END-IF
            ACCEPT ARG-2 FROM ARGUMENT-VALUE
            IF ARG-2 NOT = SPACES
                MOVE FUNCTION NUMVAL(ARG-2) TO K
                PERFORM REORDER-ARRAYS
            END-IF
            MOVE NJ-ROOT OF DOC TO ROOT
            CALL "nec-json-write" USING DOC ROOT OUT-SINK
            PERFORM WRITE-OUT
    END-EVALUATE
    STOP RUN.

SHOW-ERROR.
    MOVE NJ-ERROR OF DOC TO SHOWN
    DISPLAY "error " FUNCTION TRIM(SHOWN) WITH NO ADVANCING
    MOVE NJ-ERROR-AT OF DOC TO SHOWN
    DISPLAY " at " FUNCTION TRIM(SHOWN)
    MOVE 2 TO RETURN-CODE
    STOP RUN.

READ-FILE.
    *> the whole of the file named in ARG-1, into memory at BUF-PTR
    MOVE SPACES TO C-PATH
    STRING ARG-1 DELIMITED BY SPACE X"00" DELIMITED BY SIZE INTO C-PATH
    CALL "open" USING BY REFERENCE C-PATH BY VALUE 0 RETURNING CALL-RESULT
    MOVE RESULT TO FILE-FD
    IF FILE-FD < 0
        DISPLAY "njtool: cannot open " FUNCTION TRIM(ARG-1) UPON SYSERR
        MOVE 3 TO RETURN-CODE
        STOP RUN
    END-IF
    MOVE ZERO TO BUF-LEN
    MOVE 65536 TO BUF-CAP
    MOVE BUF-CAP TO BUF-SIZE
    CALL "malloc" USING BY VALUE BUF-SIZE RETURNING BUF-PTR
    PERFORM FOREVER
        IF BUF-LEN >= BUF-CAP
            ADD BUF-CAP TO BUF-CAP
            MOVE BUF-CAP TO BUF-SIZE
            CALL "realloc" USING BY VALUE BUF-PTR BY VALUE BUF-SIZE RETURNING NEW-PTR
            SET BUF-PTR TO NEW-PTR
        END-IF
        SET ADDRESS OF FILE-BYTES TO BUF-PTR
        COMPUTE BUF-ROOM = BUF-CAP - BUF-LEN
        CALL "read" USING BY VALUE FILE-FD BY REFERENCE FILE-BYTES(BUF-LEN + 1:1)
            BY VALUE BUF-ROOM RETURNING CALL-RESULT
        IF RESULT <= 0
            EXIT PERFORM
        END-IF
        ADD RESULT TO BUF-LEN
    END-PERFORM
    CALL "close" USING BY VALUE FILE-FD RETURNING CALL-RESULT
    SET ADDRESS OF FILE-BYTES TO BUF-PTR.

WRITE-OUT.
    *> the sink to stdout, all of it
    SET ADDRESS OF FILE-BYTES TO NS-PTR OF OUT-SINK
    MOVE ZERO TO WRITTEN
    PERFORM UNTIL WRITTEN >= NS-LEN OF OUT-SINK
        COMPUTE TO-WRITE = NS-LEN OF OUT-SINK - WRITTEN
        CALL "write" USING BY VALUE 1 BY REFERENCE FILE-BYTES(WRITTEN + 1:1)
            BY VALUE TO-WRITE RETURNING CALL-RESULT
        IF RESULT <= 0
            EXIT PERFORM
        END-IF
        ADD RESULT TO WRITTEN
    END-PERFORM.

SET-UP-DATASET.
    *> the dataset, each item given a "total" member; then the answer's shape:
    *> {"items": the first WANT-ITEMS items, "count": WANT-ITEMS}
    CALL "nec-json-parse" USING DOC FILE-BYTES BUF-LEN
    IF NJ-ERROR OF DOC NOT = ZERO
        PERFORM SHOW-ERROR
    END-IF
    MOVE NJ-ROOT OF DOC TO ROOT
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF DOC
    MOVE NJ-LEN(ROOT) TO ITEM-COUNT
    PERFORM VARYING I FROM 1 BY 1 UNTIL I > ITEM-COUNT
        SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF DOC
        SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR OF DOC
        MOVE NJ-SLOT(NJ-AT(ROOT) + I - 1) TO ITEM
        MOVE "price" TO KEY-TEXT
        MOVE 5 TO KEY-LEN
        CALL "nec-json-find" USING DOC ITEM KEY-TEXT KEY-LEN PRICE-NODE
        MOVE "quantity" TO KEY-TEXT
        MOVE 8 TO KEY-LEN
        CALL "nec-json-find" USING DOC ITEM KEY-TEXT KEY-LEN QTY-NODE
        MOVE "total" TO KEY-TEXT
        MOVE 5 TO KEY-LEN
        CALL "nec-json-add" USING DOC ITEM KEY-TEXT KEY-LEN T-INT TOTAL-NODE(I)
        SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF DOC
        COMPUTE NJ-INT-VALUE(TOTAL-NODE(I)) =
            NJ-INT-VALUE(PRICE-NODE) * NJ-INT-VALUE(QTY-NODE) * 6
    END-PERFORM
    CALL "nec-json-new" USING DOC T-OBJECT RESP
    MOVE "items" TO KEY-TEXT
    MOVE 5 TO KEY-LEN
    CALL "nec-json-add" USING DOC RESP KEY-TEXT KEY-LEN T-ARRAY ITEMS-NODE
    MOVE "count" TO KEY-TEXT
    CALL "nec-json-add" USING DOC RESP KEY-TEXT KEY-LEN T-INT COUNT-NODE
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF DOC
    MOVE NJ-AT(ROOT) TO NJ-AT(ITEMS-NODE)
    MOVE WANT-ITEMS TO NJ-LEN(ITEMS-NODE)
    MOVE ZERO TO NJ-INT-VALUE(COUNT-NODE)
    ADD WANT-ITEMS TO NJ-INT-VALUE(COUNT-NODE).

*> ── The HttpArena json profile's transform ─────────────────────────────
*> REORDER-ARRAYS: every array of DOC, at every depth, reversed and then
*> rotated right by K places, K modulo its length. With R = K mod N that is
*> the first R elements reversed in place, and the other N - R reversed in
*> place after them: element i of the R lands at R - 1 - i, the one the
*> reversal put at N - 1 - i, moved right by R and wrapped. K mod N is found
*> by long division (N doubled up to K, then taken off again), once for each
*> length in the request.
REORDER-ARRAYS.
    SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF DOC
    SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR OF DOC
    ADD 1 TO RO-STAMP
    MOVE ZERO TO RO-NODE
    PERFORM NJ-NODE-COUNT OF DOC TIMES
        ADD 1 TO RO-NODE
        IF NJ-ARRAY(RO-NODE)
            IF NJ-LEN(RO-NODE) > 1
                PERFORM REORDER-ARRAY
            END-IF
        END-IF
    END-PERFORM.

REORDER-ARRAY.
    MOVE NJ-LEN(RO-NODE) TO RO-N
    PERFORM K-MOD-N
    *> the first R: slots AT to AT + R - 1
    MOVE NJ-AT(RO-NODE) TO RO-LO
    MOVE RO-LO TO RO-HI
    ADD RO-R TO RO-HI
    SUBTRACT 1 FROM RO-HI
    PERFORM REVERSE-SLOTS
    *> the rest: AT + R to AT + N - 1
    MOVE NJ-AT(RO-NODE) TO RO-LO
    ADD RO-R TO RO-LO
    MOVE NJ-AT(RO-NODE) TO RO-HI
    ADD RO-N TO RO-HI
    SUBTRACT 1 FROM RO-HI
    PERFORM REVERSE-SLOTS.

REVERSE-SLOTS.
    PERFORM UNTIL RO-LO >= RO-HI
        MOVE NJ-SLOT(RO-LO) TO RO-T
        MOVE NJ-SLOT(RO-HI) TO NJ-SLOT(RO-LO)
        MOVE RO-T TO NJ-SLOT(RO-HI)
        ADD 1 TO RO-LO
        SUBTRACT 1 FROM RO-HI
    END-PERFORM.

K-MOD-N.
    *> RO-R = K mod RO-N
    IF RO-N <= 65536
        IF RO-SEEN(RO-N) = RO-STAMP
            MOVE RO-MOD(RO-N) TO RO-R
            EXIT PARAGRAPH
        END-IF
    END-IF
    MOVE K TO RO-R
    MOVE ZERO TO RO-J
    MOVE RO-N TO RO-DV
    PERFORM UNTIL RO-DV > RO-R OR RO-DV > 1073741823
        ADD 1 TO RO-J
        MOVE RO-DV TO RO-DVS(RO-J)
        ADD RO-DV TO RO-DV
    END-PERFORM
    PERFORM UNTIL RO-J = 0
        IF RO-R >= RO-DVS(RO-J)
            SUBTRACT RO-DVS(RO-J) FROM RO-R
        END-IF
        SUBTRACT 1 FROM RO-J
    END-PERFORM
    IF RO-N <= 65536
        MOVE RO-STAMP TO RO-SEEN(RO-N)
        MOVE RO-R TO RO-MOD(RO-N)
    END-IF.
