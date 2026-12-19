>>SOURCE FORMAT FREE
*> nec-json-shape - JSON from COBOL records, the way JSON GENERATE writes it. A
*> record's layout is described once: its fields, their keys and kinds, arrays and
*> objects within it. The keys and punctuation are encoded then, into each member's
*> fragment; writing a record is a fragment and a value per member.
*>
*>     CALL "nec-shape" USING ITEM-SHAPE ITEM(1)
*>     CALL "nec-shape-int" USING ITEM-SHAPE "id" IT-ID(1)
*>     CALL "nec-shape-text" USING ITEM-SHAPE "name" IT-NAME(1) IT-NAME-LEN(1)
*>     ...
*>     CALL "nec-json-generate" USING ITEM-SHAPE ITEM(I) NEC-OUT
*>
*> Fields are named by passing them, from the record the shape was begun with; a
*> record of the same layout anywhere else is written the same way.
*>
*> A text is looked at byte by byte for what JSON escapes, unless it is described
*> with its plain mark - nec-shape-plain-text, nec-shape-plain-texts - a PIC X the
*> record holds beside it: "P" when the value has nothing to escape, as nec-json
*> marks the strings it parses (NJ-STR-PLAIN). A marked value is copied in one move;
*> any other mark, and it is looked at as usual.

*> nec-shape shape record: a new shape, for records laid out like record.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 R-PTR                   USAGE POINTER.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-RECORD                PIC X.
PROCEDURE DIVISION USING B-SHAPE B-RECORD.
    SET R-PTR TO ADDRESS OF B-RECORD
    CALL "nec-shape-begin" USING B-SHAPE R-PTR
    GOBACK.
END PROGRAM nec-shape.

*> nec-shape-int shape key field: a member whose value is a BINARY-LONG.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-int.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 1.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 NO-LEN                  USAGE POINTER VALUE NULL.
01 NO-COUNT                USAGE POINTER VALUE NULL.
01 NO-SUB                  USAGE POINTER VALUE NULL.
01 NO-SIZE                 BINARY-LONG VALUE 0.
01 NO-STRIDE               BINARY-LONG VALUE 0.
01 NO-MARK                 USAGE POINTER VALUE NULL.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-FIELD                 BINARY-LONG.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-FIELD.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    SET F-PTR TO ADDRESS OF B-FIELD
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR NO-LEN NO-COUNT
        NO-SIZE NO-STRIDE NO-SUB NO-MARK
    GOBACK.
END PROGRAM nec-shape-int.

*> nec-shape-long shape key field: a member whose value is a BINARY-DOUBLE.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-long.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 2.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 NO-LEN                  USAGE POINTER VALUE NULL.
01 NO-COUNT                USAGE POINTER VALUE NULL.
01 NO-SUB                  USAGE POINTER VALUE NULL.
01 NO-SIZE                 BINARY-LONG VALUE 0.
01 NO-STRIDE               BINARY-LONG VALUE 0.
01 NO-MARK                 USAGE POINTER VALUE NULL.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-FIELD                 BINARY-DOUBLE.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-FIELD.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    SET F-PTR TO ADDRESS OF B-FIELD
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR NO-LEN NO-COUNT
        NO-SIZE NO-STRIDE NO-SUB NO-MARK
    GOBACK.
END PROGRAM nec-shape-long.

*> nec-shape-text shape key field length: a member whose value is the first length
*> bytes of a PIC X field (length a BINARY-LONG; never more than the field holds).
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-text.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 3.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 L-PTR                   USAGE POINTER.
01 NO-COUNT                USAGE POINTER VALUE NULL.
01 NO-SUB                  USAGE POINTER VALUE NULL.
01 F-SIZE                  BINARY-LONG.
01 NO-STRIDE               BINARY-LONG VALUE 0.
01 NO-MARK                 USAGE POINTER VALUE NULL.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-FIELD                 PIC X ANY LENGTH.
01 B-LENGTH                BINARY-LONG.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-FIELD B-LENGTH.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    MOVE FUNCTION LENGTH(B-FIELD) TO F-SIZE
    SET F-PTR TO ADDRESS OF B-FIELD
    SET L-PTR TO ADDRESS OF B-LENGTH
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR L-PTR NO-COUNT
        F-SIZE NO-STRIDE NO-SUB NO-MARK
    GOBACK.
END PROGRAM nec-shape-text.

*> nec-shape-bool shape key field: a member whose value is a PIC X, true when it
*> is "Y", false otherwise.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-bool.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 4.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 NO-LEN                  USAGE POINTER VALUE NULL.
01 NO-COUNT                USAGE POINTER VALUE NULL.
01 NO-SUB                  USAGE POINTER VALUE NULL.
01 NO-SIZE                 BINARY-LONG VALUE 0.
01 NO-STRIDE               BINARY-LONG VALUE 0.
01 NO-MARK                 USAGE POINTER VALUE NULL.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-FIELD                 PIC X.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-FIELD.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    SET F-PTR TO ADDRESS OF B-FIELD
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR NO-LEN NO-COUNT
        NO-SIZE NO-STRIDE NO-SUB NO-MARK
    GOBACK.
END PROGRAM nec-shape-bool.

*> nec-shape-texts shape key element text length count: a member whose value is
*> an array of texts, from a table whose elements each hold a text and its length
*> (a BINARY-LONG): the table's first element, that element's text and length
*> fields, and how many elements there are (a BINARY-LONG).
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-texts.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 5.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 L-PTR                   USAGE POINTER.
01 C-PTR                   USAGE POINTER.
01 NO-SUB                  USAGE POINTER VALUE NULL.
01 F-SIZE                  BINARY-LONG.
01 E-SIZE                  BINARY-LONG.
01 NO-MARK                 USAGE POINTER VALUE NULL.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-ELEMENT               PIC X ANY LENGTH.
01 B-TEXT                  PIC X ANY LENGTH.
01 B-LENGTH                BINARY-LONG.
01 B-COUNT                 BINARY-LONG.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-ELEMENT B-TEXT B-LENGTH B-COUNT.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    MOVE FUNCTION LENGTH(B-TEXT) TO F-SIZE
    MOVE FUNCTION LENGTH(B-ELEMENT) TO E-SIZE
    SET F-PTR TO ADDRESS OF B-TEXT
    SET L-PTR TO ADDRESS OF B-LENGTH
    SET C-PTR TO ADDRESS OF B-COUNT
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR L-PTR C-PTR
        F-SIZE E-SIZE NO-SUB NO-MARK
    GOBACK.
END PROGRAM nec-shape-texts.

*> nec-shape-plain-text shape key field length mark: nec-shape-text's member, with
*> its plain mark (a PIC X: "P" when the value has nothing JSON escapes).
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-plain-text.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 8.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 L-PTR                   USAGE POINTER.
01 M-PTR                   USAGE POINTER.
01 NO-COUNT                USAGE POINTER VALUE NULL.
01 NO-SUB                  USAGE POINTER VALUE NULL.
01 F-SIZE                  BINARY-LONG.
01 NO-STRIDE               BINARY-LONG VALUE 0.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-FIELD                 PIC X ANY LENGTH.
01 B-LENGTH                BINARY-LONG.
01 B-MARK                  PIC X.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-FIELD B-LENGTH B-MARK.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    MOVE FUNCTION LENGTH(B-FIELD) TO F-SIZE
    SET F-PTR TO ADDRESS OF B-FIELD
    SET L-PTR TO ADDRESS OF B-LENGTH
    SET M-PTR TO ADDRESS OF B-MARK
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR L-PTR NO-COUNT
        F-SIZE NO-STRIDE NO-SUB M-PTR
    GOBACK.
END PROGRAM nec-shape-plain-text.

*> nec-shape-plain-texts shape key element text length mark count:
*> nec-shape-texts' member, each element with its plain mark beside its text.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-plain-texts.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 9.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 L-PTR                   USAGE POINTER.
01 M-PTR                   USAGE POINTER.
01 C-PTR                   USAGE POINTER.
01 NO-SUB                  USAGE POINTER VALUE NULL.
01 F-SIZE                  BINARY-LONG.
01 E-SIZE                  BINARY-LONG.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-ELEMENT               PIC X ANY LENGTH.
01 B-TEXT                  PIC X ANY LENGTH.
01 B-LENGTH                BINARY-LONG.
01 B-MARK                  PIC X.
01 B-COUNT                 BINARY-LONG.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-ELEMENT B-TEXT B-LENGTH B-MARK B-COUNT.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    MOVE FUNCTION LENGTH(B-TEXT) TO F-SIZE
    MOVE FUNCTION LENGTH(B-ELEMENT) TO E-SIZE
    SET F-PTR TO ADDRESS OF B-TEXT
    SET L-PTR TO ADDRESS OF B-LENGTH
    SET M-PTR TO ADDRESS OF B-MARK
    SET C-PTR TO ADDRESS OF B-COUNT
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR L-PTR C-PTR
        F-SIZE E-SIZE NO-SUB M-PTR
    GOBACK.
END PROGRAM nec-shape-plain-texts.

*> nec-shape-records shape key element-shape element count: a member whose value
*> is an array of records, a table's elements, each written with element-shape:
*> the table's first element (element-shape was begun on it) and how many there
*> are (a BINARY-LONG).
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-records.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KIND                    BINARY-LONG VALUE 6.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
01 F-PTR                   USAGE POINTER.
01 C-PTR                   USAGE POINTER.
01 SUB-PTR                 USAGE POINTER.
01 NO-LEN                  USAGE POINTER VALUE NULL.
01 NO-SIZE                 BINARY-LONG VALUE 0.
01 E-SIZE                  BINARY-LONG.
01 NO-MARK                 USAGE POINTER VALUE NULL.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
01 B-SUB.
   COPY "nec-json-shape.cpy".
01 B-ELEMENT               PIC X ANY LENGTH.
01 B-COUNT                 BINARY-LONG.
PROCEDURE DIVISION USING B-SHAPE B-KEY B-SUB B-ELEMENT B-COUNT.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    MOVE FUNCTION LENGTH(B-ELEMENT) TO E-SIZE
    SET F-PTR TO ADDRESS OF B-ELEMENT
    SET C-PTR TO ADDRESS OF B-COUNT
    IF SH-COUNT OF B-SUB < 1 OR SH-COUNT OF B-SUB > 64
        DISPLAY "necronomicon: nec-shape-records with an element shape not begun"
            UPON SYSERR
        STOP RUN
    END-IF
    SET SUB-PTR TO ADDRESS OF SH-STEP OF B-SUB (1)
    CALL "nec-shape-member" USING B-SHAPE KIND KEY-COPY KEY-LEN F-PTR NO-LEN C-PTR
        NO-SIZE E-SIZE SUB-PTR NO-MARK
    GOBACK.
END PROGRAM nec-shape-records.

*> nec-shape-object shape key: the members described next go in an object under
*> key, until nec-shape-end.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-object.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 KEY-COPY                PIC X(64).
01 KEY-LEN                 BINARY-LONG.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
01 B-KEY                   PIC X ANY LENGTH.
PROCEDURE DIVISION USING B-SHAPE B-KEY.
    MOVE FUNCTION LENGTH(B-KEY) TO KEY-LEN
    MOVE B-KEY TO KEY-COPY
    CALL "nec-shape-open" USING B-SHAPE KEY-COPY KEY-LEN
    GOBACK.
END PROGRAM nec-shape-object.

*> nec-shape-end shape: the object nec-shape-object opened is complete.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-end.
DATA DIVISION.
LINKAGE SECTION.
01 B-SHAPE.
   COPY "nec-json-shape.cpy".
PROCEDURE DIVISION USING B-SHAPE.
    CALL "nec-shape-close" USING B-SHAPE
    GOBACK.
END PROGRAM nec-shape-end.

*> nec-shape-member and its entries: the shape's steps, built. Each step's fragment
*> is what comes before its value: punctuation left from the step before (the
*> record's "{", a text's closing quote, an array's "]", a closed object's "}"), a
*> comma unless the object has no member yet, the key, and the value's opening
*> quote or bracket. The last step is always the end, whose fragment closes what
*> is open.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-shape-member.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 P-A                     USAGE POINTER.
01 FILLER REDEFINES P-A.
   05 P-A-LOW              BINARY-LONG.
   05 FILLER               BINARY-LONG.
01 P-B                     USAGE POINTER.
01 FILLER REDEFINES P-B.
   05 P-B-LOW              BINARY-LONG.
   05 FILLER               BINARY-LONG.
01 FRAG                    PIC X(200).
01 FL                      BINARY-LONG.
01 SI                      BINARY-LONG.
01 K                       BINARY-LONG.
01 D                       BINARY-LONG.
01 END-KIND                BINARY-LONG VALUE 7.
01 LITERAL-KIND            BINARY-LONG VALUE 10.
01 CH-X                    PIC X.
01 CH-N REDEFINES CH-X     BINARY-CHAR UNSIGNED.
01 HEX-DIGITS              PIC X(16) VALUE "0123456789abcdef".
01 HI                      BINARY-LONG.
01 LO                      BINARY-LONG.
LINKAGE SECTION.
01 C-SHAPE.
   COPY "nec-json-shape.cpy".
01 C-KIND                  BINARY-LONG.
01 C-KEY                   PIC X(64).
01 C-KEY-LEN               BINARY-LONG.
01 C-FIELD                 USAGE POINTER.
01 C-LEN                   USAGE POINTER.
01 C-COUNT                 USAGE POINTER.
01 C-SIZE                  BINARY-LONG.
01 C-STRIDE                BINARY-LONG.
01 C-SUB                   USAGE POINTER.
01 C-MARK                  USAGE POINTER.
01 C-RECORD                USAGE POINTER.
PROCEDURE DIVISION USING C-SHAPE C-KIND C-KEY C-KEY-LEN C-FIELD C-LEN C-COUNT C-SIZE
    C-STRIDE C-SUB C-MARK.
    *> a member: the end step's place takes it, and the end moves one on
    PERFORM CHECK-BEGUN
    IF C-KEY-LEN > 64
        DISPLAY "necronomicon: a shape member's key is longer than 64 bytes" UPON SYSERR
        STOP RUN
    END-IF
    MOVE ZERO TO FL
    PERFORM TAKE-PENDING
    PERFORM ADD-KEY
    EVALUATE C-KIND
        WHEN 3
        WHEN 8
            PERFORM ADD-QUOTE
        WHEN 5
        WHEN 6
        WHEN 9
            ADD 1 TO FL
            MOVE "[" TO FRAG(FL:1)
    END-EVALUATE
    IF FL > 96
        DISPLAY "necronomicon: a shape member's key is too long" UPON SYSERR
        STOP RUN
    END-IF
    *> a fragment past 32 bytes goes in a step of its own, written whole; the
    *> member's own step then has none
    IF SH-COUNT >= 64 OR (FL > 32 AND SH-COUNT >= 63)
        DISPLAY "necronomicon: a shape has more than 63 steps" UPON SYSERR
        STOP RUN
    END-IF
    MOVE SH-COUNT TO SI
    IF FL > 32
        MOVE LITERAL-KIND TO SH-KIND(SI)
        MOVE FL TO SH-FRAG-LEN(SI)
        MOVE FRAG(1:96) TO SH-FRAG(SI)
        MOVE ZERO TO SH-OFF(SI) SH-LEN-OFF(SI) SH-STRIDE(SI) SH-SIZE(SI)
            SH-ELEM-LEN-OFF(SI) SH-MARK-OFF(SI)
        SET SH-SUB(SI) TO NULL
        ADD 1 TO SH-COUNT SI
        MOVE ZERO TO FL
    END-IF
    MOVE C-KIND TO SH-KIND(SI)
    MOVE FL TO SH-FRAG-LEN(SI)
    MOVE FRAG(1:96) TO SH-FRAG(SI)
    MOVE ZERO TO SH-LEN-OFF(SI) SH-ELEM-LEN-OFF(SI) SH-MARK-OFF(SI)
    MOVE C-SIZE TO SH-SIZE(SI)
    MOVE C-STRIDE TO SH-STRIDE(SI)
    SET SH-SUB(SI) TO C-SUB
    *> where the value is, from the record's start
    SET P-A TO C-FIELD
    SET P-B TO SH-BASE
    MOVE P-A-LOW TO SH-OFF(SI)
    SUBTRACT P-B-LOW FROM SH-OFF(SI)
    IF C-KIND = 3 OR C-KIND = 8
        SET P-A TO C-LEN
        MOVE P-A-LOW TO SH-LEN-OFF(SI)
        SUBTRACT P-B-LOW FROM SH-LEN-OFF(SI)
    END-IF
    IF C-KIND = 8
        *> the mark, from the record's start
        SET P-A TO C-MARK
        MOVE P-A-LOW TO SH-MARK-OFF(SI)
        SUBTRACT P-B-LOW FROM SH-MARK-OFF(SI)
    END-IF
    IF C-KIND = 5 OR C-KIND = 6 OR C-KIND = 9
        *> the count, from the record's start
        SET P-A TO C-COUNT
        MOVE P-A-LOW TO SH-LEN-OFF(SI)
        SUBTRACT P-B-LOW FROM SH-LEN-OFF(SI)
    END-IF
    IF C-KIND = 5 OR C-KIND = 9
        *> an element's length, from its text
        SET P-A TO C-LEN
        SET P-B TO C-FIELD
        MOVE P-A-LOW TO SH-ELEM-LEN-OFF(SI)
        SUBTRACT P-B-LOW FROM SH-ELEM-LEN-OFF(SI)
    END-IF
    IF C-KIND = 9
        *> an element's mark, from its text
        SET P-A TO C-MARK
        MOVE P-A-LOW TO SH-MARK-OFF(SI)
        SUBTRACT P-B-LOW FROM SH-MARK-OFF(SI)
    END-IF
    IF SH-OFF(SI) < 0 OR SH-LEN-OFF(SI) < 0
        DISPLAY "necronomicon: a shape member is not in the shape's record" UPON SYSERR
        STOP RUN
    END-IF
    *> what closes the value goes before the next step's key
    EVALUATE C-KIND
        WHEN 3
        WHEN 8
            MOVE '"' TO SH-PENDING(1:1)
            MOVE 1 TO SH-PENDING-LEN
        WHEN 5
        WHEN 6
        WHEN 9
            MOVE "]" TO SH-PENDING(1:1)
            MOVE 1 TO SH-PENDING-LEN
    END-EVALUATE
    ADD 1 TO SH-COUNT
    PERFORM SET-END
    GOBACK.

ENTRY "nec-shape-begin" USING C-SHAPE C-RECORD.
    MOVE 1 TO SH-COUNT SH-DEPTH
    MOVE SPACES TO SH-FIRST
    MOVE "Y" TO SH-FIRST(1:1)
    MOVE "{" TO SH-PENDING
    MOVE 1 TO SH-PENDING-LEN
    SET SH-BASE TO C-RECORD
    PERFORM SET-END
    GOBACK.

ENTRY "nec-shape-open" USING C-SHAPE C-KEY C-KEY-LEN.
    PERFORM CHECK-BEGUN
    IF C-KEY-LEN > 64
        DISPLAY "necronomicon: a shape object's key is longer than 64 bytes" UPON SYSERR
        STOP RUN
    END-IF
    IF SH-DEPTH >= 16
        DISPLAY "necronomicon: a shape nests more than 16 objects" UPON SYSERR
        STOP RUN
    END-IF
    MOVE ZERO TO FL
    PERFORM TAKE-PENDING
    PERFORM ADD-KEY
    ADD 1 TO FL
    MOVE "{" TO FRAG(FL:1)
    IF FL > 64
        DISPLAY "necronomicon: a shape object's key is too long" UPON SYSERR
        STOP RUN
    END-IF
    MOVE FRAG(1:64) TO SH-PENDING
    MOVE FL TO SH-PENDING-LEN
    ADD 1 TO SH-DEPTH
    MOVE "Y" TO SH-FIRST(SH-DEPTH:1)
    PERFORM SET-END
    GOBACK.

ENTRY "nec-shape-close" USING C-SHAPE.
    PERFORM CHECK-BEGUN
    IF SH-DEPTH > 1
        IF SH-PENDING-LEN >= 64
            DISPLAY "necronomicon: a shape closes too many objects at once" UPON SYSERR
            STOP RUN
        END-IF
        MOVE SH-PENDING-LEN TO FL
        ADD 1 TO FL
        MOVE "}" TO SH-PENDING(FL:1)
        MOVE FL TO SH-PENDING-LEN
        SUBTRACT 1 FROM SH-DEPTH
        PERFORM SET-END
    END-IF
    GOBACK.

CHECK-BEGUN.
    IF SH-COUNT < 1 OR SH-COUNT > 64
        DISPLAY "necronomicon: a shape described before nec-shape began it" UPON SYSERR
        STOP RUN
    END-IF.

TAKE-PENDING.
    IF SH-PENDING-LEN > 0
        MOVE SH-PENDING(1:SH-PENDING-LEN) TO FRAG(1:SH-PENDING-LEN)
        MOVE SH-PENDING-LEN TO FL
        MOVE ZERO TO SH-PENDING-LEN
    END-IF.

ADD-KEY.
    *> a comma unless the object has no member yet, then the key, escaped
    IF SH-FIRST(SH-DEPTH:1) NOT = "Y"
        ADD 1 TO FL
        MOVE "," TO FRAG(FL:1)
    END-IF
    MOVE "N" TO SH-FIRST(SH-DEPTH:1)
    PERFORM ADD-QUOTE
    PERFORM VARYING K FROM 1 BY 1 UNTIL K > C-KEY-LEN OR FL > 150
        MOVE C-KEY(K:1) TO CH-X
        EVALUATE TRUE
            WHEN CH-X = '"' OR CH-X = "\"
                ADD 1 TO FL
                MOVE "\" TO FRAG(FL:1)
                ADD 1 TO FL
                MOVE CH-X TO FRAG(FL:1)
            WHEN CH-N < 32
                ADD 1 TO FL
                MOVE "\u00" TO FRAG(FL:4)
                ADD 5 TO FL
                DIVIDE CH-N BY 16 GIVING HI REMAINDER LO
                MOVE HEX-DIGITS(HI + 1:1) TO FRAG(FL - 1:1)
                MOVE HEX-DIGITS(LO + 1:1) TO FRAG(FL:1)
            WHEN OTHER
                ADD 1 TO FL
                MOVE CH-X TO FRAG(FL:1)
        END-EVALUATE
    END-PERFORM
    PERFORM ADD-QUOTE
    ADD 1 TO FL
    MOVE ":" TO FRAG(FL:1).

ADD-QUOTE.
    ADD 1 TO FL
    MOVE '"' TO FRAG(FL:1).

SET-END.
    *> the last step: what is pending, then a brace for every object open
    MOVE SH-COUNT TO SI
    MOVE END-KIND TO SH-KIND(SI)
    MOVE SPACES TO FRAG
    MOVE ZERO TO FL
    IF SH-PENDING-LEN > 0
        MOVE SH-PENDING(1:SH-PENDING-LEN) TO FRAG(1:SH-PENDING-LEN)
        MOVE SH-PENDING-LEN TO FL
    END-IF
    PERFORM VARYING D FROM 1 BY 1 UNTIL D > SH-DEPTH
        ADD 1 TO FL
        MOVE "}" TO FRAG(FL:1)
    END-PERFORM
    MOVE FL TO SH-FRAG-LEN(SI)
    MOVE FRAG(1:96) TO SH-FRAG(SI)
    MOVE ZERO TO SH-OFF(SI) SH-LEN-OFF(SI) SH-STRIDE(SI) SH-SIZE(SI)
        SH-ELEM-LEN-OFF(SI) SH-MARK-OFF(SI)
    SET SH-SUB(SI) TO NULL.
END PROGRAM nec-shape-member.

*> nec-json-generate shape record sink: the record as JSON, added to the sink (as
*> NEC-OUT): each step's fragment, then its value from the record. Nothing is
*> kept from one call to the next but the tables below. No COMPUTE, MULTIPLY or
*> DIVIDE here: a program with any of them sets up GMP numbers on every call.
IDENTIFICATION DIVISION.
PROGRAM-ID. nec-json-generate.
DATA DIVISION.
WORKING-STORAGE SECTION.
01 SET-UP-DONE             PIC X VALUE "N".
01 CALL-RESULT             USAGE POINTER.
01 ONE                     BINARY-LONG VALUE 1.
*> Moves into the sink are 16 bytes at most: GnuCOBOL moves into a LINKAGE item with
*> memmove, which gcc writes inline up to 16 bytes and calls libc for past that.
*> where the writer is - the step, the record it reads, a value in that record -
*> as addresses and as numbers: a 32-bit offset added to a 64-bit number is plain
*> C, where SET ... UP BY goes through libcob
01 STEP-PTR                USAGE POINTER.
01 STEP-N REDEFINES STEP-PTR BINARY-DOUBLE.
01 REC-PTR                 USAGE POINTER.
01 REC-N REDEFINES REC-PTR BINARY-DOUBLE.
01 VAL-PTR                 USAGE POINTER.
01 VAL-N REDEFINES VAL-PTR BINARY-DOUBLE.
01 LEN-PTR                 USAGE POINTER.
01 LEN-N REDEFINES LEN-PTR BINARY-DOUBLE.
01 MARK-PTR                USAGE POINTER.
01 MARK-N REDEFINES MARK-PTR BINARY-DOUBLE.
*> the array of records being written, innermost; the ones it is in, on FRAMES
01 DEPTH                   BINARY-LONG.
01 A-INDEX                 BINARY-LONG.
01 A-COUNT                 BINARY-LONG.
01 A-STRIDE                BINARY-LONG.
01 A-FIRST-PTR             USAGE POINTER.   *> the elements' shape, its first step
01 A-REC-PTR               USAGE POINTER.   *> the record the array is in
01 A-STEP-PTR              USAGE POINTER.   *> and the array's step in its shape
01 FRAMES.
   05 FR OCCURS 32.
      10 FR-INDEX          BINARY-LONG.
      10 FR-COUNT          BINARY-LONG.
      10 FR-STRIDE         BINARY-LONG.
      10 FILLER            BINARY-LONG.
      10 FR-FIRST-PTR      USAGE POINTER.
      10 FR-REC-PTR        USAGE POINTER.
      10 FR-STEP-PTR       USAGE POINTER.
*> the sink: W bytes in it, and past ROOM-END 512 KiB free or more. Room is made
*> before each record and each element of an array: a record's own steps write
*> less than that (63 steps, each a fragment and at most 6 KiB of escaped text), and
*> a text past 1 KiB makes room for itself.
78 STEP-BYTES              VALUE 136.
01 W                       BINARY-LONG.
01 ROOM-END                BINARY-LONG.
01 NEED                    BINARY-DOUBLE.
01 NEW-CAP                 BINARY-DOUBLE.
01 MAX-CAP                 BINARY-DOUBLE VALUE 2147483647.
01 FIRST-CAP               BINARY-DOUBLE VALUE 1048576.
01 T-LEN                   BINARY-LONG.
01 T-I                     BINARY-LONG.
01 E-I                     BINARY-LONG.
01 E-COUNT                 BINARY-LONG.
01 N32                     BINARY-LONG.
01 N32-NEG                 BINARY-LONG.
01 N-HIGH                  BINARY-LONG.
01 N-LOW                   BINARY-LONG.
01 N-TOP                   BINARY-LONG.
01 TEN-THOUSAND            BINARY-LONG VALUE 10000.
*> libc's div: quotient and remainder come back together, in one register
01 DIV-RESULT              USAGE POINTER.
01 FILLER REDEFINES DIV-RESULT.
   05 DIV-QUOT             BINARY-LONG.
   05 DIV-REM              BINARY-LONG.
01 N64                     BINARY-DOUBLE.
01 FILLER REDEFINES N64.
   05 N64-LOW              BINARY-LONG.
   05 N64-HIGH             BINARY-LONG.
01 TEXT-NUM                PIC X(24).
01 TEXT-NUM-EDIT REDEFINES TEXT-NUM PIC -(19)9.
01 CH-X                    PIC X.
01 CH-N REDEFINES CH-X     BINARY-CHAR UNSIGNED.
*> what is moved into the output: fields, not literals - a literal moved into a
*> reference-modified item goes through libcob
01 CH-YES                  PIC X VALUE "Y".
01 CH-PLAIN                PIC X VALUE "P".
01 CH-QUOTE                PIC X VALUE '"'.
01 CH-COMMA                PIC X VALUE ",".
01 CH-MINUS                PIC X VALUE "-".
01 QUOTE-COMMA-QUOTE       PIC X(3) VALUE '","'.
01 LIT-TRUE                PIC X(4) VALUE "true".
01 LIT-FALSE               PIC X(5) VALUE "false".
01 LIT-MIN-INT             PIC X(11) VALUE "-2147483648".
01 ESC-QUOTE               PIC X(2) VALUE '\"'.
01 ESC-BACKSLASH           PIC X(2) VALUE "\\".
01 ESC-LF                  PIC X(2) VALUE "\n".
01 ESC-CR                  PIC X(2) VALUE "\r".
01 ESC-TAB                 PIC X(2) VALUE "\t".
01 ESC-U00                 PIC X(4) VALUE "\u00".
*> a control byte's two hex digits, at twice its value
01 CTRL-HEX                PIC X(64) VALUE
   "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f".
01 TABLE-I                 BINARY-LONG.
01 D1                      BINARY-LONG.
01 D2                      BINARY-LONG.
01 D3                      BINARY-LONG.
01 D4                      BINARY-LONG.
01 DIGIT-CHARS             PIC X(10) VALUE "0123456789".
*> a byte: 1 when JSON writes it escaped
01 ESC-FLAGS.
   05 ESC-FLAG             BINARY-CHAR UNSIGNED OCCURS 256.
*> 0 to 9999: four digits each, and the same digits from the first that counts,
*> with how many those are
01 QUAD-TABLE.
   05 QUAD                 PIC X(4) OCCURS 10000.
01 QL-TABLE.
   05 QL OCCURS 10000.
      10 QL-DIGITS         PIC X(4).
      10 QL-LEN            BINARY-LONG.
LINKAGE SECTION.
01 G-SHAPE.
   COPY "nec-json-shape.cpy".
01 G-RECORD                PIC X.
01 G-SINK.
   COPY "nec-sink.cpy".
*> one step, laid out as SH-STEP in nec-json-shape.cpy (SET-UP checks the size)
01 ST.
   05 ST-KIND              BINARY-LONG.
   05 ST-OFF               BINARY-LONG.
   05 ST-LEN-OFF           BINARY-LONG.
   05 ST-STRIDE            BINARY-LONG.
   05 ST-SIZE              BINARY-LONG.
   05 ST-ELEM-LEN-OFF      BINARY-LONG.
   05 ST-FRAG-LEN          BINARY-LONG.
   05 ST-MARK-OFF          BINARY-LONG.
   05 ST-SUB               USAGE POINTER.
   05 ST-FRAG              PIC X(96).
01 J-OUT                   PIC X(268435456).
01 V-INT                   BINARY-LONG.
01 V-UINT REDEFINES V-INT  BINARY-LONG UNSIGNED.
01 V-LONG                  BINARY-DOUBLE.
01 V-FLAG                  PIC X.
01 V-MARK                  PIC X.
01 V-TEXT                  PIC X(268435456).
01 V-CODES REDEFINES V-TEXT.
   05 V-CODE               BINARY-CHAR UNSIGNED OCCURS 268435456.
PROCEDURE DIVISION USING G-SHAPE G-RECORD G-SINK.
GENERATE-BEGIN.
    IF SET-UP-DONE = "N"
        PERFORM SET-UP
    END-IF
    MOVE NS-LEN OF G-SINK TO W
    PERFORM MAKE-ROOM
    SET REC-PTR TO ADDRESS OF G-RECORD
    SET STEP-PTR TO ADDRESS OF SH-STEP(1)
    MOVE ZERO TO DEPTH.

NEXT-STEP.
    *> a step: its fragment, then its value
    SET ADDRESS OF ST TO STEP-PTR
    MOVE ST-FRAG(1:16) TO J-OUT(W + 1:16)
    MOVE ST-FRAG(17:16) TO J-OUT(W + 17:16)
    ADD ST-FRAG-LEN TO W
    MOVE REC-N TO VAL-N
    ADD ST-OFF TO VAL-N
    GO TO STEP-INT STEP-LONG STEP-TEXT STEP-BOOL STEP-TEXTS STEP-RECORDS STEP-END
        STEP-PLAIN-TEXT STEP-PLAIN-TEXTS STEP-LITERAL
        DEPENDING ON ST-KIND.
    GO TO STEP-END.

STEP-INT.
    *> 0 to 9999, the usual, straight from the table
    SET ADDRESS OF V-INT TO VAL-PTR
    IF V-UINT < 10000
        MOVE QL-DIGITS(V-INT + 1) TO J-OUT(W + 1:4)
        ADD QL-LEN(V-INT + 1) TO W
    ELSE
        MOVE V-INT TO N32
        PERFORM WRITE-INT32
    END-IF
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-LONG.
    SET ADDRESS OF V-LONG TO VAL-PTR
    MOVE V-LONG TO N64
    PERFORM WRITE-INT64
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-TEXT.
    SET ADDRESS OF V-TEXT TO VAL-PTR
    MOVE REC-N TO LEN-N
    ADD ST-LEN-OFF TO LEN-N
    SET ADDRESS OF V-INT TO LEN-PTR
    MOVE V-INT TO T-LEN
    PERFORM WRITE-TEXT
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-PLAIN-TEXT.
    *> marked plain and 32 bytes or fewer, from a field of 32 or more: one move
    SET ADDRESS OF V-TEXT TO VAL-PTR
    MOVE REC-N TO LEN-N
    ADD ST-LEN-OFF TO LEN-N
    SET ADDRESS OF V-INT TO LEN-PTR
    MOVE REC-N TO MARK-N
    ADD ST-MARK-OFF TO MARK-N
    SET ADDRESS OF V-MARK TO MARK-PTR
    IF V-MARK = CH-PLAIN AND V-UINT <= 32 AND ST-SIZE >= 32
        MOVE V-TEXT(1:16) TO J-OUT(W + 1:16)
        MOVE V-TEXT(17:16) TO J-OUT(W + 17:16)
        ADD V-INT TO W
    ELSE
        MOVE V-INT TO T-LEN
        IF V-MARK = CH-PLAIN
            PERFORM COPY-TEXT
        ELSE
            PERFORM WRITE-TEXT
        END-IF
    END-IF
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-BOOL.
    SET ADDRESS OF V-FLAG TO VAL-PTR
    IF V-FLAG = CH-YES
        MOVE LIT-TRUE TO J-OUT(W + 1:4)
        ADD 4 TO W
    ELSE
        MOVE LIT-FALSE TO J-OUT(W + 1:5)
        ADD 5 TO W
    END-IF
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-TEXTS.
    *> each text quoted, a comma between; the "]" is the next step's
    MOVE REC-N TO LEN-N
    ADD ST-LEN-OFF TO LEN-N
    SET ADDRESS OF V-INT TO LEN-PTR
    MOVE V-INT TO E-COUNT
    PERFORM VARYING E-I FROM ONE BY 1 UNTIL E-I > E-COUNT
        IF W > ROOM-END
            PERFORM MAKE-ROOM
        END-IF
        IF E-I = 1
            MOVE CH-QUOTE TO J-OUT(W + 1:1)
            ADD 1 TO W
        ELSE
            MOVE QUOTE-COMMA-QUOTE TO J-OUT(W + 1:3)
            ADD 3 TO W
        END-IF
        SET ADDRESS OF V-TEXT TO VAL-PTR
        MOVE VAL-N TO LEN-N
        ADD ST-ELEM-LEN-OFF TO LEN-N
        SET ADDRESS OF V-INT TO LEN-PTR
        MOVE V-INT TO T-LEN
        PERFORM WRITE-TEXT
        ADD ST-STRIDE TO VAL-N
    END-PERFORM
    IF E-COUNT > 0
        MOVE CH-QUOTE TO J-OUT(W + 1:1)
        ADD 1 TO W
    END-IF
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-PLAIN-TEXTS.
    MOVE REC-N TO LEN-N
    ADD ST-LEN-OFF TO LEN-N
    SET ADDRESS OF V-INT TO LEN-PTR
    MOVE V-INT TO E-COUNT
    PERFORM VARYING E-I FROM ONE BY 1 UNTIL E-I > E-COUNT
        IF W > ROOM-END
            PERFORM MAKE-ROOM
        END-IF
        IF E-I = 1
            MOVE CH-QUOTE TO J-OUT(W + 1:1)
            ADD 1 TO W
        ELSE
            MOVE QUOTE-COMMA-QUOTE TO J-OUT(W + 1:3)
            ADD 3 TO W
        END-IF
        SET ADDRESS OF V-TEXT TO VAL-PTR
        MOVE VAL-N TO LEN-N
        ADD ST-ELEM-LEN-OFF TO LEN-N
        SET ADDRESS OF V-INT TO LEN-PTR
        MOVE VAL-N TO MARK-N
        ADD ST-MARK-OFF TO MARK-N
        SET ADDRESS OF V-MARK TO MARK-PTR
        IF V-MARK = CH-PLAIN AND V-UINT <= 32 AND ST-SIZE >= 32
            MOVE V-TEXT(1:16) TO J-OUT(W + 1:16)
            MOVE V-TEXT(17:16) TO J-OUT(W + 17:16)
            ADD V-INT TO W
        ELSE
            MOVE V-INT TO T-LEN
            IF V-MARK = CH-PLAIN
                PERFORM COPY-TEXT
            ELSE
                PERFORM WRITE-TEXT
            END-IF
        END-IF
        ADD ST-STRIDE TO VAL-N
    END-PERFORM
    IF E-COUNT > 0
        MOVE CH-QUOTE TO J-OUT(W + 1:1)
        ADD 1 TO W
    END-IF
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-LITERAL.
    *> a fragment past 32 bytes, whole; the member's step after this has none
    SUBTRACT ST-FRAG-LEN FROM W
    MOVE ST-FRAG TO J-OUT(W + 1:96)
    ADD ST-FRAG-LEN TO W
    ADD STEP-BYTES TO STEP-N
    GO TO NEXT-STEP.

STEP-RECORDS.
    *> the first element, with the elements' shape; none leaves the "[" to the
    *> next step's "]"
    MOVE REC-N TO LEN-N
    ADD ST-LEN-OFF TO LEN-N
    SET ADDRESS OF V-INT TO LEN-PTR
    IF V-INT <= 0 OR DEPTH >= 32
        ADD STEP-BYTES TO STEP-N
        GO TO NEXT-STEP
    END-IF
    IF W > ROOM-END
        PERFORM MAKE-ROOM
    END-IF
    IF DEPTH > 0
        MOVE A-INDEX TO FR-INDEX(DEPTH)
        MOVE A-COUNT TO FR-COUNT(DEPTH)
        MOVE A-STRIDE TO FR-STRIDE(DEPTH)
        SET FR-FIRST-PTR(DEPTH) TO A-FIRST-PTR
        SET FR-REC-PTR(DEPTH) TO A-REC-PTR
        SET FR-STEP-PTR(DEPTH) TO A-STEP-PTR
    END-IF
    ADD 1 TO DEPTH
    MOVE ONE TO A-INDEX
    MOVE V-INT TO A-COUNT
    MOVE ST-STRIDE TO A-STRIDE
    SET A-FIRST-PTR TO ST-SUB
    SET A-REC-PTR TO REC-PTR
    SET A-STEP-PTR TO STEP-PTR
    SET REC-PTR TO VAL-PTR
    SET STEP-PTR TO ST-SUB
    GO TO NEXT-STEP.

STEP-END.
    *> its fragment closed the record: then the array's next element, or the step
    *> after the array
    IF DEPTH = 0
        GO TO GENERATE-END
    END-IF
    IF A-INDEX < A-COUNT
        IF W > ROOM-END
            PERFORM MAKE-ROOM
        END-IF
        MOVE CH-COMMA TO J-OUT(W + 1:1)
        ADD 1 TO W
        ADD 1 TO A-INDEX
        ADD A-STRIDE TO REC-N
        SET STEP-PTR TO A-FIRST-PTR
        GO TO NEXT-STEP
    END-IF
    SET REC-PTR TO A-REC-PTR
    SET STEP-PTR TO A-STEP-PTR
    ADD STEP-BYTES TO STEP-N
    SUBTRACT 1 FROM DEPTH
    IF DEPTH > 0
        MOVE FR-INDEX(DEPTH) TO A-INDEX
        MOVE FR-COUNT(DEPTH) TO A-COUNT
        MOVE FR-STRIDE(DEPTH) TO A-STRIDE
        SET A-FIRST-PTR TO FR-FIRST-PTR(DEPTH)
        SET A-REC-PTR TO FR-REC-PTR(DEPTH)
        SET A-STEP-PTR TO FR-STEP-PTR(DEPTH)
    END-IF
    GO TO NEXT-STEP.

GENERATE-END.
    MOVE W TO NS-LEN OF G-SINK
    GOBACK.

WRITE-TEXT.
    *> T-LEN bytes of V-TEXT, never past the field; in one move when none needs
    *> escaping, as most text does not
    IF T-LEN > ST-SIZE
        MOVE ST-SIZE TO T-LEN
    END-IF
    IF T-LEN <= 0
        EXIT PARAGRAPH
    END-IF
    IF T-LEN > 1024
        PERFORM ROOM-FOR-TEXT
    END-IF
    PERFORM VARYING T-I FROM ONE BY 1 UNTIL T-I > T-LEN
        IF ESC-FLAG(V-CODE(T-I) + 1) NOT = 0
            PERFORM WRITE-ESCAPED
            EXIT PARAGRAPH
        END-IF
    END-PERFORM
    PERFORM COPY-PLAIN.

COPY-TEXT.
    *> a text its mark says has nothing to escape: T-LEN bytes, never past the field
    IF T-LEN > ST-SIZE
        MOVE ST-SIZE TO T-LEN
    END-IF
    IF T-LEN <= 0
        EXIT PARAGRAPH
    END-IF
    IF T-LEN > 1024
        PERFORM ROOM-FOR-PLAIN
    END-IF
    PERFORM COPY-PLAIN.

COPY-PLAIN.
    IF T-LEN <= 32 AND ST-SIZE >= 32
        MOVE V-TEXT(1:16) TO J-OUT(W + 1:16)
        MOVE V-TEXT(17:16) TO J-OUT(W + 17:16)
    ELSE
        CALL "memcpy" USING BY REFERENCE J-OUT(W + 1:) BY REFERENCE V-TEXT
            BY VALUE T-LEN RETURNING CALL-RESULT
    END-IF
    ADD T-LEN TO W.

WRITE-ESCAPED.
    PERFORM VARYING T-I FROM ONE BY 1 UNTIL T-I > T-LEN
        MOVE V-TEXT(T-I:1) TO CH-X
        IF ESC-FLAG(CH-N + 1) = 0
            ADD 1 TO W
            MOVE CH-X TO J-OUT(W:1)
        ELSE
            EVALUATE CH-N
                WHEN 34
                    MOVE ESC-QUOTE TO J-OUT(W + 1:2)
                    ADD 2 TO W
                WHEN 92
                    MOVE ESC-BACKSLASH TO J-OUT(W + 1:2)
                    ADD 2 TO W
                WHEN 10
                    MOVE ESC-LF TO J-OUT(W + 1:2)
                    ADD 2 TO W
                WHEN 13
                    MOVE ESC-CR TO J-OUT(W + 1:2)
                    ADD 2 TO W
                WHEN 9
                    MOVE ESC-TAB TO J-OUT(W + 1:2)
                    ADD 2 TO W
                WHEN OTHER
                    MOVE ESC-U00 TO J-OUT(W + 1:4)
                    ADD 4 TO W
                    MOVE CTRL-HEX(CH-N + CH-N + 1:2) TO J-OUT(W + 1:2)
                    ADD 2 TO W
            END-EVALUATE
        END-IF
    END-PERFORM.

ROOM-FOR-TEXT.
    *> a long text: room for it escaped at its worst, six bytes a byte
    MOVE W TO NEED
    ADD T-LEN TO NEED
    ADD T-LEN TO NEED
    ADD T-LEN TO NEED
    ADD T-LEN TO NEED
    ADD T-LEN TO NEED
    ADD T-LEN TO NEED
    ADD 524288 TO NEED
    IF NEED > NS-CAP OF G-SINK
        PERFORM GROW-SINK
        PERFORM SET-ROOM-END
    END-IF.

ROOM-FOR-PLAIN.
    *> a long text with nothing to escape: room for its bytes
    MOVE W TO NEED
    ADD T-LEN TO NEED
    ADD 524288 TO NEED
    IF NEED > NS-CAP OF G-SINK
        PERFORM GROW-SINK
        PERFORM SET-ROOM-END
    END-IF.

WRITE-INT32.
    *> N32 in decimal: below 10000 from the table, above it in groups of four
    IF N32 < 0
        IF N32 = -2147483648
            MOVE LIT-MIN-INT TO J-OUT(W + 1:11)
            ADD 11 TO W
            EXIT PARAGRAPH
        END-IF
        MOVE CH-MINUS TO J-OUT(W + 1:1)
        ADD 1 TO W
        MOVE ZERO TO N32-NEG
        SUBTRACT N32 FROM N32-NEG
        MOVE N32-NEG TO N32
    END-IF
    IF N32 < 10000
        MOVE QL-DIGITS(N32 + 1) TO J-OUT(W + 1:4)
        ADD QL-LEN(N32 + 1) TO W
        EXIT PARAGRAPH
    END-IF
    CALL "div" USING BY VALUE N32 BY VALUE TEN-THOUSAND RETURNING DIV-RESULT
    MOVE DIV-QUOT TO N-HIGH
    MOVE DIV-REM TO N-LOW
    IF N-HIGH < 10000
        MOVE QL-DIGITS(N-HIGH + 1) TO J-OUT(W + 1:4)
        ADD QL-LEN(N-HIGH + 1) TO W
    ELSE
        CALL "div" USING BY VALUE N-HIGH BY VALUE TEN-THOUSAND RETURNING DIV-RESULT
        MOVE DIV-QUOT TO N-TOP
        MOVE QL-DIGITS(N-TOP + 1) TO J-OUT(W + 1:4)
        ADD QL-LEN(N-TOP + 1) TO W
        MOVE DIV-REM TO N-HIGH
        MOVE QUAD(N-HIGH + 1) TO J-OUT(W + 1:4)
        ADD 4 TO W
    END-IF
    MOVE QUAD(N-LOW + 1) TO J-OUT(W + 1:4)
    ADD 4 TO W.

WRITE-INT64.
    *> N64: in 32 bits when it fits, the usual; otherwise libcob's own edit
    IF (N64-HIGH = 0 AND N64-LOW >= 0) OR (N64-HIGH = -1 AND N64-LOW < 0)
        MOVE N64-LOW TO N32
        PERFORM WRITE-INT32
        EXIT PARAGRAPH
    END-IF
    MOVE SPACES TO TEXT-NUM
    MOVE N64 TO TEXT-NUM-EDIT
    PERFORM VARYING T-I FROM ONE BY 1 UNTIL T-I > 24
        IF TEXT-NUM(T-I:1) NOT = SPACE
            ADD 1 TO W
            MOVE TEXT-NUM(T-I:1) TO J-OUT(W:1)
        END-IF
    END-PERFORM.

MAKE-ROOM.
    *> room for a record: 512 KiB past ROOM-END, 1 MiB past W
    MOVE W TO NEED
    ADD 1048576 TO NEED
    IF NEED > NS-CAP OF G-SINK
        PERFORM GROW-SINK
    END-IF
    PERFORM SET-ROOM-END.

SET-ROOM-END.
    MOVE NS-CAP OF G-SINK TO ROOM-END
    SUBTRACT 524288 FROM ROOM-END
    SET ADDRESS OF J-OUT TO NS-PTR OF G-SINK.

GROW-SINK.
    *> the sink, grown to hold NEED bytes
    MOVE NS-CAP OF G-SINK TO NEW-CAP
    IF NEW-CAP < FIRST-CAP
        MOVE FIRST-CAP TO NEW-CAP
    END-IF
    PERFORM UNTIL NEW-CAP >= NEED
        ADD NEW-CAP TO NEW-CAP
    END-PERFORM
    IF NEW-CAP > MAX-CAP
        IF NEED > MAX-CAP
            DISPLAY "necronomicon: a JSON body past 2 GiB" UPON SYSERR
            STOP RUN
        END-IF
        MOVE MAX-CAP TO NEW-CAP
    END-IF
    CALL "realloc" USING BY VALUE NS-PTR OF G-SINK BY VALUE NEW-CAP RETURNING CALL-RESULT
    IF CALL-RESULT = NULL
        DISPLAY "necronomicon: no memory for a JSON body" UPON SYSERR
        STOP RUN
    END-IF
    SET NS-PTR OF G-SINK TO CALL-RESULT
    MOVE NEW-CAP TO NS-CAP OF G-SINK.

SET-UP.
    IF LENGTH OF ST NOT = LENGTH OF SH-STEP(1) OR LENGTH OF ST NOT = STEP-BYTES
        DISPLAY "necronomicon: nec-json-generate's step is not the shape's" UPON SYSERR
        STOP RUN
    END-IF
    PERFORM VARYING TABLE-I FROM 1 BY 1 UNTIL TABLE-I > 256
        MOVE ZERO TO ESC-FLAG(TABLE-I)
    END-PERFORM
    PERFORM VARYING TABLE-I FROM 1 BY 1 UNTIL TABLE-I > 32
        MOVE 1 TO ESC-FLAG(TABLE-I)
    END-PERFORM
    MOVE 1 TO ESC-FLAG(35)                      *> "
    MOVE 1 TO ESC-FLAG(93)                      *> \
    MOVE ZERO TO TABLE-I
    PERFORM VARYING D1 FROM 1 BY 1 UNTIL D1 > 10
      PERFORM VARYING D2 FROM 1 BY 1 UNTIL D2 > 10
        PERFORM VARYING D3 FROM 1 BY 1 UNTIL D3 > 10
          PERFORM VARYING D4 FROM 1 BY 1 UNTIL D4 > 10
            ADD 1 TO TABLE-I
            MOVE DIGIT-CHARS(D1:1) TO QUAD(TABLE-I)(1:1)
            MOVE DIGIT-CHARS(D2:1) TO QUAD(TABLE-I)(2:1)
            MOVE DIGIT-CHARS(D3:1) TO QUAD(TABLE-I)(3:1)
            MOVE DIGIT-CHARS(D4:1) TO QUAD(TABLE-I)(4:1)
            MOVE SPACES TO QL-DIGITS(TABLE-I)
            EVALUATE TRUE
                WHEN TABLE-I <= 10
                    MOVE QUAD(TABLE-I)(4:1) TO QL-DIGITS(TABLE-I)
                    MOVE 1 TO QL-LEN(TABLE-I)
                WHEN TABLE-I <= 100
                    MOVE QUAD(TABLE-I)(3:2) TO QL-DIGITS(TABLE-I)
                    MOVE 2 TO QL-LEN(TABLE-I)
                WHEN TABLE-I <= 1000
                    MOVE QUAD(TABLE-I)(2:3) TO QL-DIGITS(TABLE-I)
                    MOVE 3 TO QL-LEN(TABLE-I)
                WHEN OTHER
                    MOVE QUAD(TABLE-I) TO QL-DIGITS(TABLE-I)
                    MOVE 4 TO QL-LEN(TABLE-I)
            END-EVALUATE
          END-PERFORM
        END-PERFORM
      END-PERFORM
    END-PERFORM
    MOVE "Y" TO SET-UP-DONE.
END PROGRAM nec-json-generate.
