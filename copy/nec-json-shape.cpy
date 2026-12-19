*> nec-json-shape.cpy - how a COBOL record is written as JSON, as JSON GENERATE
*> writes one: described once with nec-shape and the nec-shape- calls, then any
*> record laid out the same way is written with nec-json-generate. Under an 01 of
*> your own, one per kind of record:
*>
*>     01 ITEM-SHAPE.
*>        COPY "nec-json-shape.cpy".
*>
*> A step is a member: the bytes before its value - punctuation and the key,
*> encoded once, when the member was described - and where its value is. The
*> punctuation after a value (a text's closing quote, an array's bracket, the
*> braces of objects that end there) goes in the next step's bytes; the last step
*> has only those.
   05 SH-COUNT             BINARY-LONG.     *> steps; the last one closes the record
   05 SH-DEPTH             BINARY-LONG.     *> objects open while describing it
   05 SH-FIRST             PIC X(16).       *> per depth: Y while the object has no member
   05 SH-PENDING-LEN       BINARY-LONG.     *> punctuation not yet in a step's bytes
   05 SH-PENDING           PIC X(64).
   05 SH-BASE              USAGE POINTER.   *> the record it was described on
   05 SH-STEP OCCURS 64.                    *> nec-json-generate reads one as its ST
      10 SH-KIND           BINARY-LONG.     *> 1 int, 2 long, 3 text, 4 bool, 5 texts,
                                            *> 6 records, 7 the end; 8 text, 9 texts,
                                            *> with a plain mark
      10 SH-OFF            BINARY-LONG.     *> the value, from the record's start
      10 SH-LEN-OFF        BINARY-LONG.     *> 3: its length; 5, 6: the count
      10 SH-STRIDE         BINARY-LONG.     *> 5, 6: from one element to the next
      10 SH-SIZE           BINARY-LONG.     *> 3, 5: the text field's size
      10 SH-ELEM-LEN-OFF   BINARY-LONG.     *> 5: an element's length, from its text
      10 SH-FRAG-LEN       BINARY-LONG.
      10 SH-MARK-OFF       BINARY-LONG.     *> 8: the mark, from the record's start;
                                            *> 9: an element's, from its text
      10 SH-SUB            USAGE POINTER.   *> 6: the first step of the elements' shape
      10 SH-FRAG           PIC X(96).       *> written before the value
