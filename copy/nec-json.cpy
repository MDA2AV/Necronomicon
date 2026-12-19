*> nec-json.cpy - a JSON document. Under an 01 of your own, one per document:
*>
*>     01 ORDER-DOC.
*>        COPY "nec-json.cpy".
*>
*> A new document is empty. nec-json-parse fills it from text; nec-json-new,
*> nec-json-add and nec-json-set-string build it node by node; nec-json-write
*> writes a node out as text. The nodes, their child slots and the bytes of
*> their keys and strings live in memory of the document's own, mapped by
*> nec-json-nodes.cpy, that grows as needed; nec-json-free gives it back.
   05 NJ-ROOT              BINARY-LONG.     *> the root node; 0 when there is none
   05 NJ-ERROR             BINARY-LONG.     *> 0, or why the last parse failed:
                                            *> 1 the text ended early, 2 a byte out of
                                            *> place, 3 a bad number, 4 a bad string,
                                            *> 5 nested too deep, 6 more after the value,
                                            *> 7 out of memory
   05 NJ-ERROR-AT          BINARY-LONG.     *> where: the byte of the text, from 1
   05 NJ-NODES-PTR         USAGE POINTER.
   05 NJ-NODE-COUNT        BINARY-LONG.
   05 NJ-NODE-CAP          BINARY-LONG.
   05 NJ-SLOTS-PTR         USAGE POINTER.
   05 NJ-SLOT-COUNT        BINARY-LONG.
   05 NJ-SLOT-CAP          BINARY-LONG.
   05 NJ-BYTES-PTR         USAGE POINTER.
   05 NJ-BYTE-COUNT        BINARY-LONG.
   05 NJ-BYTE-CAP          BINARY-LONG.
   05 NJ-STACK-PTR         USAGE POINTER.   *> the parser's and the writer's own
   05 NJ-STACK-CAP         BINARY-LONG.
