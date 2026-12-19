*> nec-json-nodes.cpy - a document's tables, to read and change in place. In
*> the LINKAGE SECTION, mapped onto the document at hand:
*>
*>     SET ADDRESS OF NJ-NODES TO NJ-NODES-PTR OF ORDER-DOC
*>     SET ADDRESS OF NJ-SLOTS TO NJ-SLOTS-PTR OF ORDER-DOC
*>     SET ADDRESS OF NJ-BYTES TO NJ-BYTES-PTR OF ORDER-DOC
*>
*> Map them again after a call that may grow the document: parse, new, add,
*> set-string. Nodes, slots and bytes are counted from 1.
01 NJ-NODES.
   05 NJ-NODE OCCURS 16777216.
      10 NJ-TYPE           PIC X.
         88 NJ-NULL        VALUE "n".
         88 NJ-FALSE       VALUE "f".
         88 NJ-TRUE        VALUE "t".
         88 NJ-INT         VALUE "i".       *> NJ-INT-VALUE
         88 NJ-REAL        VALUE "r".       *> NJ-REAL-VALUE
         88 NJ-STRING      VALUE "s".       *> NJ-LEN bytes, NJ-BYTES(NJ-AT:NJ-LEN)
         88 NJ-ARRAY       VALUE "a".       *> NJ-LEN children: NJ-SLOT(NJ-AT) on
         88 NJ-OBJECT      VALUE "o".       *> the same; each child is a member
      10 FILLER            PIC X(3).
      10 NJ-KEY-AT         BINARY-LONG.     *> a member's key: NJ-BYTES(NJ-KEY-AT:NJ-KEY-LEN)
      10 NJ-KEY-LEN        BINARY-LONG.
      10 NJ-LEN            BINARY-LONG.
      10 NJ-INT-VALUE      BINARY-DOUBLE.
      10 NJ-REAL-VALUE     REDEFINES NJ-INT-VALUE USAGE COMP-2.
      10 NJ-AT             REDEFINES NJ-INT-VALUE BINARY-LONG.
01 NJ-SLOTS.
   05 NJ-SLOT              BINARY-LONG OCCURS 67108864.   *> a child's node
01 NJ-BYTES                PIC X(268435456).
