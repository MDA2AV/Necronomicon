*> nec-views.cpy - the request's bytes and its body, for a handler's LINKAGE
*> SECTION, mapped when needed:
*>
*>     SET ADDRESS OF NEC-REQ-BYTES TO NEC-REQ-PTR
*>     SET ADDRESS OF NEC-BODY-BYTES TO NEC-BODY-PTR
*>
*> then NEC-REQ-BYTES(NEC-PATH-AT:NEC-PATH-LEN), NEC-BODY-BYTES(1:NEC-BODY-LEN).
01 NEC-REQ-BYTES               PIC X(268435456).
01 NEC-BODY-BYTES              PIC X(268435456).
