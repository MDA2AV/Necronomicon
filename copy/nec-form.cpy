*> nec-form.cpy - a multipart/form-data body, its parts found by nec-form-parse.
*> Under an 01 of your own:
*>
*>     01 UPLOAD.
*>        COPY "nec-form.cpy".
*>
*> A part's name, filename, media type and bytes are offsets into the request's
*> body, NEC-BODY-BYTES in nec-views.cpy, good until the handler returns: nothing
*> is copied, and no file is written - the body, its files with it, is in memory.
   05 NF-ERROR             BINARY-LONG.   *> 0, or why the body was not taken:
                                          *> 1 the request is not multipart/form-data
                                          *> (answer 415); 2 its boundary is missing,
                                          *> empty, longer than 70 or given twice, or
                                          *> its parameters are malformed; 3 the body
                                          *> is not a multipart body in that boundary,
                                          *> or a part breaks RFC 7578 (no form-data
                                          *> Content-Disposition, no name, a name,
                                          *> filename or disposition given twice);
                                          *> 4 it has more parts than NF-PART holds
   05 NF-PART-COUNT        BINARY-LONG.
   05 NF-PART OCCURS 256.
      10 NF-NAME-AT        BINARY-LONG.   *> its Content-Disposition's name
      10 NF-NAME-LEN       BINARY-LONG.
      10 NF-FILE-FLAG      PIC X.
         88 NF-FILE        VALUE "Y".     *> it has a filename: an uploaded file
      10 NF-FILENAME-AT    BINARY-LONG.
      10 NF-FILENAME-LEN   BINARY-LONG.   *> 0 for filename="", a file input left empty
      10 NF-TYPE-AT        BINARY-LONG.   *> its Content-Type, the last one given;
      10 NF-TYPE-LEN       BINARY-LONG.   *> NF-TYPE-LEN 0 when it has none
      10 NF-DATA-AT        BINARY-LONG.   *> its bytes
      10 NF-DATA-LEN       BINARY-LONG.
