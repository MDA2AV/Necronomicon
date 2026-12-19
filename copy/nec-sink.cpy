*> nec-sink.cpy - a growing run of bytes: where a response body, or JSON
*> text, is written. Placed under a group of your own, at level 05 or above:
*>
*>     05 MY-TEXT.
*>        COPY "nec-sink.cpy".
*>
*> NS-PTR is memory from malloc; whatever adds to the run moves it with
*> realloc when it must grow, so read NS-PTR again after each such call.
   10 NS-PTR               USAGE POINTER.
   10 NS-LEN               BINARY-LONG.     *> bytes in it
   10 NS-CAP               BINARY-LONG.     *> bytes it has room for
