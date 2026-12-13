/* A table name as written: full, abbreviated, and in DEFINE BUFFER. */
DEFINE BUFFER b FOR cust.
FIND FIRST customer NO-LOCK.
FIND FIRST cust NO-LOCK.
FOR EACH ordhead NO-LOCK: END.
