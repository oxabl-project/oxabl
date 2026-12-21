/* RECID and ROWID of the phrase's own buffer, with the buffer written with a
   database name (I15). */
FIND sports.Customer WHERE RECID(sports.Customer) = 5 NO-LOCK NO-ERROR.
FIND sports.Customer WHERE ROWID(sports.Customer) = ROWID(Order) NO-LOCK NO-ERROR.
FIND Customer WHERE RECID(sports.Customer) = 5 NO-LOCK NO-ERROR.
