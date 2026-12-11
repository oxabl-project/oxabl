/* A name that is not a field of the phrase's table is a value (I16). The
   names below are abbreviations of fields of Customer, so only a declaration
   tells them from fields. */
DEFINE VARIABLE Sales AS CHARACTER NO-UNDO.
DEFINE SHARED VARIABLE Cust AS INTEGER NO-UNDO.
DEFINE INPUT PARAMETER Coun AS CHARACTER NO-UNDO.
VAR CHARACTER Na.
DEFINE BUFFER Cit FOR Customer.

/* Declared in the file: a value, so the index is bracketed. */
FOR EACH Customer WHERE Customer.CustNum = Sales NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Name = Cust NO-LOCK:
END.
FOR EACH Customer WHERE Customer.SalesRep = Coun NO-LOCK:
END.
FOR EACH Customer WHERE Customer.CustNum = Na NO-LOCK:
END.
/* Not declared: an abbreviation of a field, or no name that the file knows.
   The index is not known. */
FOR EACH Customer WHERE Customer.CustNum = Bal NO-LOCK:
END.
FOR EACH Customer WHERE Customer.CustNum = noSuchName NO-LOCK:
END.
/* The own table's field, exact or qualified: not a value. */
FOR EACH Customer WHERE Customer.SalesRep = Name NO-LOCK:
END.
FOR EACH Customer WHERE Customer.SalesRep = Customer.Name NO-LOCK:
END.
/* RECID and ROWID of another buffer are values; of the own buffer they are
   not. */
FOR EACH Customer WHERE Customer.CustNum = RECID(Cit) NO-LOCK:
END.
FOR EACH Customer WHERE Customer.SalesRep = STRING(ROWID(Cit)) NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Country = STRING(RECID(Customer)) NO-LOCK:
END.
FOR EACH Customer WHERE RECID(Cit) = Customer.CustNum NO-LOCK:
END.
/* The same rules for a FIND. */
FIND FIRST Customer WHERE Customer.CustNum = Sales NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.CustNum = Bal NO-LOCK NO-ERROR.
/* A bare field of another buffer of the statement is a value. */
FOR EACH Order NO-LOCK, EACH Customer WHERE Customer.CustNum = OrderNum NO-LOCK:
END.
