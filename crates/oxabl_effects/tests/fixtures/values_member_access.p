/* A name after `::` is a member of a buffer handle, whatever it is called: a
   field of the table of the phrase is no reason to read it as the table's own
   record. The handle is the value, so the index is bracketed. */
DEFINE VARIABLE hb AS HANDLE NO-UNDO.
FIND Customer WHERE Customer.CustNum = hb::CustNum NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.Comments CONTAINS hb::Comments NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Country = hb::Country AND Customer.City = hb::City NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Name = SUBSTRING(hb::Name, 1, 3) NO-LOCK:
END.
/* The handle is not declared: the index is not known. */
FIND Customer WHERE Customer.CustNum = hx::CustNum NO-LOCK NO-ERROR.
