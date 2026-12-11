/* fragment */
/* An include file read on its own: a bare word that is also a field of the
   table may be a variable of the file that includes it. The model names no
   index when the word decides the search. A word qualified with the table, a
   literal and a declared name decide it as before. */
DEFINE VARIABLE Balance AS DECIMAL NO-UNDO.
FIND Customer WHERE Customer.CustNum = 1 AND Customer.Name = Name NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.CustNum = 1 AND Name = Customer.Name NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.CustNum = 1 AND Customer.Name = "x" NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.CustNum = CustNum NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.Name = "x" AND Balance > 0 NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.Country = Country NO-LOCK:
END.
/* A bare logical field may be a variable of the includer. */
FOR EACH Shipment WHERE Shipped NO-LOCK:
END.
FOR EACH Shipment WHERE Shipment.Shipped NO-LOCK:
END.
