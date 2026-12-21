/* With no variable, a bare name that is a field of the phrase's table is that
   field (I16), also when the file has a buffer of the same name. The field is
   no value, so nothing brackets the index. In the argument of RECID the name is
   the buffer, a value. */
FIND Branch WHERE Branch.Branch = Branch NO-LOCK NO-ERROR.
FOR EACH Shipment WHERE Shipment.Branch = Branch AND Shipment.Weight > 3 NO-LOCK:
END.
FOR EACH Shipment WHERE Shipment.Branch = STRING(RECID(Branch)) NO-LOCK:
END.
