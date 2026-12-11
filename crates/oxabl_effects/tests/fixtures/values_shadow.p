/* A variable wins over a field and over a buffer of the same name (I16): the
   bare name is a value, so the index is bracketed. */
DEFINE VARIABLE Branch AS CHARACTER NO-UNDO.
FIND Branch WHERE Branch.Branch = Branch NO-LOCK NO-ERROR.
FOR EACH Branch WHERE Branch.Region = Branch NO-LOCK:
END.
FOR EACH Shipment WHERE Shipment.Branch = Branch AND Shipment.Weight > 3 NO-LOCK:
END.
