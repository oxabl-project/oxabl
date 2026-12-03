DEFINE VARIABLE oDer AS SetDerived NO-UNDO.
DEFINE VARIABLE iGot AS INTEGER NO-UNDO.
oDer = NEW SetDerived().
iGot = oDer:Show().
MESSAGE "hide done" iGot.
