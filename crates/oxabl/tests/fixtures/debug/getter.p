DEFINE VARIABLE oCounted AS Counted NO-UNDO.
DEFINE VARIABLE hProc    AS HANDLE   NO-UNDO.
DEFINE VARIABLE iAfter   AS INTEGER  NO-UNDO.
oCounted = NEW Counted().
RUN pers.p PERSISTENT SET hProc.
iAfter = 1.
iAfter = oCounted:Peek().
MESSAGE "getter done" iAfter.
