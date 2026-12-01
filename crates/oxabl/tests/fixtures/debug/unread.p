DEFINE VARIABLE oCounted AS Counted NO-UNDO.
DEFINE VARIABLE iSeen    AS INTEGER NO-UNDO.
/* FAKE-SILENT-DISPLAY:iSeen */
oCounted = NEW Counted().
iSeen = oCounted:Peek().
MESSAGE "unread done" iSeen.
