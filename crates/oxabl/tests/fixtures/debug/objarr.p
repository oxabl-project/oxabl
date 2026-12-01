DEFINE VARIABLE oObjs  AS Counted NO-UNDO EXTENT 2.
DEFINE VARIABLE iAfter AS INTEGER NO-UNDO.
oObjs[1] = NEW Counted().
iAfter = 1.
iAfter = oObjs[1]:Peek().
MESSAGE "objarr done" iAfter.
