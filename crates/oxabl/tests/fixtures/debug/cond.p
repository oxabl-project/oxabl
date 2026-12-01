DEFINE TEMP-TABLE ttItem NO-UNDO
    FIELD itemNum  AS INTEGER
    FIELD itemName AS CHARACTER.
DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.
DEFINE VARIABLE iNone  AS INTEGER NO-UNDO INITIAL ?.
DEFINE VARIABLE dRate  AS DECIMAL NO-UNDO.
DEFINE VARIABLE aSlot  AS INTEGER NO-UNDO EXTENT 3.
DEFINE VARIABLE iLast  AS INTEGER NO-UNDO.

PROCEDURE visit:
    DEFINE INPUT PARAMETER ipNum AS INTEGER   NO-UNDO.
    DEFINE INPUT PARAMETER ipTag AS CHARACTER NO-UNDO.
    iLast = ipNum.
    iTotal = iTotal + ipNum.
    MESSAGE "visited" ipNum ipTag.
END PROCEDURE.

dRate = 1.5.
CREATE ttItem.
ASSIGN ttItem.itemNum = 1 ttItem.itemName = "one".
aSlot[2] = 10.
RUN visit (INPUT 1, INPUT "a").
CREATE ttItem.
ASSIGN ttItem.itemNum = 2 ttItem.itemName = "two".
aSlot[2] = 20.
RUN visit (INPUT 2, INPUT "B").
CREATE ttItem.
ASSIGN ttItem.itemNum = 3 ttItem.itemName = "three".
aSlot[2] = 30.
RUN visit (INPUT 3, INPUT "c").
CREATE ttItem.
ASSIGN ttItem.itemNum = 4 ttItem.itemName = "four".
aSlot[2] = 40.
RUN visit (INPUT 4, INPUT "b").
CREATE ttItem.
ASSIGN ttItem.itemNum = 5 ttItem.itemName = "five".
aSlot[2] = 50.
RUN visit (INPUT 5, INPUT "e").
MESSAGE "cond done" iTotal.
