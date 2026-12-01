DEFINE VARIABLE oInc  AS Inc     NO-UNDO.
DEFINE VARIABLE iBack AS INTEGER NO-UNDO.
oInc = NEW Inc().
iBack = oInc:Peek().
MESSAGE "incl done" iBack.
