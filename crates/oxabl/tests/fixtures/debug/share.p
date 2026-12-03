DEFINE TEMP-TABLE ttShared NO-UNDO
    FIELD sKey AS INTEGER.
DEFINE DATASET dsShared FOR ttShared.
DEFINE VARIABLE oB   AS ShareB NO-UNDO.
DEFINE VARIABLE iSum AS INTEGER NO-UNDO.
oB = NEW ShareB().
iSum = 1.
iSum = iSum + oB:Probe().
MESSAGE "share done" iSum.
