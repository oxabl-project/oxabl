USING pkg.*.

DEFINE TEMP-TABLE ttItem NO-UNDO
    FIELD num AS INTEGER.
DEFINE DATASET dsItem FOR ttItem.
DEFINE VARIABLE oStore AS Store NO-UNDO.
DEFINE VARIABLE total AS INT64 NO-UNDO.
DEFINE VARIABLE text1 AS CHARACTER NO-UNDO.
DEFINE VARIABLE when1 AS DATETIME NO-UNDO.

oStore = NEW Store(3).
oStore:Fill(OUTPUT DATASET dsItem).
total = oStore:Put(2) + oStore:Put(total).
text1 = oStore:Put("x").
when1 = oStore:Put(when1).
oStore:Slots[2] = text1.
MESSAGE total Store:Hits() Store:Limit oStore:Lookup:Count.
