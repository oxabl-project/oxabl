DEFINE VARIABLE oShape AS pkg.IShape NO-UNDO.
DEFINE TEMP-TABLE ttPoint NO-UNDO
    FIELD px AS INTEGER
    FIELD py AS INTEGER.

oShape = NEW pkg.Leaf().
oShape:Points(OUTPUT TABLE ttPoint).
MESSAGE oShape:Sides oShape:Area().
oShape = NEW app.Square().
oShape:Drawn:Subscribe("seen").

PROCEDURE seen:
    DEFINE INPUT PARAMETER what AS CHARACTER NO-UNDO.
    MESSAGE what.
END PROCEDURE.
