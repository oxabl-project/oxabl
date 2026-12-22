USING pkg.*.

DEFINE VARIABLE oBase AS Base NO-UNDO.
DEFINE VARIABLE oTop AS Top NO-UNDO.
DEFINE VARIABLE oClient AS app.Client NO-UNDO.
DEFINE VARIABLE total AS INTEGER NO-UNDO.

oTop = NEW Top().
oBase = oTop.
oTop:Run1().
oBase:Caption = oBase:Heading.
total = oBase:Move(1) + oBase:Corners().
oBase:Scale(total).
oClient = NEW app.Client().
oClient:Work().
oClient:Main:Draw().
MESSAGE total oClient:Main:Sides CAST(oBase, Leaf):Area() TYPE-OF(oBase, Mid).

PROCEDURE watch:
    DEFINE INPUT PARAMETER steps AS INTEGER NO-UNDO.
    MESSAGE steps.
END PROCEDURE.

oBase:Moved:Subscribe("watch").
Base:Born:Subscribe("born").

PROCEDURE born:
END PROCEDURE.
