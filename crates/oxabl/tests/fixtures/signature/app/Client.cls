USING pkg.*.

CLASS app.Client:
    DEFINE PUBLIC PROPERTY Main AS pkg.Leaf NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Keep AS Store NO-UNDO GET. SET.
    /*@M*/
    DEFINE PRIVATE VARIABLE depth AS INTEGER NO-UNDO.
    METHOD PUBLIC VOID Work():
        DEFINE VARIABLE total AS DECIMAL NO-UNDO.
        DEFINE VARIABLE wide AS INT64 NO-UNDO.
        DEFINE VARIABLE text1 AS CHARACTER NO-UNDO.
        DEFINE VARIABLE moment AS DATETIME NO-UNDO.
        /*@B*/
        Main = NEW Leaf().
        Keep = NEW Store().
        total = Main:Move(1) + Main:Weight + Main:Area() + Main:Corners().
        Main:Scale(wide).
        Main:Scale(1).
        Main:Scale(1.5).
        Main:Caption = Main:Heading.
        Main:Heading = "h".
        Main:Stamp(Main:Mark).
        wide = Keep:Put(1) + Keep:Put(wide).
        text1 = Keep:Put("a").
        moment = Keep:Put(moment).
        MESSAGE Store:Hits() Store:Limit Base:Made Base:Version pkg.Base:HowMany().
        MESSAGE Keep:Items:Count Keep:Slots[1] Keep:Lookup:Count.
        depth = Main:Sides.
    END METHOD.
END CLASS.
