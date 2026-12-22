CLASS pkg.Top INHERITS pkg.Leaf:
    /*@M*/
    DEFINE PRIVATE VARIABLE secret AS LONGCHAR NO-UNDO. /*@PV*/
    CONSTRUCTOR PUBLIC Top():
        SUPER().
        /*@B*/
        Grow(2).
        depth = depth + 1.
    END CONSTRUCTOR.
    METHOD PUBLIC VOID Run1():
        DEFINE VARIABLE extra AS INTEGER NO-UNDO.
        DEFINE VARIABLE text1 AS CHARACTER NO-UNDO.
        /*@B*/
        extra = Move(1) + Grow(2) + depth + Corners().
        Scale(2).
        Scale(2.5).
        Caption = Describe() + Heading + STRING(Made + Version + Weight + Area()).
        Stamp(Mark).
        FOR EACH ttNode BY ttNode.tag:
            MESSAGE ttNode.nodeId.
        END.
        DATASET dsNode:EMPTY-DATASET().
        text1 = STRING(pkg.Base:HowMany()) + STRING(pkg.Store:Limit) + ToString().
        Moved:Subscribe(OnMoved).
    END METHOD.
    METHOD PRIVATE VOID OnMoved(INPUT steps AS INTEGER):
        MESSAGE steps.
    END METHOD.
END CLASS.
