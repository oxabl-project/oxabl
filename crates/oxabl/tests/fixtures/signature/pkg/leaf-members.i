/* Members that pkg.Leaf takes from an include. */
    DEFINE PUBLIC PROPERTY Mark AS CHARACTER NO-UNDO GET. SET.
    DEFINE PRIVATE VARIABLE scratch AS INTEGER NO-UNDO. /*@PV*/
    /*@M*/
    METHOD PUBLIC VOID Stamp(INPUT text1 AS CHARACTER):
        Mark = text1. /*@D*/
        /*@B*/
    END METHOD.
