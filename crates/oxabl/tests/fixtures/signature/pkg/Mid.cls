CLASS pkg.Mid ABSTRACT INHERITS pkg.Base:
    /*@M*/
    DEFINE PRIVATE VARIABLE cached AS DECIMAL NO-UNDO. /*@PV*/
    DEFINE PRIVATE VARIABLE secret AS CHARACTER NO-UNDO. /*@PV*/
    DEFINE PUBLIC PROPERTY Weight AS DECIMAL NO-UNDO INITIAL 2 GET. PRIVATE SET.
    CONSTRUCTOR PUBLIC Mid():
        SUPER().
        /*@B*/
    END CONSTRUCTOR.
    METHOD PUBLIC OVERRIDE INTEGER Move(INPUT steps AS INTEGER):
        /*@B*/
        RETURN SUPER:Move(steps + 1).
    END METHOD.
    METHOD PUBLIC VOID Scale(INPUT factor AS DECIMAL):
        /*@B*/
    END METHOD.
    METHOD PROTECTED INTEGER Grow(INPUT num AS INTEGER):
        depth = depth + num. /*@D*/
        /*@B*/
        RETURN depth.
    END METHOD.
    /*@M*/
END CLASS.
