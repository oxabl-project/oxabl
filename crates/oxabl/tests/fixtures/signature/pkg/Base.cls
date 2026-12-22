USING Progress.Collections.*.

CLASS pkg.Base ABSTRACT:
    /*@M*/
    DEFINE PRIVATE VARIABLE secret AS INTEGER NO-UNDO INITIAL 3. /*@PV*/
    DEFINE PRIVATE VARIABLE spare AS CHARACTER NO-UNDO. /*@PV*/
    DEFINE VARIABLE idle AS DATE NO-UNDO. /*@PV*/
    DEFINE PRIVATE PROPERTY Own AS INTEGER NO-UNDO GET. SET. /*@PV*/
    DEFINE PROTECTED VARIABLE depth AS INTEGER NO-UNDO INITIAL 1.
    DEFINE PUBLIC VARIABLE Caption AS CHARACTER NO-UNDO INITIAL "base".
    DEFINE PUBLIC STATIC VARIABLE Made AS INTEGER NO-UNDO.
    DEFINE PRIVATE TEMP-TABLE ttTrace NO-UNDO
        FIELD seq AS INTEGER.
    DEFINE PROTECTED TEMP-TABLE ttNode NO-UNDO
        FIELD nodeId AS INTEGER
        FIELD tag AS CHARACTER FORMAT "x(20)"
        INDEX byId IS PRIMARY UNIQUE nodeId.
    DEFINE PROTECTED DATASET dsNode FOR ttNode.
    DEFINE PUBLIC EVENT Moved SIGNATURE VOID (INPUT steps AS INTEGER).
    DEFINE PUBLIC STATIC EVENT Born SIGNATURE VOID ().
    DEFINE PUBLIC PROPERTY Heading AS CHARACTER NO-UNDO
        GET:
            /*@B*/
            RETURN Caption.
        END GET.
        SET(INPUT v AS CHARACTER):
            /*@B*/
            Caption = v.
        END SET.
    DEFINE PUBLIC STATIC PROPERTY Version AS INTEGER NO-UNDO INITIAL 4 GET.
    /*@M*/
    CONSTRUCTOR PROTECTED Base():
        Made = Made + 1. /*@D*/
        /*@B*/
    END CONSTRUCTOR.
    METHOD PUBLIC ABSTRACT INTEGER Corners().
    METHOD PUBLIC INTEGER Move(INPUT steps AS INTEGER):
        /*@B*/
        secret = secret + steps. /*@D*/
        THIS-OBJECT:Moved:Publish(steps). /*@D*/
        RETURN depth + secret.
    END METHOD.
    METHOD PUBLIC VOID Scale(INPUT factor AS INT64):
        depth = depth * 2. /*@D*/
        /*@B*/
    END METHOD.
    METHOD PROTECTED CHARACTER Describe():
        /*@B*/
        RETURN Caption.
    END METHOD.
    METHOD PUBLIC STATIC INTEGER HowMany():
        /*@S*/
        RETURN Made.
    END METHOD.
    METHOD PRIVATE VOID Tidy():
        EMPTY TEMP-TABLE ttTrace. /*@D*/
        /*@B*/
    END METHOD.
    /*@M*/
END CLASS.
