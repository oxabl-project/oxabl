CLASS pkg.Words:
    /*@M*/
    DEFINE PRIVATE TEMP-TABLE ttWord NO-UNDO
        FIELD method AS CHARACTER
        FIELD private AS CHARACTER
        FIELD destructor AS INTEGER
        FIELD override AS LOGICAL.
    DEFINE PUBLIC PROPERTY method AS CHARACTER NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY private AS CHARACTER NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY constructor AS INTEGER NO-UNDO GET. SET.
    DEFINE PUBLIC STATIC PROPERTY abstract AS INTEGER NO-UNDO GET. SET.
    METHOD PUBLIC VOID Keep():
        /*@B*/
        CREATE ttWord. /*@D*/
        ttWord.method = THIS-OBJECT:method + ttWord.private.
        ttWord.destructor = THIS-OBJECT:constructor + pkg.Words:abstract.
        ttWord.override = TRUE.
    END METHOD.
    /*@M*/
END CLASS.
