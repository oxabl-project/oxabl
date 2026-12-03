CLASS ShadowSet:
    DEFINE PUBLIC VARIABLE Runs AS INTEGER NO-UNDO.
    DEFINE PUBLIC VARIABLE iVal AS INTEGER NO-UNDO.
    DEFINE PUBLIC VARIABLE oSelf AS ShadowSet NO-UNDO.
    DEFINE PUBLIC PROPERTY Hits AS INTEGER NO-UNDO
        GET():
            Runs = Runs + 1.
            RETURN Runs.
        END GET.

    METHOD PUBLIC VOID Outer():
        DEFINE VARIABLE iVal AS INTEGER NO-UNDO.
        iVal = 3.
        oSelf:Inner().
    END METHOD.

    METHOD PUBLIC VOID Inner():
        iVal = 1.
        iVal = iVal + 0.
    END METHOD.
END CLASS.
