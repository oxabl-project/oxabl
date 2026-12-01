CLASS Inc:
    DEFINE PUBLIC VARIABLE Runs AS INTEGER NO-UNDO.
    DEFINE PUBLIC PROPERTY Hits AS INTEGER NO-UNDO
        GET():
            Runs = Runs + 1.
            RETURN Runs.
        END GET.

    METHOD PUBLIC INTEGER Peek():
        DEFINE VARIABLE iSeen AS INTEGER NO-UNDO.
        {incbody.i} /* FAKE-INCLUDE incbody.i */
        RETURN iSeen.
    END METHOD.
END CLASS.
