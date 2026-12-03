CLASS Setter:
    DEFINE PUBLIC VARIABLE Sets AS INTEGER NO-UNDO.
    DEFINE PUBLIC VARIABLE Plain AS CHARACTER NO-UNDO INITIAL "plain".
    DEFINE PUBLIC PROPERTY Prop AS INTEGER NO-UNDO
        GET.
        SET(INPUT pValue AS INTEGER):
            Sets = Sets + 1.
            Prop = pValue.
        END SET.

    METHOD PUBLIC INTEGER Look():
        DEFINE VARIABLE iSeen AS INTEGER NO-UNDO.
        iSeen = 1.
        RETURN iSeen.
    END METHOD.

    METHOD PUBLIC INTEGER Shadow():
        DEFINE VARIABLE Prop AS INTEGER NO-UNDO.
        Prop = 3.
        RETURN Prop.
    END METHOD.
END CLASS.
