CLASS calls.Calc INHERITS calls.CalcBase:
    DEFINE VARIABLE iSeen AS INTEGER NO-UNDO.

    CONSTRUCTOR PUBLIC Calc():
        iSeen = 1.
    END CONSTRUCTOR.

    METHOD PUBLIC STATIC INTEGER Stat():
        MESSAGE "static ran".
        RETURN 1.
    END METHOD.

    METHOD PUBLIC VOID Inst():
        MESSAGE "instance ran" iSeen.
    END METHOD.

    METHOD PUBLIC VOID Over(INPUT piTimes AS INTEGER):
        MESSAGE "over with one".
    END METHOD.

    METHOD PUBLIC VOID Over():
        MESSAGE "over with none".
    END METHOD.

    METHOD PUBLIC VOID WithArgs(INPUT piTimes AS INTEGER):
        MESSAGE piTimes.
    END METHOD.

    METHOD PRIVATE VOID Hidden():
        MESSAGE "hidden".
    END METHOD.
END CLASS.
