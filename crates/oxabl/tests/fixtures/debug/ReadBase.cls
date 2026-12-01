CLASS ReadBase:
    DEFINE PUBLIC VARIABLE Gets AS INTEGER NO-UNDO.
    DEFINE PRIVATE VARIABLE aTag AS INTEGER NO-UNDO EXTENT 3.
    DEFINE PRIVATE VARIABLE oTag AS ReadInner NO-UNDO.

    METHOD PUBLIC VOID Show():
        aTag[1] = 11.
        aTag[2] = 12.
        oTag = NEW ReadInner("base").
        MESSAGE "base" aTag[2] oTag:Caption.
        aTag[3] = 13.
    END METHOD.
END CLASS.
