CLASS Holder INHERITS HolderBase:
    DEFINE PUBLIC VARIABLE Tag AS CHARACTER NO-UNDO INITIAL "tag".
    DEFINE PUBLIC VARIABLE Sizes AS INTEGER NO-UNDO EXTENT 2.
    DEFINE PUBLIC VARIABLE Inner AS HolderBase NO-UNDO.

    CONSTRUCTOR PUBLIC Holder(INPUT pMemo AS CHARACTER):
        SUPER(pMemo).
        Sizes[1] = 11.
        Sizes[2] = 22.
        Inner = NEW HolderBase("nested").
    END CONSTRUCTOR.

    METHOD PUBLIC CHARACTER Describe(INPUT pPrefix AS CHARACTER):
        DEFINE VARIABLE cOut AS CHARACTER NO-UNDO.
        cOut = pPrefix + Memo.
        RETURN cOut.
    END METHOD.
END CLASS.
