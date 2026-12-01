CLASS ReadDerived INHERITS ReadBase:
    DEFINE PRIVATE VARIABLE oStore AS ReadInner NO-UNDO.
    DEFINE PUBLIC PROPERTY aTag AS INTEGER NO-UNDO EXTENT 3
        GET(INPUT pIndex AS INTEGER):
            Gets = Gets + 1.
            RETURN 99.
        END GET.
    DEFINE PUBLIC PROPERTY oTag AS ReadInner NO-UNDO
        GET():
            Gets = Gets + 1.
            RETURN oStore.
        END GET.

    CONSTRUCTOR PUBLIC ReadDerived():
        oStore = NEW ReadInner("derived").
    END CONSTRUCTOR.
END CLASS.
