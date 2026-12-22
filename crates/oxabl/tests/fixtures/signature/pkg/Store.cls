USING Progress.Collections.*.

CLASS pkg.Store FINAL:
    /*@M*/
    DEFINE PRIVATE STATIC VARIABLE hits AS INTEGER NO-UNDO. /*@PV*/
    DEFINE PRIVATE VARIABLE latest AS CHARACTER NO-UNDO. /*@PV*/
    DEFINE PRIVATE STATIC TEMP-TABLE ttCache NO-UNDO
        FIELD cacheKey AS CHARACTER
        FIELD cacheValue AS CHARACTER
        INDEX byKey cacheKey.
    DEFINE PRIVATE TEMP-TABLE ttItem NO-UNDO
        FIELD num AS INTEGER.
    DEFINE PRIVATE DATASET dsItem FOR ttItem.
    DEFINE PUBLIC PROPERTY Items AS Progress.Collections.IList<Progress.Lang.Object> NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Lookup AS Progress.Collections.IMap<Progress.Lang.Object, Progress.Lang.Object> NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Slots AS CHARACTER EXTENT 3 NO-UNDO GET. SET.
    DEFINE PUBLIC STATIC PROPERTY Limit AS INTEGER NO-UNDO INITIAL 10 GET.
    CONSTRUCTOR STATIC Store():
        hits = 0. /*@D*/
        /*@S*/
    END CONSTRUCTOR.
    CONSTRUCTOR PUBLIC Store():
        Items = NEW List<Progress.Lang.Object>(). /*@D*/
        /*@B*/
    END CONSTRUCTOR.
    CONSTRUCTOR PUBLIC Store(INPUT cap AS INTEGER):
        THIS-OBJECT().
        /*@B*/
    END CONSTRUCTOR.
    METHOD PUBLIC INTEGER Put(INPUT num AS INTEGER):
        /*@B*/
        hits = hits + 1. /*@D*/
        RETURN num.
    END METHOD.
    METHOD PUBLIC INT64 Put(INPUT num AS INT64):
        /*@B*/
        RETURN num.
    END METHOD.
    METHOD PUBLIC CHARACTER Put(INPUT text1 AS CHARACTER):
        latest = text1. /*@D*/
        /*@B*/
        RETURN latest.
    END METHOD.
    METHOD PUBLIC DATETIME Put(INPUT moment AS DATETIME):
        /*@B*/
        RETURN moment.
    END METHOD.
    METHOD PUBLIC STATIC INTEGER Hits():
        /*@S*/
        RETURN hits.
    END METHOD.
    METHOD PUBLIC VOID Fill(OUTPUT DATASET dsItem):
        CREATE ttItem. /*@D*/
        /*@B*/
    END METHOD.
    DESTRUCTOR PUBLIC Store():
        /*@B*/
    END DESTRUCTOR.
    /*@M*/
END CLASS.
