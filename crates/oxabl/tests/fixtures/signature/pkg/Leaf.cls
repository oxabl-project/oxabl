CLASS pkg.Leaf INHERITS pkg.Mid IMPLEMENTS pkg.IShape:
    /*@M*/
    {pkg/leaf-members.i}
    DEFINE TEMP-TABLE ttPoint NO-UNDO
        FIELD px AS INTEGER
        FIELD py AS INTEGER.
    DEFINE PUBLIC PROPERTY Sides AS INTEGER NO-UNDO INITIAL 4 GET.
    DEFINE PUBLIC EVENT Drawn SIGNATURE VOID (INPUT what AS CHARACTER).
    CONSTRUCTOR PUBLIC Leaf():
        SUPER().
        /*@B*/
    END CONSTRUCTOR.
    METHOD PUBLIC OVERRIDE INTEGER Corners():
        /*@B*/
        RETURN Sides.
    END METHOD.
    METHOD PUBLIC DECIMAL Area():
        /*@B*/
        RETURN Weight * 2.
    END METHOD.
    METHOD PUBLIC VOID Points(OUTPUT TABLE ttPoint):
        CREATE ttPoint. /*@D*/
        /*@B*/
    END METHOD.
    METHOD PUBLIC VOID Draw():
        THIS-OBJECT:Drawn:Publish("leaf"). /*@D*/
        /*@B*/
    END METHOD.
    /*@M*/
END CLASS.
