/* Members of a class are values too. */
CLASS ValuesClass:
    DEFINE PRIVATE VARIABLE Cust AS INTEGER NO-UNDO.
    DEFINE PUBLIC PROPERTY Sales AS CHARACTER NO-UNDO GET. SET.

    METHOD PUBLIC VOID Run(INPUT Coun AS CHARACTER):
        FOR EACH Customer WHERE Customer.Name = Cust NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.CustNum = Sales NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.SalesRep = Coun NO-LOCK:
        END.
        /* Inherited from a class that this file does not show. */
        FOR EACH Customer WHERE Customer.CustNum = Bal NO-LOCK:
        END.
    END METHOD.
END CLASS.
