/* A class with no base class declares all its names: a bare word that is a
   field of the table is that field. */
CLASS ValuesPlainClass:
    METHOD PUBLIC VOID Run():
        FOR EACH Customer WHERE Customer.CustNum = CustNum NO-LOCK:
        END.
    END METHOD.
END CLASS.
