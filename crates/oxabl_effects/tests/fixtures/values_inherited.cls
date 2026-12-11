/* A class with a base class may use a member of the base that the file does
   not show. The member wins over a field of the same name (S11), so the model
   names no index when such a word decides the search. A class with no base
   class declares all its names. */
CLASS ValuesInherited INHERITS Base:
    METHOD PUBLIC VOID Run():
        FOR EACH Customer WHERE Customer.CustNum = CustNum NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.CustNum = 1 AND Customer.Name = "x" NO-LOCK:
        END.
    END METHOD.
END CLASS.
