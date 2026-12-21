/* A WHERE with no expression after it is no condition: the search asks for
   the whole table, as with no WHERE at all. */
FOR EACH Customer WHERE NO-LOCK:
END.
FOR EACH Customer NO-LOCK:
END.
FIND FIRST Customer WHERE NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.Name = "x" NO-LOCK:
END.
