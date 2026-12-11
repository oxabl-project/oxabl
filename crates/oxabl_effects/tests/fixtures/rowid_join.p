/* A RECID search whose value is a field of a database table follows a stored
   reference; one whose value is a held record, a variable or a temp-table
   field fetches the record again. */
DEFINE VARIABLE r AS ROWID NO-UNDO.
DEFINE TEMP-TABLE tt NO-UNDO FIELD rid AS RECID.
DEFINE BUFFER bCust FOR Customer.
FOR EACH Order NO-LOCK:
    FIND Customer WHERE RECID(Customer) = Order.CustNum NO-LOCK NO-ERROR.
    FIND sports.Customer WHERE RECID(sports.Customer) = Order.CustNum NO-LOCK NO-ERROR.
    FIND Customer WHERE Order.CustNum = RECID(Customer) NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = OrderStatus NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = tt.rid NO-LOCK NO-ERROR.
    FIND Customer WHERE ROWID(Customer) = r NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = RECID(bCust) NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = 5 NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = Customer.CustNum NO-LOCK NO-ERROR.
END.
