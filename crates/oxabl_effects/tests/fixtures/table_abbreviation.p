/* The compiler accepts an abbreviated table name in a field reference. A
   qualifier that names no buffer of the file may be such an abbreviation of
   the phrase's table, so the model names no index. */
DEFINE BUFFER bCust FOR Customer.
FIND FIRST Customer WHERE Customer.SalesRep = "x" AND Custome.Name = "y" NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.SalesRep = "x" AND Customer.Name = "y" NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.CustNum = bCust.CustNum NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.CustNum = sports.Customer.CustNum NO-LOCK NO-ERROR.
FIND FIRST Order WHERE Order.CustNum = Custo.CustNum NO-LOCK NO-ERROR.
