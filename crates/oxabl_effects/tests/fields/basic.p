/* Reads and writes of fields: a full name, an abbreviation, a bare name, a
   temp-table field, and a write by UPDATE. */
DEFINE TEMP-TABLE tt FIELD Note AS CHARACTER.
FIND FIRST customer EXCLUSIVE-LOCK.
ASSIGN customer.CustName = "x".
customer.CustNa = "y".
DISPLAY CustName customer.Region.
UPDATE customer.Balance.
CREATE tt.
tt.Note = "r".
FOR EACH customer NO-LOCK WHERE customer.Region = "a" BY customer.CustName:
  DISPLAY customer.CustNum.
END.
