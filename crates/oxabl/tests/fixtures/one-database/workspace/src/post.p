/* Post an invoice for a customer. */
DEFINE INPUT PARAMETER piCust AS INTEGER NO-UNDO.
DEFINE VARIABLE cName LIKE customer.CustName NO-UNDO.
DEFINE VARIABLE iTotal AS INTEGER.

ON ASSIGN OF customer.Balance DO:
    MESSAGE customer.Balance.
END.

DO TRANSACTION:
    FIND FIRST customer WHERE customer.CustNum = piCust EXCLUSIVE-LOCK NO-ERROR.
    IF AVAILABLE customer THEN
        ASSIGN customer.Balance = customer.Balance + 1
               customer.Region  = "north".
END.

CREATE invoice.
ASSIGN invoice.amount = 10.

FOR EACH invoice EXCLUSIVE-LOCK, FIRST customer OF invoice NO-LOCK:
    FIND FIRST invline WHERE invline.InvNum = invoice.InvNum NO-LOCK.
    invoice.total = invline.amount * invline.qty.
    MESSAGE customer.CustName VIEW-AS ALERT-BOX.
END.

FOR EACH customer NO-LOCK BY customer.Region:
    FIND invoice WHERE invoice.CustNum = customer.CustNum NO-LOCK.
    cName = customer.CustName.
END.

iTotal = NEXT-VALUE(seqinv).
RUN src/report.p (piCust).
