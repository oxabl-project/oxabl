/* Qualified names, abbreviations and sequences. */
{inc/defs.i}
DEFINE VARIABLE iNext AS INTEGER NO-UNDO.
DEFINE VARIABLE cRegion AS CHARACTER NO-UNDO.

FIND FIRST customer NO-LOCK NO-ERROR.
FIND FIRST ledger.customer NO-LOCK NO-ERROR.
IF AVAILABLE ledger.customer THEN
    cRegion = ledger.customer.Region.
FIND FIRST other.customer NO-LOCK NO-ERROR.
IF AVAILABLE other.customer THEN
    DISPLAY other.customer.CustName.
FIND FIRST dictdb._file WHERE dictdb._file._file-name = "customer" NO-LOCK NO-ERROR.
IF AVAILABLE dictdb._file THEN
    DISPLAY dictdb._file._file-name.

FOR EACH cust NO-LOCK WHERE cust.Reg = cRegion:
    DISPLAY cust.CustNam cust.Balance.
END.

FIND FIRST inv NO-LOCK NO-ERROR.
DISPLAY inv.amount.
FOR EACH warehouse NO-LOCK:
    DISPLAY warehouse.WhCode inv.total.
END.
FIND FIRST zzz NO-LOCK NO-ERROR.

iNext = NEXT-VALUE(seqcust).
iNext = NEXT-VALUE(seqinv, ledger).
iNext = CURRENT-VALUE(seqcust, other).

cust.Tools:Go().
inv.Tools:Go().
ledger.cust.Tools:Go().
ledger.inv.Tools:Go().

DISPLAY iNext customer.Phone.
