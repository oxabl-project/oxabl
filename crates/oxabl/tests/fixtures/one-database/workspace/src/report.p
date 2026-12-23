/* Read the lines and the stock. */
DEFINE INPUT PARAMETER piCust AS INTEGER NO-UNDO.
DEFINE QUERY qLine FOR invline.
DEFINE DATA-SOURCE dsLine FOR invline.
DEFINE TEMP-TABLE ttLine NO-UNDO LIKE invline.
DEFINE VARIABLE hQuery AS HANDLE NO-UNDO.

PROCEDURE show:
    DEFINE PARAMETER BUFFER pbInv FOR invoice.
    DISPLAY pbInv.InvNum.
END PROCEDURE.

IF CAN-FIND(FIRST warehouse) THEN
    MESSAGE "stock".
OPEN QUERY qLine FOR EACH invline NO-LOCK.

CREATE QUERY hQuery.
hQuery:SET-BUFFERS(BUFFER warehouse:HANDLE).
hQuery:QUERY-PREPARE("FOR EACH warehouse").
DELETE OBJECT hQuery.

FIND FIRST customer USE-INDEX Region NO-LOCK NO-ERROR.
FOR EACH stockitem NO-LOCK,
    EACH invline WHERE invline.LineNum = stockitem.ItemNum NO-LOCK,
    EACH warehouse WHERE warehouse.WhCode = stockitem.WhCode NO-LOCK:
    DISPLAY stockitem.ItemNum invline.amount warehouse.WhName.
END.
CREATE stockitem.
