/* A bare logical field is a condition on that field: it brackets the index
   that starts with it. NOT of a bare field brackets nothing: OpenEdge 12.8.9
   reads the whole index. */
DEFINE TEMP-TABLE tt NO-UNDO
    FIELD ok AS LOGICAL
    FIELD n AS INTEGER
    INDEX idxn n
    INDEX iok ok.
FOR EACH Shipment WHERE Shipment.Shipped NO-LOCK:
END.
FOR EACH Shipment WHERE Shipment.Shipped AND Shipment.Weight > 3 NO-LOCK:
END.
FOR EACH Shipment WHERE NOT Shipment.Shipped NO-LOCK:
END.
FOR EACH Shipment WHERE NOT (Shipment.Weight = 3) NO-LOCK:
END.
FOR EACH tt WHERE tt.ok NO-LOCK:
END.
