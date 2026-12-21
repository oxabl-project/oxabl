/* Join conditions: WHERE comparisons with a field of another buffer, an OR,
   a comparison from the other side, an OF phrase, and conditions that are no
   join. */
DEFINE VARIABLE v AS INTEGER NO-UNDO.
FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum: END.
FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE customer.CustNum < ordhead.CustNum AND ordhead.Status = "a": END.
FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum OR ordhead.OrdNum = 1: END.
FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.
FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = 5 AND ordhead.OrdNum = v: END.
FIND FIRST customer NO-LOCK.
FIND FIRST ordhead WHERE ordhead.CustNum = customer.CustNum NO-LOCK.
