/* USE-INDEX takes an exact index name, else a prefix of one index (checked
   on OpenEdge 12.8.9). */
/* An exact name wins over a longer name that starts with it. */
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX ItemNum NO-LOCK NO-ERROR.
/* A prefix of one index. */
FIND FIRST Customer WHERE Customer.Country = "NL" USE-INDEX Cou NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.Country = "NL" USE-INDEX countryc NO-LOCK NO-ERROR.
FOR EACH Customer USE-INDEX Sal NO-LOCK:
END.
/* A prefix of several indexes: the model does not choose. */
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX ItemN NO-LOCK NO-ERROR.
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Item NO-LOCK NO-ERROR.
/* A prefix of an inactive index is that index. */
FIND FIRST Item WHERE Item.Price = 1 USE-INDEX ItemPr NO-LOCK NO-ERROR.
/* No index starts with the name. */
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Nope NO-LOCK NO-ERROR.
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX NumItem NO-LOCK NO-ERROR.
