class Locks:
   method public void setTotal(input piOrder as integer, input pdTotal as decimal):
      do transaction:
         find OrderHead exclusive-lock where OrderHead.OrderNum = piOrder no-error.
         if available OrderHead then OrderHead.Total = pdTotal.
      end.
   end method.
end class.
/* The block rows of the listing beside this file are a compiler's, from
   OpenEdge 12.8.9, against a database named d. The header lines are not. */
