DEFINE TEMP-TABLE src LIKE customer.
FIND FIRST customer WHERE customer.CustNum = 1 EXCLUSIVE-LOCK NO-ERROR.
DISPLAY customer.CustName.
ASSIGN customer.Region = "n".
BUFFER-COPY customer TO src.
BUFFER-COPY src EXCEPT CustNum TO customer.
DISPLAY customer.CustNa.
