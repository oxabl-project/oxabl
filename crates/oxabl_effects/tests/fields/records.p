/* Whole-record statements: BUFFER-COPY with no list, EXCEPT and USING, and
   with an ASSIGN clause; EXPORT, IMPORT, UPDATE and INSERT of a record;
   RAW-TRANSFER between two buffers. */
DEFINE TEMP-TABLE src LIKE customer.
FIND FIRST customer EXCLUSIVE-LOCK.
BUFFER-COPY src TO customer.
BUFFER-COPY src EXCEPT CustNum TO customer.
BUFFER-COPY src USING Region CustName TO customer.
BUFFER-COPY src USING Region TO customer ASSIGN customer.CustName = "n".
EXPORT customer.
UPDATE customer.
IMPORT customer.
INSERT customer.
RAW-TRANSFER customer TO src.
