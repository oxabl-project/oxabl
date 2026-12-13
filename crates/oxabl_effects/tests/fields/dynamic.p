/* A field named at run time is an unknown, never a field use. */
DEFINE VARIABLE h AS HANDLE NO-UNDO.
DEFINE VARIABLE v AS CHARACTER NO-UNDO.
FIND FIRST customer NO-LOCK.
h = BUFFER customer:HANDLE.
v = h::CustName.
v = h:BUFFER-FIELD("Region"):BUFFER-VALUE.
DISPLAY customer.CustName.
