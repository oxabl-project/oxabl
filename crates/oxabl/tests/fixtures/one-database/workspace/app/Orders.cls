CLASS app.Orders:

    DEFINE PUBLIC PROPERTY Posted AS INTEGER NO-UNDO GET. SET.

    METHOD PUBLIC VOID Post(INPUT piCust AS INTEGER):
        RUN src/post.p (piCust).
        Posted = Posted + 1.
    END METHOD.

    METHOD PUBLIC VOID PostFirst():
        FIND FIRST customer NO-LOCK NO-ERROR.
        IF AVAILABLE customer THEN
            THIS-OBJECT:Post(customer.CustNum).
    END METHOD.

END CLASS.
