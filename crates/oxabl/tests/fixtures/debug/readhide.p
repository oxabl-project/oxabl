DEFINE VARIABLE oD AS ReadDerived NO-UNDO.
oD = NEW ReadDerived().
oD:Show().
MESSAGE "read done" oD:Gets.
