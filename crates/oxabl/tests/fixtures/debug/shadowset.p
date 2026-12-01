DEFINE VARIABLE oSet AS ShadowSet NO-UNDO.
oSet = NEW ShadowSet().
oSet:oSelf = oSet.
oSet:Outer().
MESSAGE "shadowset done".
