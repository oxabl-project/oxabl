DEFINE VARIABLE oP AS ReadShadow NO-UNDO.
oP = NEW ReadShadow().
oP:Shadow().
MESSAGE "shadow done" oP:Gets.
