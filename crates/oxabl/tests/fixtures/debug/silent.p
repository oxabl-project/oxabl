DEFINE VARIABLE iSilent AS INTEGER NO-UNDO.
/* FAKE-SILENT-DISPLAY:iSilent */
iSilent = 1.
iSilent = iSilent + 1.
MESSAGE "silent done" iSilent.
