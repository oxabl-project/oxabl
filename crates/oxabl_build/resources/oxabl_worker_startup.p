/* The startup part of the oxabl build worker. It runs the project's startup
   program, [build.workers].startup, once, before the worker answers HELLO, so
   the program can set up the session the compiler needs (a CREATE ALIAS, for
   example) and the environment report shows what it set up. The compile key
   does not hash this text: it holds no compile logic. The key holds the
   startup program itself and the files it reads, through the environment
   identity. It reads no protocol line and uses no function of the driver
   part, which comes after it; the driver part calls these procedures.

   The program does not run from the file that the configuration names. A
   source that has a .r beside it runs the .r, so the worker copies the bytes
   it hashed to a file of its own, in the private directory that oxabl names
   in HELLO (under the build state directory, never in the root and never in
   the session's temporary directory), under a name that has no .r beside it,
   and runs that. The copy keeps the extension of the file it came from, so
   the copy of an r-code file is r-code. */

DEFINE STREAM sStart.

/* Finds the program: a path below the working directory first, then the
   PROPATH. pcFound is its full path, or ? when there is no such file. */
PROCEDURE findStartup:
    DEFINE INPUT  PARAMETER pcPath  AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcFound AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cBelow AS CHARACTER NO-UNDO.

    pcFound = ?.
    /* A relative name given to FILE-INFO is searched on the PROPATH, so the
       path below the working directory is written out. */
    cBelow = IF isAbsPath(pcPath) THEN pcPath ELSE slashed(gcCwd) + "/" + pcPath.
    FILE-INFO:FILE-NAME = cBelow.
    IF FILE-INFO:FULL-PATHNAME <> ? AND FILE-INFO:FILE-TYPE BEGINS "F" THEN DO:
        pcFound = slashed(FILE-INFO:FULL-PATHNAME).
        RETURN.
    END.
    pcFound = SEARCH(pcPath).
    IF pcFound <> ? THEN DO:
        FILE-INFO:FILE-NAME = pcFound.
        pcFound = slashed(FILE-INFO:FULL-PATHNAME).
    END.
END PROCEDURE.

/* The extension of the file pcFound, with its dot: the copy keeps it, so the
   AVM reads the copy of an r-code file as r-code. A name that has no short
   alphanumeric extension gets .p. */
PROCEDURE extensionOf:
    DEFINE INPUT  PARAMETER pcFound AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcExt   AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cName  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE iDot   AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iSlash AS INTEGER   NO-UNDO.

    pcExt = ".p".
    iSlash = R-INDEX(pcFound, "/").
    cName = SUBSTRING(pcFound, iSlash + 1).
    iDot = R-INDEX(cName, ".").
    IF iDot = 0 THEN RETURN.
    cName = LOWER(SUBSTRING(cName, iDot + 1)).
    IF LENGTH(cName) >= 1 AND LENGTH(cName) <= 4
       AND TRIM(cName, "0123456789abcdefghijklmnopqrstuvwxyz") = "" THEN
        pcExt = "." + cName.
END PROCEDURE.

/* A name for the private files of this run, in the directory pcDir that
   oxabl made for them: hex digits only, with the extension of pcFound. */
PROCEDURE privateName:
    DEFINE INPUT  PARAMETER pcDir   AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcFound AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcName  AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cGuid AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cChar AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cExt  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cId   AS CHARACTER NO-UNDO INITIAL "".
    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.

    cGuid = LOWER(GUID).
    DO i = 1 TO LENGTH(cGuid):
        cChar = SUBSTRING(cGuid, i, 1).
        IF INDEX("0123456789abcdef", cChar) > 0 THEN cId = cId + cChar.
    END.
    RUN extensionOf(pcFound, OUTPUT cExt).
    pcName = RIGHT-TRIM(pcDir, "/") + "/oxstartup" + cId + cExt.
END PROCEDURE.

/* Copies the program to pcPrivate and hashes the bytes it copied, so the file
   that runs is the file that the digest names, and a change of the source
   after this read changes neither. pcText is empty when it worked. */
PROCEDURE copyStartup:
    DEFINE INPUT  PARAMETER pcFound   AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcPrivate AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcSize    AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcSha     AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText    AS CHARACTER NO-UNDO.

    DEFINE VARIABLE mData   AS MEMPTR  NO-UNDO.
    DEFINE VARIABLE iSize   AS INT64   NO-UNDO.
    DEFINE VARIABLE lFailed AS LOGICAL NO-UNDO.

    ASSIGN pcSize = "-" pcSha = "-" pcText = "".
    COPY-LOB FROM FILE pcFound TO mData NO-ERROR.
    lFailed = ERROR-STATUS:ERROR.
    IF lFailed THEN DO:
        SET-SIZE(mData) = 0.
        pcText = "cannot read the program " + pcFound.
        RETURN.
    END.
    iSize = GET-SIZE(mData).
    pcSize = STRING(iSize).
    IF iSize = 0 THEN DO:
        pcSha = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855".
        OUTPUT TO VALUE(pcPrivate).
        OUTPUT CLOSE.
    END.
    ELSE DO:
        pcSha = LOWER(HEX-ENCODE(MESSAGE-DIGEST("SHA-256", mData))).
        COPY-LOB FROM mData TO FILE pcPrivate NO-ERROR.
        lFailed = ERROR-STATUS:ERROR.
    END.
    SET-SIZE(mData) = 0.
    IF lFailed THEN pcText = "cannot write the private copy " + pcPrivate + " of the program".
END PROCEDURE.

/* The PROPATH of the run: the entries the plan resolves the includes with,
   then the entries of the session PROPATH that lie in the installation. An
   empty list leaves the session PROPATH as it is. */
PROCEDURE useStartupPath:
    DEFINE INPUT PARAMETER pcEntries AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cList  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cDlc   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cEntry AS CHARACTER NO-UNDO.
    DEFINE VARIABLE lFound AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE i      AS INTEGER   NO-UNDO.

    IF pcEntries = "" THEN RETURN.
    cList = pcEntries.
    cDlc = OS-GETENV("DLC").
    IF cDlc <> ? AND cDlc <> "" THEN DO:
        cDlc = RIGHT-TRIM(slashed(cDlc), "/").
        DO i = 1 TO NUM-ENTRIES(PROPATH):
            cEntry = slashed(TRIM(ENTRY(i, PROPATH))).
            IF cEntry = cDlc OR cEntry BEGINS cDlc + "/" THEN
                cList = cList + CHR(9) + cEntry.
        END.
    END.
    RUN definePropath("startup", cList).
    RUN usePropath("startup", OUTPUT lFound).
END PROCEDURE.

/* Puts the session PROPATH back: pcPath is the PROPATH as it was. */
PROCEDURE restoreStartupPath:
    DEFINE INPUT PARAMETER pcPath AS CHARACTER NO-UNDO.

    DEFINE VARIABLE lFound AS LOGICAL NO-UNDO.

    RUN definePropath("session", REPLACE(pcPath, ",", CHR(9))).
    RUN usePropath("session", OUTPUT lFound).
END PROCEDURE.

/* Reads what the program printed. pcText is empty when no line of it is an
   error message: a line that starts with ** or ends with a number in
   parentheses. Otherwise it is the output, cut to 2000 characters. */
PROCEDURE scanOutput:
    DEFINE INPUT  PARAMETER pcLog  AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cLine  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSeen   AS CHARACTER NO-UNDO INITIAL "".
    DEFINE VARIABLE cNum   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE lError AS LOGICAL   NO-UNDO INITIAL FALSE.
    DEFINE VARIABLE iOpen  AS INTEGER   NO-UNDO.

    pcText = "".
    FILE-INFO:FILE-NAME = pcLog.
    IF FILE-INFO:FULL-PATHNAME = ? THEN RETURN.
    INPUT STREAM sStart FROM VALUE(pcLog).
    REPEAT ON ENDKEY UNDO, LEAVE:
        IMPORT STREAM sStart UNFORMATTED cLine.
        cLine = TRIM(cLine).
        IF cLine = "" THEN NEXT.
        IF cLine BEGINS "**" THEN lError = TRUE.
        ELSE IF SUBSTRING(cLine, LENGTH(cLine), 1) = ")" THEN DO:
            iOpen = R-INDEX(cLine, "(").
            cNum = IF iOpen > 0 THEN SUBSTRING(cLine, iOpen + 1, LENGTH(cLine) - iOpen - 1) ELSE "".
            IF cNum <> "" AND TRIM(cNum, "0123456789") = "" THEN lError = TRUE.
        END.
        IF LENGTH(cSeen) < 2000 THEN cSeen = cSeen + (IF cSeen = "" THEN "" ELSE CHR(10)) + cLine.
    END.
    INPUT STREAM sStart CLOSE.
    IF lError THEN pcText = SUBSTRING(cSeen, 1, 2000).
END PROCEDURE.

/* Runs the private copy pcPrivate once, on the PROPATH that pcEntries names,
   with its output in a file of its own, so that its output cannot join the
   protocol on stdout. pcText is empty when the program ended without an
   error, and otherwise holds why it did not: an error that reached the RUN,
   a RETURN ERROR, a STOP, or an error message in its output. An error that a
   block of the program handles also leaves its message in the output, so it
   counts. A QUIT ends the AVM, and oxabl sees the end of the output. */
PROCEDURE runStartup:
    DEFINE INPUT  PARAMETER pcPrivate AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcEntries AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText    AS CHARACTER NO-UNDO.

    DEFINE VARIABLE lDone AS LOGICAL   NO-UNDO INITIAL FALSE.
    DEFINE VARIABLE cText AS CHARACTER NO-UNDO INITIAL "".
    DEFINE VARIABLE cBack AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cOut  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cLog  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cPath AS CHARACTER NO-UNDO.
    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.

    pcText = "".
    cPath = PROPATH.
    cLog = pcPrivate + ".out".
    RUN useStartupPath(pcEntries).
    OUTPUT TO VALUE(cLog).
    startBlock:
    DO ON STOP UNDO startBlock, LEAVE startBlock:
        RUN VALUE(pcPrivate) NO-ERROR.
        IF ERROR-STATUS:ERROR THEN DO:
            cBack = RETURN-VALUE.
            DO i = 1 TO ERROR-STATUS:NUM-MESSAGES:
                cText = cText + (IF cText = "" THEN "" ELSE CHR(10)) + ERROR-STATUS:GET-MESSAGE(i).
            END.
            IF cBack <> ? AND cBack <> "" THEN
                cText = cText + (IF cText = "" THEN "" ELSE CHR(10)) + cBack.
            IF cText = "" THEN cText = "the program ended with an error".
        END.
        lDone = TRUE.
    END.
    OUTPUT CLOSE.
    RUN restoreStartupPath(cPath).
    IF NOT lDone THEN
        cText = cText + (IF cText = "" THEN "" ELSE CHR(10)) + "the program raised the STOP condition".
    RUN scanOutput(cLog, OUTPUT cOut).
    IF cOut <> "" THEN
        cText = cText + (IF cText = "" THEN "" ELSE CHR(10)) + cOut.
    OS-DELETE VALUE(cLog).
    pcText = SUBSTRING(cText, 1, 2000).
END PROCEDURE.
