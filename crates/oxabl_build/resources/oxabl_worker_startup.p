/* The startup part of the oxabl build worker. It runs the project's startup
   program, [build.workers].startup, once, before the worker answers HELLO, so
   the program can set up the session the compiler needs (a CREATE ALIAS, for
   example) and the environment report shows what it set up. The compile key
   does not hash this text: it holds no compile logic. The key holds the
   startup program itself and the files it reads, through the environment
   identity. It reads no protocol line; the driver part calls these
   procedures. */

/* Finds the program: a path below the working directory first, then the
   PROPATH. pcFound is its full path, or ? when there is no such file. */
PROCEDURE findStartup:
    DEFINE INPUT  PARAMETER pcPath  AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcFound AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cBelow AS CHARACTER NO-UNDO.

    pcFound = ?.
    /* A relative name given to FILE-INFO is searched on the PROPATH, so the
       path below the working directory is written out. */
    cBelow = IF pcPath BEGINS "/" THEN pcPath ELSE gcCwd + "/" + pcPath.
    FILE-INFO:FILE-NAME = cBelow.
    IF FILE-INFO:FULL-PATHNAME <> ? AND FILE-INFO:FILE-TYPE BEGINS "F" THEN DO:
        pcFound = FILE-INFO:FULL-PATHNAME.
        RETURN.
    END.
    pcFound = SEARCH(pcPath).
    IF pcFound <> ? THEN DO:
        FILE-INFO:FILE-NAME = pcFound.
        pcFound = FILE-INFO:FULL-PATHNAME.
    END.
END PROCEDURE.

/* Runs the program once. pcText is empty when it ended without an error, and
   otherwise holds its messages: an error, a RETURN ERROR or a STOP. A QUIT
   ends the AVM, and oxabl sees the end of the output. */
PROCEDURE runStartup:
    DEFINE INPUT  PARAMETER pcFile AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText AS CHARACTER NO-UNDO.

    DEFINE VARIABLE lDone AS LOGICAL   NO-UNDO INITIAL FALSE.
    DEFINE VARIABLE cText AS CHARACTER NO-UNDO INITIAL "".
    DEFINE VARIABLE cBack AS CHARACTER NO-UNDO.
    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.

    pcText = "".
    startBlock:
    DO ON STOP UNDO startBlock, LEAVE startBlock:
        RUN VALUE(pcFile) NO-ERROR.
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
    IF NOT lDone THEN cText = "the program raised the STOP condition".
    pcText = SUBSTRING(cText, 1, 2000).
END PROCEDURE.
