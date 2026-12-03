/* The view part of the oxabl build worker. It compiles one unit to show a
   view of it: a listing, a debug list, an XREF, the preprocessed text, or only
   the messages of the compiler. It makes no r-code and the compile key does not
   hash it: a view is never stored in a cache. It reads no protocol line; the
   driver part calls viewOne. It uses the PROPATHs and the options that the
   compile part holds, and its helpers. */

DEFINE STREAM sView.

/* Path helpers for the parts that follow. oxabl sends only forward slashes.
   The AVM on Windows gives backslashes (FILE-INFO:FULL-PATHNAME, the DLC
   variable), so the paths that go back to oxabl and the paths that are
   compared with one oxabl sent are written with forward slashes first. Another
   system keeps its text: a backslash is a file name character there, and the
   escape character of a literal, so it is written with CHR(92). */
FUNCTION slashed RETURNS CHARACTER (INPUT pcPath AS CHARACTER):
    IF pcPath = ? THEN RETURN ?.
    IF OPSYS = "WIN32" THEN RETURN REPLACE(pcPath, CHR(92), "/").
    RETURN pcPath.
END FUNCTION.

/* Whether a path starts at a root: a slash, and on Windows a drive (C:/ or
   C:\) or a share (\\server\share). A relative name given to FILE-INFO is
   searched on the PROPATH, so the callers write such a name out first. */
FUNCTION isAbsPath RETURNS LOGICAL (INPUT pcPath AS CHARACTER):
    IF pcPath BEGINS "/" THEN RETURN TRUE.
    IF OPSYS <> "WIN32" THEN RETURN FALSE.
    IF LENGTH(pcPath) >= 2 AND SUBSTRING(pcPath, 2, 1) = ":" THEN RETURN TRUE.
    RETURN pcPath BEGINS CHR(92) + CHR(92).
END FUNCTION.

/* The generated procedures written so far, by shape. */
DEFINE TEMP-TABLE ttView NO-UNDO
    FIELD cKey AS CHARACTER
    INDEX ixKey IS UNIQUE PRIMARY cKey.

/* Writes the procedure that holds one shape of the statement. Its phrases are
   keywords, so each shape is its own source. The statement has no phrase that
   makes r-code, so a compile that succeeds leaves no file but the view. */
PROCEDURE writeViewer:
    DEFINE INPUT PARAMETER pcFile AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcKind AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcHead AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcTail AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cStatement AS CHARACTER NO-UNDO.

    cStatement = "COMPILE VALUE(pcName)" + pcHead.
    CASE pcKind:
        WHEN "listing" THEN cStatement = cStatement + " LISTING VALUE(pcOut)".
        WHEN "debug-list" THEN cStatement = cStatement + " DEBUG-LIST VALUE(pcOut)".
        WHEN "xref" THEN cStatement = cStatement + " XREF VALUE(pcOut)".
        WHEN "xref-xml" THEN cStatement = cStatement + " XREF-XML VALUE(pcOut)".
        WHEN "preprocess" THEN cStatement = cStatement + " PREPROCESS VALUE(pcOut)".
        /* A bare COMPILE is not a syntax check. OpenEdge aborts it with error
           468 when the r-code of the source exists, as it does beside a source
           that a build compiled, and it leaves the r-code untouched only when
           no such file exists. LISTING runs the full compiler and writes no
           r-code, so the check gets the real messages in both cases. */
        WHEN "syntax" THEN cStatement = cStatement + " LISTING VALUE(pcOut)".
    END CASE.
    cStatement = cStatement + pcTail + " NO-ERROR.".

    RUN ensureDir(dirOf(pcFile)).
    OUTPUT STREAM sView TO VALUE(pcFile).
    PUT STREAM sView UNFORMATTED "DEFINE INPUT PARAMETER pcName AS CHARACTER NO-UNDO." SKIP.
    PUT STREAM sView UNFORMATTED "DEFINE INPUT PARAMETER pcOut AS CHARACTER NO-UNDO." SKIP.
    PUT STREAM sView UNFORMATTED "DEFINE OUTPUT PARAMETER pcErr AS CHARACTER NO-UNDO." SKIP.
    PUT STREAM sView UNFORMATTED "DEFINE VARIABLE i AS INTEGER NO-UNDO." SKIP.
    PUT STREAM sView UNFORMATTED cStatement SKIP.
    PUT STREAM sView UNFORMATTED "IF ERROR-STATUS:ERROR THEN DO i = 1 TO ERROR-STATUS:NUM-MESSAGES:" SKIP.
    PUT STREAM sView UNFORMATTED "    pcErr = pcErr + (IF pcErr = '' THEN '' ELSE ' ') + ERROR-STATUS:GET-MESSAGE(i)." SKIP.
    PUT STREAM sView UNFORMATTED "END." SKIP.
    OUTPUT STREAM sView CLOSE.
END PROCEDURE.

/* Compiles one unit for a view. pcKind is listing, debug-list, xref, xref-xml,
   preprocess or syntax. The output file is <stage>/out/<kind>/<name>.out; the
   caller of syntax reads none. plKnown is FALSE when the options id is not
   defined.
   plRunFailed is TRUE when the compile procedure itself failed to run, with
   its first message in pcRunText. pcCompErr holds what the procedure collected
   from ERROR-STATUS. The messages of the compiler stay in COMPILER for the
   caller. */
PROCEDURE viewOne:
    DEFINE INPUT  PARAMETER pcName      AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcStage     AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcOpt       AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcKind      AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER plKnown     AS LOGICAL   NO-UNDO.
    DEFINE OUTPUT PARAMETER plRunFailed AS LOGICAL   NO-UNDO.
    DEFINE OUTPUT PARAMETER pcRunText   AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcCompErr   AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cShape AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cGen   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cOut   AS CHARACTER NO-UNDO INITIAL "".

    ASSIGN plKnown = TRUE
           plRunFailed = FALSE
           pcRunText = ""
           pcCompErr = "".
    FIND ttOpt WHERE ttOpt.cId = pcOpt NO-ERROR.
    IF NOT AVAILABLE ttOpt THEN DO:
        plKnown = FALSE.
        RETURN.
    END.
    cShape = pcOpt + "-" + pcKind.
    cGen = pcStage + "/gen/v-" + cShape + ".p".
    FIND ttView WHERE ttView.cKey = cShape NO-ERROR.
    IF NOT AVAILABLE ttView THEN DO:
        RUN writeViewer(cGen, pcKind, ttOpt.cHead, ttOpt.cTail).
        CREATE ttView.
        ttView.cKey = cShape.
    END.
    cOut = pcStage + "/out/" + pcKind + "/" + pcName + ".out".
    RUN ensureDir(dirOf(cOut)).

    RUN VALUE(gcCwd + "/" + cGen)
        (INPUT pcName, INPUT cOut, OUTPUT pcCompErr) NO-ERROR.
    IF ERROR-STATUS:ERROR THEN DO:
        plRunFailed = TRUE.
        pcRunText = IF ERROR-STATUS:NUM-MESSAGES > 0 THEN ERROR-STATUS:GET-MESSAGE(1)
                    ELSE "the compile procedure failed".
    END.
END PROCEDURE.
