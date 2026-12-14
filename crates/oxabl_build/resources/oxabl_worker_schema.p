/* The schema part of the oxabl build worker. It dumps the schema of a
   connected database to a .df file and loads a .df file into a scratch
   database, through prodict/dump_df.p and prodict/load_df.p. Those programs
   need the alias DICTDB, so this is the only part of the worker that creates
   an alias or runs another program. The compile key does not hash this text:
   it holds no compile logic, and the procedures never run during a compile.
   A test lexes it and allows exactly these statements besides the plain calls
   of its own procedures:
     CREATE ALIAS DICTDB FOR DATABASE VALUE(<variable>)
     DELETE ALIAS DICTDB
     RUN prodict/dump_df.p
     RUN prodict/load_df.p
   It reads no protocol line and uses no variable of the driver part, which
   comes after it; the driver part decodes DUMPDF and LOADDF and calls these
   procedures. It uses gcCwd of the compile part and the path helper of the
   view part.

   A dump leaves the alias DICTDB as it found it. A load never reaches a
   database of the project: it runs only when oxabl named this worker a scratch
   worker, and the one connected database is the one that oxabl made: its
   physical name is the path that SCRATCH gave. */

DEFINE STREAM sSchemaErr.

/* The most characters of a load error text that go back to oxabl. */
DEFINE VARIABLE giErrorLimit AS INTEGER NO-UNDO INITIAL 6000.

/* A database path in a form that two spellings of one database share: slashes
   and no .db at the end. */
FUNCTION dbPlain RETURNS CHARACTER (INPUT pcPath AS CHARACTER):
    DEFINE VARIABLE cPath AS CHARACTER NO-UNDO.

    cPath = slashed(pcPath).
    IF cPath = ? THEN RETURN "".
    IF LENGTH(cPath) > 3 AND LOWER(SUBSTRING(cPath, LENGTH(cPath) - 2)) = ".db" THEN
        cPath = SUBSTRING(cPath, 1, LENGTH(cPath) - 3).
    RETURN cPath.
END FUNCTION.

/* Reads the text of an error file, at most giErrorLimit characters. pcText is
   empty when the file is not there. */
PROCEDURE readErrorFile:
    DEFINE INPUT  PARAMETER pcFile AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cLine AS CHARACTER NO-UNDO.

    pcText = "".
    FILE-INFO:FILE-NAME = pcFile.
    IF FILE-INFO:FULL-PATHNAME = ? OR NOT FILE-INFO:FILE-TYPE BEGINS "F" THEN RETURN.
    INPUT STREAM sSchemaErr FROM VALUE(FILE-INFO:FULL-PATHNAME).
    REPEAT ON ENDKEY UNDO, LEAVE ON ERROR UNDO, LEAVE:
        IMPORT STREAM sSchemaErr UNFORMATTED cLine.
        pcText = pcText + (IF pcText = "" THEN "" ELSE CHR(10)) + RIGHT-TRIM(cLine).
        IF LENGTH(pcText) >= giErrorLimit THEN LEAVE.
    END.
    INPUT STREAM sSchemaErr CLOSE.
    IF LENGTH(pcText) > giErrorLimit THEN pcText = SUBSTRING(pcText, 1, giErrorLimit).
END PROCEDURE.

/* Dumps the whole schema of the connected database pcLdb to the file pcFile
   with prodict/dump_df.p. piBytes is the size of the file. pcText is empty
   when it worked, else the reason. The alias DICTDB is as it was before. */
PROCEDURE dumpDf:
    DEFINE INPUT  PARAMETER pcLdb   AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcFile  AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER piBytes AS INT64     NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText  AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cOld    AS CHARACTER NO-UNDO.
    DEFINE VARIABLE lFailed AS LOGICAL   NO-UNDO.

    ASSIGN piBytes = 0 pcText = "".
    IF NOT CONNECTED(pcLdb) THEN DO:
        pcText = "database " + pcLdb + " is not connected".
        RETURN.
    END.
    cOld = LDBNAME("DICTDB") NO-ERROR.
    IF ERROR-STATUS:ERROR THEN cOld = ?.
    CREATE ALIAS DICTDB FOR DATABASE VALUE(pcLdb) NO-ERROR.
    lFailed = ERROR-STATUS:ERROR.
    IF NOT lFailed THEN DO:
        RUN prodict/dump_df.p ("ALL", pcFile, "") NO-ERROR.
        lFailed = ERROR-STATUS:ERROR.
        IF lFailed THEN
            pcText = IF ERROR-STATUS:NUM-MESSAGES > 0 THEN ERROR-STATUS:GET-MESSAGE(1)
                     ELSE "prodict/dump_df.p failed".
    END.
    ELSE pcText = "cannot make the alias DICTDB for " + pcLdb.
    IF cOld = ? THEN DELETE ALIAS DICTDB NO-ERROR.
    ELSE CREATE ALIAS DICTDB FOR DATABASE VALUE(cOld) NO-ERROR.
    IF lFailed THEN RETURN.
    FILE-INFO:FILE-NAME = pcFile.
    IF FILE-INFO:FULL-PATHNAME = ? OR NOT FILE-INFO:FILE-TYPE BEGINS "F" THEN DO:
        pcText = "prodict/dump_df.p wrote no file " + pcFile.
        RETURN.
    END.
    piBytes = FILE-INFO:FILE-SIZE.
END PROCEDURE.

/* Why this worker may not load a .df file, or empty when it may: oxabl did not
   name it a scratch worker, or the connected databases are not exactly the
   one scratch database that pcScratch names. */
PROCEDURE scratchRefusal:
    DEFINE INPUT  PARAMETER pcLdb     AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcScratch AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText    AS CHARACTER NO-UNDO.

    pcText = "".
    IF pcScratch = "" THEN
        pcText = "this worker is not a scratch worker".
    ELSE IF NUM-DBS <> 1 THEN
        pcText = "a scratch worker connects exactly one database".
    ELSE IF LDBNAME(1) <> pcLdb THEN
        pcText = pcLdb + " is not the connected database".
    ELSE IF dbPlain(PDBNAME(1)) <> dbPlain(pcScratch) THEN
        pcText = pcLdb + " is not the scratch database".
END PROCEDURE.

/* Where prodict/load_df.p may write its error file: <ldb>.e in the working
   directory, and <file>.e beside the .df file. Which one it writes is not
   settled, so both are looked at. A file that is there before the load cannot
   be told from one that the load writes, so loadDf refuses to run then, and it
   removes only a file that the load made. */
PROCEDURE errorFiles:
    DEFINE INPUT  PARAMETER pcLdb    AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcFile   AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcHere   AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcBeside AS CHARACTER NO-UNDO.

    DEFINE VARIABLE iDot AS INTEGER NO-UNDO.

    pcHere = slashed(gcCwd) + "/" + pcLdb + ".e".
    iDot = R-INDEX(pcFile, ".").
    pcBeside = (IF iDot > 0 THEN SUBSTRING(pcFile, 1, iDot - 1) ELSE pcFile) + ".e".
END PROCEDURE.

/* Loads the .df file pcFile into the scratch database pcLdb with
   prodict/load_df.p, after scratchRefusal says it may. pcRefused is the reason
   when it may not, or when an error file is there already. pcText is empty
   when the load worked, else the text of the error file that the load wrote,
   or the message of the error. */
PROCEDURE loadDf:
    DEFINE INPUT  PARAMETER pcLdb     AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcFile    AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcScratch AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcRefused AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcText    AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cOld    AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cHere   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cBeside AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSeen   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE lFailed AS LOGICAL   NO-UNDO.

    ASSIGN pcRefused = "" pcText = "".
    RUN scratchRefusal(pcLdb, pcScratch, OUTPUT pcRefused).
    IF pcRefused <> "" THEN RETURN.
    RUN errorFiles(pcLdb, pcFile, OUTPUT cHere, OUTPUT cBeside).
    RUN readErrorFile(cHere, OUTPUT cSeen).
    IF cSeen = "" THEN RUN readErrorFile(cBeside, OUTPUT cSeen).
    IF cSeen <> "" THEN DO:
        pcRefused = "an error file of an earlier load is there; remove " + cHere + " and "
                    + cBeside + " first".
        RETURN.
    END.
    cOld = LDBNAME("DICTDB") NO-ERROR.
    IF ERROR-STATUS:ERROR THEN cOld = ?.
    CREATE ALIAS DICTDB FOR DATABASE VALUE(pcLdb) NO-ERROR.
    lFailed = ERROR-STATUS:ERROR.
    IF NOT lFailed THEN DO:
        RUN prodict/load_df.p (pcFile) NO-ERROR.
        lFailed = ERROR-STATUS:ERROR.
        IF lFailed AND ERROR-STATUS:NUM-MESSAGES > 0 THEN pcText = ERROR-STATUS:GET-MESSAGE(1).
    END.
    ELSE pcText = "cannot make the alias DICTDB for " + pcLdb.
    IF cOld = ? THEN DELETE ALIAS DICTDB NO-ERROR.
    ELSE CREATE ALIAS DICTDB FOR DATABASE VALUE(cOld) NO-ERROR.

    RUN readErrorFile(cHere, OUTPUT cSeen).
    IF cSeen <> "" THEN DO:
        pcText = cSeen.
        OS-DELETE VALUE(cHere).
    END.
    RUN readErrorFile(cBeside, OUTPUT cSeen).
    IF cSeen <> "" THEN DO:
        pcText = pcText + (IF pcText = "" THEN "" ELSE CHR(10)) + cSeen.
        OS-DELETE VALUE(cBeside).
    END.
    IF pcText = "" AND lFailed THEN pcText = "prodict/load_df.p failed".
    IF LENGTH(pcText) > giErrorLimit THEN pcText = SUBSTRING(pcText, 1, giErrorLimit).
END PROCEDURE.
