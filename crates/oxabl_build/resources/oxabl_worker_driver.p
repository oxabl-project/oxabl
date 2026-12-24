/* The driver part of the oxabl build worker. It reads OXW1 lines on stdin and
   answers on stdout with PUT UNFORMATTED ... SKIP. It connects no database
   and runs no other program than the compile procedure that the compile part
   writes; the one place that makes an alias or runs prodict is the schema
   part, whose procedures the dump and load requests call. It decides nothing
   about a compile: the compile key does not hash
   this text, so a test lexes it and refuses the statements that can change a
   compile. The compile part comes first in the program and defines gcCwd, the
   PROPATH and options tables and the procedures that the requests call. */

DEFINE VARIABLE gcTab      AS CHARACTER NO-UNDO.
DEFINE VARIABLE gcStartPath AS CHARACTER NO-UNDO.
DEFINE VARIABLE gcLdb      AS CHARACTER NO-UNDO.
DEFINE VARIABLE gcSafe     AS CHARACTER NO-UNDO.
DEFINE VARIABLE giCount    AS INTEGER   NO-UNDO.
DEFINE VARIABLE giEntries  AS INTEGER   NO-UNDO.
DEFINE VARIABLE giTables   AS INTEGER   NO-UNDO.
DEFINE VARIABLE giNames    AS INTEGER   NO-UNDO.
DEFINE VARIABLE giPart     AS INTEGER   NO-UNDO.
DEFINE VARIABLE giParts    AS INTEGER   NO-UNDO.
DEFINE VARIABLE glQuit     AS LOGICAL   NO-UNDO.
DEFINE VARIABLE giMsgs     AS INTEGER   NO-UNDO.
/* The scratch databases that oxabl named this worker for with SCRATCH: the
   logical name and the path of each, joined by tabs, or empty. The schema part
   loads a .df file only while it is set. */
DEFINE VARIABLE gcScratch  AS CHARACTER NO-UNDO INITIAL "".

/* The canonical text of the entry being built: gcBuf collects pieces and is
   moved into glcText before it can outgrow a CHARACTER. */
DEFINE VARIABLE glcText    AS LONGCHAR  NO-UNDO.
DEFINE VARIABLE gcBuf      AS CHARACTER NO-UNDO.
DEFINE VARIABLE giBuf      AS INTEGER   NO-UNDO.
DEFINE VARIABLE giLong     AS INTEGER   NO-UNDO.
DEFINE VARIABLE giInRecord AS INTEGER   NO-UNDO.
DEFINE VARIABLE giRecords  AS INTEGER   NO-UNDO.

/* One buffer and one query for each metaschema table the image reads, and
   the fields of each buffer, looked at once. A CHARACTER array may hold at
   most 32,000 bytes in all, so the fields go in a temp-table. */
DEFINE VARIABLE ghBuf      AS HANDLE    NO-UNDO EXTENT 8.
DEFINE VARIABLE ghQuery    AS HANDLE    NO-UNDO EXTENT 8.
DEFINE TEMP-TABLE ttMeta NO-UNDO
    FIELD iKind  AS INTEGER
    FIELD iPos   AS INTEGER
    FIELD hFld   AS HANDLE
    FIELD cLabel AS CHARACTER
    FIELD cArray AS CHARACTER
    FIELD iType  AS INTEGER
    FIELD iExt   AS INTEGER
    INDEX ixKind IS PRIMARY iKind iPos.
DEFINE VARIABLE gcDbRKey   AS CHARACTER NO-UNDO.
DEFINE VARIABLE gcDbWKey   AS CHARACTER NO-UNDO.

/* The raw digest: records go into gmChunk as they are stored, and the SHA-256
   of a full chunk starts the next one. ttCut holds the record ids of the
   _File rows, which give the bounds of the pieces. */
DEFINE VARIABLE gmChunk    AS MEMPTR    NO-UNDO.
DEFINE VARIABLE giChunk    AS INTEGER   NO-UNDO INITIAL 1048576.
DEFINE VARIABLE giUsed     AS INTEGER   NO-UNDO.
DEFINE VARIABLE grSum      AS RAW       NO-UNDO.
DEFINE VARIABLE giRawRows  AS INTEGER   NO-UNDO.
DEFINE VARIABLE ghRawFld   AS HANDLE    NO-UNDO.
DEFINE TEMP-TABLE ttRaw NO-UNDO
    FIELD rRec AS RAW.
DEFINE TEMP-TABLE ttCut NO-UNDO
    FIELD iRecid AS INT64
    INDEX ixRecid IS UNIQUE PRIMARY iRecid.

DEFINE STREAM sIn.
DEFINE STREAM sFile.
DEFINE STREAM sDir.

/* HASHTREE: the directories still to read, and the files found. */
DEFINE TEMP-TABLE ttDir NO-UNDO
    FIELD iSeq AS INTEGER
    FIELD cRel AS CHARACTER CASE-SENSITIVE
    FIELD iDepth AS INTEGER
    INDEX ixSeq IS UNIQUE PRIMARY iSeq.
DEFINE TEMP-TABLE ttTreeFile NO-UNDO
    FIELD iSeq  AS INTEGER
    FIELD cRel  AS CHARACTER CASE-SENSITIVE
    FIELD iSize AS INT64
    FIELD iMod  AS INT64
    INDEX ixSeq IS UNIQUE PRIMARY iSeq.

DEFINE TEMP-TABLE ttUnit NO-UNDO
    FIELD iSeq  AS INTEGER
    FIELD cName AS CHARACTER
    INDEX ixSeq IS UNIQUE PRIMARY iSeq.

/* Every row of a user table, field and index, by record id. */
DEFINE TEMP-TABLE ttPtr NO-UNDO
    FIELD cKey  AS CHARACTER
    FIELD cDesc AS CHARACTER
    INDEX ixKey IS UNIQUE PRIMARY cKey.

FUNCTION intText RETURNS CHARACTER (INPUT piValue AS INT64):
    RETURN STRING(piValue).
END FUNCTION.

/* A position or number of a MSG line: 0 when the compiler gives none. */
FUNCTION posText RETURNS CHARACTER (INPUT piValue AS INT64):
    IF piValue = ? THEN RETURN "0".
    RETURN STRING(piValue).
END FUNCTION.

FUNCTION wireBytes RETURNS CHARACTER (INPUT pcValue AS CHARACTER) FORWARD.

/* Percent-encodes the bytes of the value in the session code page. A value
   made only of the characters in gcSafe is already its own encoding; that is
   the common case, so it is checked first. TRIM removes leading and trailing
   characters of the set, so it leaves "" exactly when every character is in it. */
FUNCTION toWire RETURNS CHARACTER (INPUT pcValue AS CHARACTER):
    IF pcValue = ? THEN RETURN "".
    IF TRIM(pcValue, gcSafe) = "" THEN RETURN pcValue.
    RETURN wireBytes(pcValue).
END FUNCTION.

FUNCTION wireBytes RETURNS CHARACTER (INPUT pcValue AS CHARACTER):
    DEFINE VARIABLE mp    AS MEMPTR    NO-UNDO.
    DEFINE VARIABLE cOut  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE iLen  AS INTEGER   NO-UNDO.
    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iByte AS INTEGER   NO-UNDO.

    IF pcValue = ? THEN pcValue = "".
    iLen = LENGTH(pcValue, "RAW").
    IF iLen = 0 THEN RETURN "".
    SET-SIZE(mp) = iLen + 1.
    PUT-STRING(mp, 1) = pcValue.
    DO i = 1 TO iLen:
        iByte = GET-BYTE(mp, i).
        IF iByte >= 32 AND iByte <= 126 AND iByte <> 37 THEN
            cOut = cOut + CHR(iByte).
        ELSE
            cOut = cOut + "%"
                 + SUBSTRING("0123456789ABCDEF", INTEGER(TRUNCATE(iByte / 16, 0)) + 1, 1)
                 + SUBSTRING("0123456789ABCDEF", (iByte MODULO 16) + 1, 1).
    END.
    SET-SIZE(mp) = 0.
    RETURN cOut.
END FUNCTION.

/* Reverses toWire. oxabl writes ASCII only, so one character is one byte. */
FUNCTION fromWire RETURNS CHARACTER (INPUT pcValue AS CHARACTER):
    DEFINE VARIABLE mp    AS MEMPTR    NO-UNDO.
    DEFINE VARIABLE cOut  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE iLen  AS INTEGER   NO-UNDO.
    DEFINE VARIABLE i     AS INTEGER   NO-UNDO INITIAL 1.
    DEFINE VARIABLE n     AS INTEGER   NO-UNDO INITIAL 0.
    DEFINE VARIABLE iByte AS INTEGER   NO-UNDO.

    iLen = LENGTH(pcValue, "RAW").
    IF iLen = 0 THEN RETURN "".
    SET-SIZE(mp) = iLen + 1.
    DO WHILE i <= iLen:
        IF SUBSTRING(pcValue, i, 1) = "%" THEN DO:
            iByte = (INDEX("0123456789ABCDEF", UPPER(SUBSTRING(pcValue, i + 1, 1))) - 1) * 16
                  + (INDEX("0123456789ABCDEF", UPPER(SUBSTRING(pcValue, i + 2, 1))) - 1).
            i = i + 3.
        END.
        ELSE DO:
            iByte = ASC(SUBSTRING(pcValue, i, 1)).
            i = i + 1.
        END.
        n = n + 1.
        PUT-BYTE(mp, n) = iByte.
    END.
    PUT-BYTE(mp, n + 1) = 0.
    cOut = GET-STRING(mp, 1).
    SET-SIZE(mp) = 0.
    RETURN cOut.
END FUNCTION.

/* The fields of a protocol line from piFrom on, decoded and joined by tabs. */
FUNCTION wireTail RETURNS CHARACTER (INPUT pcLine AS CHARACTER, INPUT piFrom AS INTEGER):
    DEFINE VARIABLE cList AS CHARACTER NO-UNDO INITIAL "".
    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.

    DO i = piFrom TO NUM-ENTRIES(pcLine, gcTab):
        cList = cList + (IF i > piFrom THEN gcTab ELSE "") + fromWire(ENTRY(i, pcLine, gcTab)).
    END.
    RETURN cList.
END FUNCTION.

FUNCTION ptrDesc RETURNS CHARACTER (INPUT pcKey AS CHARACTER):
    FIND FIRST ttPtr WHERE ttPtr.cKey = pcKey NO-ERROR.
    IF AVAILABLE ttPtr THEN RETURN ttPtr.cDesc.
    RETURN ?.
END FUNCTION.

/* The value of one buffer field as text: ? is unknown, RAW is hex, a RECID
   or ROWID is the row it points at when that row is in the image. */
FUNCTION fieldText RETURNS CHARACTER (INPUT phFld AS HANDLE, INPUT piIndex AS INTEGER):
    DEFINE VARIABLE cType AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cDesc AS CHARACTER NO-UNDO INITIAL ?.
    DEFINE VARIABLE rRaw  AS RAW       NO-UNDO.

    cType = phFld:DATA-TYPE.
    IF piIndex = 0 THEN DO:
        IF phFld:BUFFER-VALUE = ? THEN RETURN "?".
        IF cType = "RAW" THEN DO:
            rRaw = phFld:BUFFER-VALUE.
            cText = HEX-ENCODE(rRaw).
            RETURN cText.
        END.
        cText = STRING(phFld:BUFFER-VALUE).
    END.
    ELSE DO:
        IF phFld:BUFFER-VALUE(piIndex) = ? THEN RETURN "?".
        IF cType = "RAW" THEN DO:
            rRaw = phFld:BUFFER-VALUE(piIndex).
            cText = HEX-ENCODE(rRaw).
            RETURN cText.
        END.
        cText = STRING(phFld:BUFFER-VALUE(piIndex)).
    END.
    IF cType = "RECID" THEN cDesc = ptrDesc("r" + cText).
    ELSE IF cType = "ROWID" THEN cDesc = ptrDesc("w" + cText).
    IF cDesc <> ? THEN RETURN cDesc.
    RETURN cText.
END FUNCTION.

/* The text of the named field of the current record of a buffer. */
FUNCTION bv RETURNS CHARACTER (INPUT phBuf AS HANDLE, INPUT pcName AS CHARACTER):
    RETURN fieldText(phBuf:BUFFER-FIELD(pcName), 0).
END FUNCTION.

/* The key of the row that a RECID field points at. */
FUNCTION rowKey RETURNS CHARACTER (INPUT phBuf AS HANDLE, INPUT pcName AS CHARACTER):
    RETURN "r" + STRING(phBuf:BUFFER-FIELD(pcName):BUFFER-VALUE).
END FUNCTION.

/* Fields that differ between two databases loaded from one .df (time stamps,
   storage areas), or that hold large objects, stay out of the image. */
FUNCTION skipField RETURNS LOGICAL (INPUT phFld AS HANDLE):
    DEFINE VARIABLE cName AS CHARACTER NO-UNDO.

    cName = LOWER(phFld:NAME).
    IF phFld:DATA-TYPE = "BLOB" OR phFld:DATA-TYPE = "CLOB" THEN RETURN TRUE.
    IF cName = "_last-change" OR cName = "_last-modified" OR cName = "_mod-sequence"
       OR cName = "_ianum" THEN RETURN TRUE.
    IF INDEX(cName, "area") > 0 THEN RETURN TRUE.
    RETURN FALSE.
END FUNCTION.

/* A line with an unknown value (it ends in ?) is never sent: the worker
   answers with an ERROR and quits. */
PROCEDURE sendLine:
    DEFINE INPUT PARAMETER pcLine AS CHARACTER NO-UNDO.

    IF pcLine = ? THEN DO:
        RUN failWith("unknown value in a protocol line").
        RETURN.
    END.
    PUT UNFORMATTED "OXW1" + gcTab + pcLine SKIP.
END PROCEDURE.

PROCEDURE failWith:
    DEFINE INPUT PARAMETER pcText AS CHARACTER NO-UNDO.

    RUN sendLine("ERROR" + gcTab + toWire(pcText)).
    glQuit = TRUE.
END PROCEDURE.

PROCEDURE putEnv:
    DEFINE INPUT PARAMETER pcName  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcValue AS CHARACTER NO-UNDO.

    giCount = giCount + 1.
    RUN sendLine("ENV" + gcTab + toWire(pcName) + gcTab + toWire(pcValue)).
END PROCEDURE.

/* A failure of the startup program: the code page the text is in (the
   handshake has not read the environment yet), then the text. */
PROCEDURE startupFailed:
    DEFINE INPUT PARAMETER pcText AS CHARACTER NO-UNDO.

    RUN sendLine("STARTUP" + gcTab + "failed" + gcTab + toWire(SESSION:CPINTERNAL)
                 + gcTab + toWire(pcText)).
    glQuit = TRUE.
END PROCEDURE.

/* Runs the startup program before the environment is reported, so its
   aliases show in the DB lines. It copies the program, hashes the copy and
   reports STARTUP begin with its size and SHA-256 before it runs the copy,
   or STARTUP failed with the messages, and quits. pcDir is the private
   directory for the copy, and pcEntries holds the PROPATH of the run,
   separated by tabs. */
PROCEDURE startup:
    DEFINE INPUT  PARAMETER pcPath    AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcDir     AS CHARACTER NO-UNDO.
    DEFINE INPUT  PARAMETER pcEntries AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER plOk      AS LOGICAL   NO-UNDO.

    DEFINE VARIABLE cFound   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cPrivate AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSize    AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSha     AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cText    AS CHARACTER NO-UNDO.

    plOk = FALSE.
    IF pcDir = "" THEN DO:
        RUN startupFailed("HELLO names no private directory for the program").
        RETURN.
    END.
    RUN findStartup(pcPath, OUTPUT cFound).
    IF cFound = ? THEN DO:
        RUN startupFailed("the program is not below " + gcCwd + " and not on the PROPATH").
        RETURN.
    END.
    RUN privateName(pcDir, cFound, OUTPUT cPrivate).
    RUN copyStartup(cFound, cPrivate, OUTPUT cSize, OUTPUT cSha, OUTPUT cText).
    IF cText = "" THEN DO:
        RUN sendLine("STARTUP" + gcTab + "begin" + gcTab + cSize + gcTab + cSha).
        RUN runStartup(cPrivate, pcEntries, OUTPUT cText).
    END.
    OS-DELETE VALUE(cPrivate).
    IF cText <> "" THEN DO:
        RUN startupFailed(cText).
        RETURN.
    END.
    plOk = TRUE.
END PROCEDURE.

/* The format of the compiler's own binary, from its header: OPSYS is UNIX on
   every Unix. Empty for anything but a 64-bit x86-64 ELF file. */
PROCEDURE binaryFormat:
    DEFINE INPUT  PARAMETER pcDlc    AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcFormat AS CHARACTER NO-UNDO.

    DEFINE VARIABLE mHead AS MEMPTR NO-UNDO.

    pcFormat = "".
    FILE-INFO:FILE-NAME = pcDlc + "/bin/_progres".
    IF pcDlc = "" OR FILE-INFO:FULL-PATHNAME = ? THEN RETURN.
    COPY-LOB FROM FILE FILE-INFO:FULL-PATHNAME FOR 20 TO mHead NO-CONVERT NO-ERROR.
    IF NOT ERROR-STATUS:ERROR AND GET-SIZE(mHead) = 20 THEN
        IF GET-BYTE(mHead, 1) = 127 AND GET-BYTE(mHead, 2) = 69
           AND GET-BYTE(mHead, 3) = 76 AND GET-BYTE(mHead, 4) = 70
           AND GET-BYTE(mHead, 5) = 2 AND GET-BYTE(mHead, 6) = 1
           AND GET-BYTE(mHead, 19) = 62 AND GET-BYTE(mHead, 20) = 0
        THEN pcFormat = "elf64-x86-64".
    SET-SIZE(mHead) = 0.
END PROCEDURE.

PROCEDURE hello:
    DEFINE INPUT PARAMETER pcToken   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcStartup AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcDir     AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcEntries AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cDlc     AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cVersion AS CHARACTER NO-UNDO INITIAL "".
    DEFINE VARIABLE cReal    AS CHARACTER NO-UNDO INITIAL "".
    DEFINE VARIABLE cFormat  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cAliases AS CHARACTER NO-UNDO.
    DEFINE VARIABLE i        AS INTEGER   NO-UNDO.
    DEFINE VARIABLE j        AS INTEGER   NO-UNDO.
    DEFINE VARIABLE lOk      AS LOGICAL   NO-UNDO.

    giCount = 0.
    IF pcStartup <> "" THEN DO:
        RUN startup(pcStartup, pcDir, pcEntries, OUTPUT lOk).
        IF NOT lOk THEN RETURN.
    END.
    RUN sendLine("HELLO" + gcTab + "2" + gcTab + toWire(pcToken)).

    cDlc = OS-GETENV("DLC").
    IF cDlc = ? THEN cDlc = "".
    cDlc = slashed(cDlc).
    IF isAbsPath(cDlc) THEN DO:
        FILE-INFO:FILE-NAME = cDlc.
        IF FILE-INFO:FULL-PATHNAME <> ? THEN cReal = slashed(FILE-INFO:FULL-PATHNAME).
    END.
    FILE-INFO:FILE-NAME = cDlc + "/version".
    IF cDlc <> "" AND FILE-INFO:FULL-PATHNAME <> ? THEN DO:
        INPUT STREAM sFile FROM VALUE(FILE-INFO:FULL-PATHNAME).
        IMPORT STREAM sFile UNFORMATTED cVersion.
        INPUT STREAM sFile CLOSE.
        cVersion = RIGHT-TRIM(cVersion).
    END.

    RUN putEnv("program", "1").
    RUN putEnv("dlc", cDlc).
    RUN putEnv("dlc_version", cVersion).
    RUN putEnv("dlc_real", cReal).
    RUN putEnv("proversion", PROVERSION).
    RUN putEnv("opsys", OPSYS).
    RUN putEnv("window_system", SESSION:WINDOW-SYSTEM).
    RUN putEnv("batch_mode", STRING(SESSION:BATCH-MODE, "yes/no")).
    RUN putEnv("process_architecture", intText(PROCESS-ARCHITECTURE)).
    RUN binaryFormat(cDlc, OUTPUT cFormat).
    RUN putEnv("binary_format", cFormat).
    RUN putEnv("cpinternal", SESSION:CPINTERNAL).
    RUN putEnv("cpstream", SESSION:CPSTREAM).
    RUN putEnv("cpcoll", SESSION:CPCOLL).
    RUN putEnv("cpcase", SESSION:CPCASE).
    RUN putEnv("date_format", SESSION:DATE-FORMAT).
    RUN putEnv("year_offset", intText(SESSION:YEAR-OFFSET)).
    RUN putEnv("numeric_decimal_point", SESSION:NUMERIC-DECIMAL-POINT).
    RUN putEnv("numeric_separator", SESSION:NUMERIC-SEPARATOR).
    RUN putEnv("startup_parameters", SESSION:STARTUP-PARAMETERS).
    RUN putEnv("propath", gcStartPath).
    RUN putEnv("cwd", slashed(gcCwd)).

    DO i = 1 TO NUM-DBS:
        cAliases = "".
        DO j = 1 TO NUM-ALIASES:
            IF LDBNAME(ALIAS(j)) = LDBNAME(i) THEN
                cAliases = cAliases + (IF cAliases = "" THEN "" ELSE ",") + ALIAS(j).
        END.
        giCount = giCount + 1.
        RUN sendLine("DB" + gcTab + intText(i) + gcTab + toWire(LDBNAME(i)) + gcTab
                 + toWire(DBTYPE(i)) + gcTab + toWire(cAliases)).
    END.
    RUN sendLine("ENV-END" + gcTab + intText(giCount)).
END PROCEDURE.

/* Appends a CHARACTER to a LONGCHAR that holds piLength characters. The +
   operator would cap the result at 32,000 characters. */
PROCEDURE appendLong:
    DEFINE INPUT-OUTPUT PARAMETER pcTarget AS LONGCHAR  NO-UNDO.
    DEFINE INPUT-OUTPUT PARAMETER piLength AS INTEGER   NO-UNDO.
    DEFINE INPUT        PARAMETER pcText   AS CHARACTER NO-UNDO.

    DEFINE VARIABLE lcPiece AS LONGCHAR NO-UNDO.

    IF pcText = "" THEN RETURN.
    lcPiece = pcText.
    COPY-LOB FROM lcPiece TO pcTarget OVERLAY AT piLength + 1.
    piLength = piLength + LENGTH(pcText, "CHARACTER").
END PROCEDURE.

/* Adds text to the entry. */
PROCEDURE appendText:
    DEFINE INPUT PARAMETER pcText AS CHARACTER NO-UNDO.

    DEFINE VARIABLE iLen AS INTEGER NO-UNDO.

    iLen = LENGTH(pcText, "RAW").
    IF giBuf + iLen > 30000 THEN DO:
        RUN appendLong(INPUT-OUTPUT glcText, INPUT-OUTPUT giLong, gcBuf).
        gcBuf = "".
        giBuf = 0.
    END.
    gcBuf = gcBuf + pcText.
    giBuf = giBuf + iLen.
END PROCEDURE.

/* Adds one field of the current record: percent-encoded, after a TAB unless
   it is the first. A long value goes in slices of 2,000 characters, because
   its encoding can outgrow a CHARACTER. */
PROCEDURE putField:
    DEFINE INPUT PARAMETER pcValue AS CHARACTER NO-UNDO.

    DEFINE VARIABLE iLen AS INTEGER NO-UNDO.
    DEFINE VARIABLE iPos AS INTEGER NO-UNDO INITIAL 1.

    IF giInRecord > 0 THEN RUN appendText(gcTab).
    giInRecord = giInRecord + 1.
    iLen = LENGTH(pcValue, "CHARACTER").
    IF iLen <= 2000 THEN DO:
        RUN appendText(toWire(pcValue)).
        RETURN.
    END.
    DO WHILE iPos <= iLen:
        RUN appendText(toWire(SUBSTRING(pcValue, iPos, 2000, "CHARACTER"))).
        iPos = iPos + 2000.
    END.
END PROCEDURE.

/* The text of one value of a field, appended to the entry. piIndex is 0 for a
   field with no extent. piType is giFldType. A value is ? when unknown, RAW is
   hex, and a RECID or ROWID is the row it points at when that row is known.
   A few metaschema CHARACTER fields hold more than 32,000 characters, which a
   CHARACTER variable cannot take, so those are read as a LONGCHAR and a long
   one goes in slices. */
PROCEDURE putElement:
    DEFINE INPUT PARAMETER phFld   AS HANDLE  NO-UNDO.
    DEFINE INPUT PARAMETER piIndex AS INTEGER NO-UNDO.
    DEFINE INPUT PARAMETER piType  AS INTEGER NO-UNDO.

    DEFINE VARIABLE lcValue AS LONGCHAR  NO-UNDO.
    DEFINE VARIABLE rRaw    AS RAW       NO-UNDO.
    DEFINE VARIABLE cText   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cDesc   AS CHARACTER NO-UNDO INITIAL ?.
    DEFINE VARIABLE iLen    AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iPos    AS INTEGER   NO-UNDO INITIAL 1.

    CASE piType:
        WHEN 1 THEN DO:
            IF piIndex = 0 THEN lcValue = phFld:BUFFER-VALUE.
            ELSE lcValue = phFld:BUFFER-VALUE(piIndex).
            IF lcValue = ? THEN DO:
                RUN appendText("?").
                RETURN.
            END.
            iLen = LENGTH(lcValue, "CHARACTER").
            IF iLen <= 2000 THEN DO:
                cText = lcValue.
                RUN appendText(toWire(cText)).
                RETURN.
            END.
            DO WHILE iPos <= iLen:
                cText = SUBSTRING(lcValue, iPos, 2000, "CHARACTER").
                RUN appendText(toWire(cText)).
                iPos = iPos + 2000.
            END.
        END.
        WHEN 2 THEN DO:
            IF piIndex = 0 THEN DO:
                IF phFld:BUFFER-VALUE = ? THEN cText = "?".
                ELSE DO:
                    rRaw = phFld:BUFFER-VALUE.
                    cText = HEX-ENCODE(rRaw).
                END.
            END.
            ELSE DO:
                IF phFld:BUFFER-VALUE(piIndex) = ? THEN cText = "?".
                ELSE DO:
                    rRaw = phFld:BUFFER-VALUE(piIndex).
                    cText = HEX-ENCODE(rRaw).
                END.
            END.
            RUN appendText(cText).
        END.
        OTHERWISE DO:
            IF piIndex = 0 THEN cText = STRING(phFld:BUFFER-VALUE).
            ELSE cText = STRING(phFld:BUFFER-VALUE(piIndex)).
            IF cText = ? THEN DO:
                RUN appendText("?").
                RETURN.
            END.
            IF piType = 3 THEN cDesc = ptrDesc("r" + cText).
            ELSE IF piType = 4 THEN cDesc = ptrDesc("w" + cText).
            IF cDesc <> ? THEN cText = cDesc.
            RUN appendText(toWire(cText)).
        END.
    END CASE.
END PROCEDURE.

/* One record: its type, its name fields (joined with CHR(1)), then one pair
   for each field of the buffer of kind piKind that the image keeps. Kind 0
   has no pairs. A pair is name=value; an array field is one pair,
   name[]=value1%00value2..., with %00 between the encoded values. Each field
   is encoded once, and %00 cannot occur in an encoded value.

   This is the hot loop: a large schema has millions of values. A value that
   is short and already safe goes straight into cRec, which is handed to the
   entry in one piece. Any other value (long, RAW, RECID, ROWID, or needing
   percent-encoding) goes through putElement, after cRec is handed over. */
PROCEDURE putRecord:
    DEFINE INPUT PARAMETER pcType  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcNames AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER piKind  AS INTEGER   NO-UNDO.

    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.
    DEFINE VARIABLE k     AS INTEGER   NO-UNDO.
    DEFINE VARIABLE cRec  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
    DEFINE VARIABLE hFld  AS HANDLE    NO-UNDO.
    DEFINE VARIABLE lErr  AS LOGICAL   NO-UNDO.

    giInRecord = 0.
    RUN putField(pcType).
    IF pcNames <> "" THEN
        DO i = 1 TO NUM-ENTRIES(pcNames, CHR(1)):
            RUN putField(ENTRY(i, pcNames, CHR(1))).
        END.
    IF piKind > 0 THEN
        FOR EACH ttMeta WHERE ttMeta.iKind = piKind:
            hFld = ttMeta.hFld.
            IF LENGTH(cRec, "RAW") > 20000 THEN DO:
                RUN appendText(cRec).
                cRec = "".
            END.
            IF ttMeta.iExt = 0 THEN DO:
                IF ttMeta.iType > 1 THEN DO:
                    RUN appendText(cRec + ttMeta.cLabel).
                    cRec = "".
                    RUN putElement(hFld, 0, ttMeta.iType).
                    NEXT.
                END.
                cText = ?.
                lErr = FALSE.
                IF ttMeta.iType = 1 THEN DO:
                    cText = hFld:BUFFER-VALUE NO-ERROR.
                    lErr = ERROR-STATUS:ERROR.
                END.
                ELSE cText = STRING(hFld:BUFFER-VALUE).
                IF lErr OR (cText <> ? AND (LENGTH(cText, "CHARACTER") > 2000
                                          OR TRIM(cText, gcSafe) <> "")) THEN DO:
                    RUN appendText(cRec + ttMeta.cLabel).
                    cRec = "".
                    RUN putElement(hFld, 0, ttMeta.iType).
                    NEXT.
                END.
                cRec = cRec + ttMeta.cLabel + (IF cText = ? THEN "?" ELSE cText).
            END.
            ELSE DO:
                RUN appendText(cRec + ttMeta.cArray).
                cRec = "".
                DO k = 1 TO ttMeta.iExt:
                    IF k > 1 THEN cRec = cRec + "%00".
                    IF ttMeta.iType > 1 THEN DO:
                        RUN appendText(cRec).
                        cRec = "".
                        RUN putElement(hFld, k, ttMeta.iType).
                        NEXT.
                    END.
                    cText = ?.
                    lErr = FALSE.
                    IF ttMeta.iType = 1 THEN DO:
                        cText = hFld:BUFFER-VALUE(k) NO-ERROR.
                        lErr = ERROR-STATUS:ERROR.
                    END.
                    ELSE cText = STRING(hFld:BUFFER-VALUE(k)).
                    IF lErr OR (cText <> ? AND (LENGTH(cText, "CHARACTER") > 2000
                                              OR TRIM(cText, gcSafe) <> "")) THEN DO:
                        RUN appendText(cRec).
                        cRec = "".
                        RUN putElement(hFld, k, ttMeta.iType).
                        NEXT.
                    END.
                    cRec = cRec + (IF cText = ? THEN "?" ELSE cText).
                    IF LENGTH(cRec, "RAW") > 20000 THEN DO:
                        RUN appendText(cRec).
                        cRec = "".
                    END.
                END.
            END.
        END.
    RUN appendText(cRec + CHR(10)).
    giRecords = giRecords + 1.
END PROCEDURE.

/* Ends the entry: SHA-256 of its text, then one SENT line. */
PROCEDURE finishEntry:
    DEFINE INPUT PARAMETER pcKind AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcName AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cSha AS CHARACTER NO-UNDO.

    RUN appendLong(INPUT-OUTPUT glcText, INPUT-OUTPUT giLong, gcBuf).
    cSha = LOWER(HEX-ENCODE(MESSAGE-DIGEST("SHA-256", glcText))).
    RUN sendLine("SENT" + gcTab + toWire(gcLdb) + gcTab + pcKind + gcTab + toWire(pcName)
                 + gcTab + intText(giRecords) + gcTab + cSha + gcTab + intText(giNames)).
    giEntries = giEntries + 1.
    giNames = 0.
    glcText = "".
    giLong = 0.
    gcBuf = "".
    giBuf = 0.
    giRecords = 0.
END PROCEDURE.

/* Records the current row of a buffer under its RECID and its ROWID. */
PROCEDURE addPtr:
    DEFINE INPUT PARAMETER phBuf  AS HANDLE    NO-UNDO.
    DEFINE INPUT PARAMETER pcDesc AS CHARACTER NO-UNDO.

    CREATE ttPtr.
    ASSIGN ttPtr.cKey = "r" + STRING(phBuf:RECID) ttPtr.cDesc = pcDesc.
    CREATE ttPtr.
    ASSIGN ttPtr.cKey = "w" + STRING(phBuf:ROWID) ttPtr.cDesc = pcDesc.
END PROCEDURE.

/* Forgets the rows of the previous entry; the database row stays known. */
PROCEDURE resetPointers:
    EMPTY TEMP-TABLE ttPtr.
    CREATE ttPtr.
    ASSIGN ttPtr.cKey = gcDbRKey ttPtr.cDesc = "db".
    CREATE ttPtr.
    ASSIGN ttPtr.cKey = gcDbWKey ttPtr.cDesc = "db".
END PROCEDURE.

/* Looks once at every field of the buffer of kind piKind and keeps the fields
   that the image keeps: handle, encoded labels, type (0 other, 1 CHARACTER,
   2 RAW, 3 RECID, 4 ROWID) and extent. */
PROCEDURE prepareKind:
    DEFINE INPUT PARAMETER piKind AS INTEGER NO-UNDO.

    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.
    DEFINE VARIABLE hFld  AS HANDLE    NO-UNDO.
    DEFINE VARIABLE cName AS CHARACTER NO-UNDO.

    DO i = 1 TO ghBuf[piKind]:NUM-FIELDS:
        hFld = ghBuf[piKind]:BUFFER-FIELD(i).
        IF skipField(hFld) THEN NEXT.
        cName = LOWER(hFld:NAME).
        CREATE ttMeta.
        ASSIGN ttMeta.iKind = piKind
               ttMeta.iPos = i
               ttMeta.hFld = hFld
               ttMeta.cLabel = gcTab + toWire(cName + "=")
               ttMeta.cArray = gcTab + toWire(cName + "[]=")
               ttMeta.iType = LOOKUP(hFld:DATA-TYPE, "CHARACTER,RAW,RECID,ROWID")
               ttMeta.iExt = hFld:EXTENT.
    END.
END PROCEDURE.

/* A buffer and a query for each metaschema table of the image, kinds 1 to 8:
   table, field, index, index field, table trigger, field trigger, sequence, db. */
PROCEDURE openKinds:
    DEFINE VARIABLE i      AS INTEGER   NO-UNDO.
    DEFINE VARIABLE cTable AS CHARACTER NO-UNDO.

    EMPTY TEMP-TABLE ttMeta.
    DO i = 1 TO 8:
        cTable = ENTRY(i, "_File,_Field,_Index,_Index-Field,_File-Trig,_Field-Trig,_Sequence,_Db").
        CREATE BUFFER ghBuf[i] FOR TABLE gcLdb + "." + cTable BUFFER-NAME "bK" + STRING(i).
        CREATE QUERY ghQuery[i].
        ghQuery[i]:SET-BUFFERS(ghBuf[i]).
        RUN prepareKind(i).
    END.
END PROCEDURE.

PROCEDURE closeKinds:
    DEFINE VARIABLE i AS INTEGER NO-UNDO.

    DO i = 1 TO 8:
        IF VALID-HANDLE(ghQuery[i]) THEN DELETE OBJECT ghQuery[i].
        IF VALID-HANDLE(ghBuf[i]) THEN DELETE OBJECT ghBuf[i].
    END.
END PROCEDURE.

/* Runs the handler of that name. The handlers are the internal procedures
   that scanKind may call. */
PROCEDURE runHandler:
    DEFINE INPUT PARAMETER pcHandler AS CHARACTER NO-UNDO.

    CASE pcHandler:
        WHEN "ptrField" THEN RUN ptrField.
        WHEN "ptrIndex" THEN RUN ptrIndex.
        WHEN "textField" THEN RUN textField.
        WHEN "textIndex" THEN RUN textIndex.
        WHEN "textIndexField" THEN RUN textIndexField.
        WHEN "textTableTrigger" THEN RUN textTableTrigger.
        WHEN "textFieldTrigger" THEN RUN textFieldTrigger.
        WHEN "imageDb" THEN RUN imageDb.
        WHEN "imageTable" THEN RUN imageTable.
        WHEN "imageSystemTable" THEN RUN imageSystemTable.
        WHEN "imageSequence" THEN RUN imageSequence.
        OTHERWISE RUN failWith("unknown handler " + pcHandler).
    END CASE.
END PROCEDURE.

/* Runs the internal procedure pcHandler once for each row of the table of
   kind piKind that matches pcWhere, in the order of pcBy. The handler finds
   the row in ghBuf[piKind]. */
PROCEDURE scanKind:
    DEFINE INPUT PARAMETER piKind    AS INTEGER   NO-UNDO.
    DEFINE INPUT PARAMETER pcWhere   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcBy      AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcHandler AS CHARACTER NO-UNDO.

    ghQuery[piKind]:QUERY-PREPARE("FOR EACH bK" + STRING(piKind) + " " + pcWhere
                                  + " NO-LOCK " + pcBy).
    ghQuery[piKind]:QUERY-OPEN().
    REPEAT:
        ghQuery[piKind]:GET-NEXT(NO-LOCK).
        IF ghQuery[piKind]:QUERY-OFF-END THEN LEAVE.
        RUN runHandler(pcHandler) NO-ERROR.
        IF ERROR-STATUS:ERROR THEN DO:
            RUN failWith(pcHandler + ": "
                         + (IF ERROR-STATUS:NUM-MESSAGES > 0 THEN ERROR-STATUS:GET-MESSAGE(1) ELSE "error")).
            LEAVE.
        END.
        IF glQuit THEN LEAVE.
    END.
    ghQuery[piKind]:QUERY-CLOSE().
END PROCEDURE.

PROCEDURE ptrField:
    RUN addPtr(ghBuf[2], "field/" + bv(ghBuf[1], "_File-Name") + "/" + bv(ghBuf[2], "_Field-Name")).
END PROCEDURE.

PROCEDURE ptrIndex:
    RUN addPtr(ghBuf[3], "index/" + bv(ghBuf[1], "_File-Name") + "/" + bv(ghBuf[3], "_Index-Name")).
END PROCEDURE.

/* One name or one ABL text of the table being imaged, which the compile key
   needs as text: its hash says only that it changed. A long text goes in
   pieces, and pcMore is 1 while the next line goes on with it. */
PROCEDURE sendName:
    DEFINE INPUT PARAMETER pcKind AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER phBuf  AS HANDLE    NO-UNDO.
    DEFINE INPUT PARAMETER pcName AS CHARACTER NO-UNDO.

    DEFINE VARIABLE lcValue AS LONGCHAR  NO-UNDO.
    DEFINE VARIABLE cText   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE iLen    AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iPos    AS INTEGER   NO-UNDO INITIAL 1.

    lcValue = phBuf:BUFFER-FIELD(pcName):BUFFER-VALUE.
    IF lcValue = ? THEN RETURN.
    iLen = LENGTH(lcValue, "CHARACTER").
    DO WHILE iPos <= iLen:
        cText = SUBSTRING(lcValue, iPos, 2000, "CHARACTER").
        iPos = iPos + 2000.
        RUN sendLine("NAME" + gcTab + toWire(gcLdb) + gcTab + toWire(bv(ghBuf[1], "_File-Name"))
                     + gcTab + pcKind + gcTab + (IF iPos <= iLen THEN "1" ELSE "0")
                     + gcTab + toWire(cText)).
        giNames = giNames + 1.
    END.
END PROCEDURE.

PROCEDURE textField:
    RUN putRecord("field", bv(ghBuf[1], "_File-Name") + CHR(1) + bv(ghBuf[2], "_Field-Name"), 2).
    RUN sendName("field", ghBuf[2], "_Field-Name").
    RUN sendName("text", ghBuf[2], "_Valexp").
    RUN sendName("text", ghBuf[2], "_View-As").
END PROCEDURE.

PROCEDURE textIndexField:
    DEFINE VARIABLE cField AS CHARACTER NO-UNDO.

    cField = ptrDesc(rowKey(ghBuf[4], "_Field-Recid")).
    IF cField BEGINS "field/" THEN
        RUN putRecord("index-field",
                      bv(ghBuf[1], "_File-Name") + CHR(1) + bv(ghBuf[3], "_Index-Name") + CHR(1)
                      + bv(ghBuf[4], "_Index-Seq") + CHR(1) + ENTRY(3, cField, "/"), 4).
END PROCEDURE.

PROCEDURE textIndex:
    RUN putRecord("index", bv(ghBuf[1], "_File-Name") + CHR(1) + bv(ghBuf[3], "_Index-Name"), 3).
    RUN scanKind(4, "WHERE bK4._Index-Recid = " + STRING(ghBuf[3]:RECID), "BY bK4._Index-Seq",
                 "textIndexField").
END PROCEDURE.

PROCEDURE textTableTrigger:
    RUN putRecord("table-trigger", bv(ghBuf[1], "_File-Name") + CHR(1) + bv(ghBuf[5], "_Event"), 5).
END PROCEDURE.

PROCEDURE textFieldTrigger:
    DEFINE VARIABLE cField AS CHARACTER NO-UNDO.

    cField = ptrDesc(rowKey(ghBuf[6], "_Field-Recid")).
    IF cField BEGINS "field/" THEN
        RUN putRecord("field-trigger",
                      bv(ghBuf[1], "_File-Name") + CHR(1) + ENTRY(3, cField, "/") + CHR(1)
                      + bv(ghBuf[6], "_Event"), 6).
END PROCEDURE.

/* One table, with its fields, indexes, index fields and triggers, is one
   entry. The tables are scanned by name, and the table at place i (from 0) is
   imaged by the worker whose part is i modulo the number of parts, so the
   workers share the tables without talking to each other. The first scans record which row each field and index is, so that
   a RECID field is written as the row it points at. */
PROCEDURE imageTable:
    DEFINE VARIABLE cWhere AS CHARACTER NO-UNDO.

    giTables = giTables + 1.
    IF (giTables - 1) MODULO giParts <> giPart THEN RETURN.
    cWhere = " = " + STRING(ghBuf[1]:RECID).
    RUN resetPointers.
    RUN addPtr(ghBuf[1], "table/" + bv(ghBuf[1], "_File-Name")).
    RUN scanKind(2, "WHERE bK2._File-Recid" + cWhere, "", "ptrField").
    RUN scanKind(3, "WHERE bK3._File-Recid" + cWhere, "", "ptrIndex").
    RUN putRecord("table", bv(ghBuf[1], "_File-Name"), 1).
    RUN sendName("text", ghBuf[1], "_Valexp").
    RUN scanKind(2, "WHERE bK2._File-Recid" + cWhere, "BY bK2._Field-Name", "textField").
    RUN scanKind(3, "WHERE bK3._File-Recid" + cWhere, "BY bK3._Index-Name", "textIndex").
    RUN scanKind(5, "WHERE bK5._File-Recid" + cWhere, "BY bK5._Event", "textTableTrigger").
    RUN scanKind(6, "WHERE bK6._File-Recid" + cWhere, "BY bK6._Field-Recid BY bK6._Event",
                 "textFieldTrigger").
    RUN finishEntry("table", bv(ghBuf[1], "_File-Name")).
END PROCEDURE.

PROCEDURE imageSequence:
    RUN resetPointers.
    RUN putRecord("sequence", bv(ghBuf[7], "_Seq-Name"), 7).
    RUN finishEntry("sequence", bv(ghBuf[7], "_Seq-Name")).
END PROCEDURE.

/* The database row is the `db` entry; only three of its fields are kept. */
PROCEDURE imageDb:
    DEFINE VARIABLE cNames AS CHARACTER NO-UNDO.

    gcDbRKey = "r" + STRING(ghBuf[8]:RECID).
    gcDbWKey = "w" + STRING(ghBuf[8]:ROWID).
    IF giPart <> 0 THEN RETURN.
    cNames = "_db-coll-name=" + bv(ghBuf[8], "_Db-coll-name") + CHR(1)
           + "_db-type=" + bv(ghBuf[8], "_Db-type") + CHR(1)
           + "_db-xl-name=" + bv(ghBuf[8], "_Db-xl-name").
    RUN putRecord("db", cNames, 0).
    RUN finishEntry("db", "").
END PROCEDURE.

/* One line of the `system` entry: the name and CRC of a table that is not a
   user table. R-code that reads such a table records its CRC. */
PROCEDURE imageSystemTable:
    RUN putRecord("system-table", bv(ghBuf[1], "_File-Name") + CHR(1)
                  + "_crc=" + bv(ghBuf[1], "_CRC"), 0).
END PROCEDURE.

/* The share of the schema image of one connected database that worker piPart
   of piParts images: one SENT line for each of its entries, then SCHEMA-END
   with the number of entries and the number of user tables in the whole
   database. Part 0 images the database record, the system tables (virtual
   system tables, the metaschema and the SQL catalog) and the sequences. */
PROCEDURE schemaImage:
    DEFINE INPUT PARAMETER pcLdb   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER piPart  AS INTEGER   NO-UNDO.
    DEFINE INPUT PARAMETER piParts AS INTEGER   NO-UNDO.

    IF NOT CONNECTED(pcLdb) THEN DO:
        RUN failWith("database " + pcLdb + " is not connected").
        RETURN.
    END.
    IF piParts < 1 OR piPart < 0 OR piPart >= piParts THEN DO:
        RUN failWith("bad share " + intText(piPart) + " of " + intText(piParts)).
        RETURN.
    END.
    gcLdb = pcLdb.
    giPart = piPart.
    giParts = piParts.
    giEntries = 0.
    giTables = 0.
    giNames = 0.
    glcText = "".
    giLong = 0.
    gcBuf = "".
    giBuf = 0.
    giRecords = 0.
    RUN openKinds.
    RUN scanKind(8, "", "", "imageDb").
    RUN scanKind(1, "WHERE bK1._Tbl-Type = 'T'", "BY bK1._File-Name", "imageTable").
    IF piPart = 0 THEN DO:
        RUN scanKind(1, "WHERE bK1._Tbl-Type <> 'T'", "BY bK1._File-Name BY bK1._Owner",
                     "imageSystemTable").
        IF NOT glQuit THEN RUN finishEntry("system", "").
        RUN scanKind(7, "", "BY bK7._Seq-Name", "imageSequence").
    END.
    RUN closeKinds.
    IF NOT glQuit THEN
        RUN sendLine("SCHEMA-END" + gcTab + toWire(pcLdb) + gcTab + intText(giEntries)
                     + gcTab + intText(giTables)).
END PROCEDURE.

/* The time stamp of each table of one connected database, each value once:
   r-code holds the stamp of each table it reads, and a database that was
   loaded again has other stamps for the same schema. */
PROCEDURE tableStamps:
    DEFINE INPUT PARAMETER pcLdb AS CHARACTER NO-UNDO.

    DEFINE VARIABLE hFile  AS HANDLE    NO-UNDO.
    DEFINE VARIABLE hQuery AS HANDLE    NO-UNDO.
    DEFINE VARIABLE cStamp AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cLast  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE iSent  AS INTEGER   NO-UNDO.

    IF NOT CONNECTED(pcLdb) THEN DO:
        RUN failWith("database " + pcLdb + " is not connected").
        RETURN.
    END.
    CREATE BUFFER hFile FOR TABLE pcLdb + "._File".
    CREATE QUERY hQuery.
    hQuery:SET-BUFFERS(hFile).
    hQuery:QUERY-PREPARE("FOR EACH " + pcLdb + "._File NO-LOCK BY _File._Last-change").
    hQuery:QUERY-OPEN().
    hQuery:GET-FIRST().
    DO WHILE NOT hQuery:QUERY-OFF-END:
        cStamp = STRING(hFile:BUFFER-FIELD("_Last-change"):BUFFER-VALUE).
        IF cStamp <> ? AND cStamp <> cLast THEN DO:
            RUN sendLine("STAMP" + gcTab + toWire(cStamp)).
            cLast = cStamp.
            iSent = iSent + 1.
        END.
        hQuery:GET-NEXT().
    END.
    hQuery:QUERY-CLOSE().
    DELETE OBJECT hQuery.
    DELETE OBJECT hFile.
    RUN sendLine("STAMPS-END" + gcTab + toWire(pcLdb) + gcTab + intText(iSent)).
END PROCEDURE.

/* Ends a chunk of the raw digest: the SHA-256 of its used bytes becomes the
   first bytes of the next chunk. */
PROCEDURE rawFlush:
    DEFINE VARIABLE mPart AS MEMPTR NO-UNDO.

    IF giUsed = giChunk THEN grSum = MESSAGE-DIGEST("SHA-256", gmChunk).
    ELSE DO:
        SET-SIZE(mPart) = MAX(giUsed, 1).
        IF giUsed > 0 THEN COPY-LOB FROM OBJECT gmChunk FOR giUsed TO OBJECT mPart.
        ELSE PUT-BYTE(mPart, 1) = 0.
        grSum = MESSAGE-DIGEST("SHA-256", mPart).
        SET-SIZE(mPart) = 0.
    END.
    PUT-BYTES(gmChunk, 1) = grSum.
    giUsed = LENGTH(grSum, "RAW").
END PROCEDURE.

/* Adds every row of the metaschema table of kind piKind that matches pcWhere
   to the raw digest: the kind (1 byte), the record id (8 bytes), the length
   (4 bytes) and the bytes of the record as the database stores it, big-endian.
   With plCut it also notes the record id in ttCut; with plRaw false it only
   does that. LENGTH(x, "RAW") counts bytes; LENGTH(x) counts characters in a
   UTF-8 session and would cut records. With -RO, OpenEdge 12.8 ends the session
   with error 1500 on a RAW-TRANSFER from _File-Trig or _Field-Trig (kinds 5
   and 6), so for them the bytes are those of a temp-table copy of the record,
   on every connection, to make one digest. */
PROCEDURE rawScan:
    DEFINE INPUT PARAMETER piKind  AS INTEGER   NO-UNDO.
    DEFINE INPUT PARAMETER pcWhere AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER plRaw   AS LOGICAL   NO-UNDO.
    DEFINE INPUT PARAMETER plCut   AS LOGICAL   NO-UNDO.

    DEFINE VARIABLE hBuf  AS HANDLE  NO-UNDO.
    DEFINE VARIABLE hCopy AS HANDLE  NO-UNDO.
    DEFINE VARIABLE hFrom AS HANDLE  NO-UNDO.
    DEFINE VARIABLE rRec  AS RAW     NO-UNDO.
    DEFINE VARIABLE iLen  AS INTEGER NO-UNDO.
    DEFINE VARIABLE lOk   AS LOGICAL NO-UNDO.

    hBuf = ghBuf[piKind].
    hFrom = hBuf.
    IF plRaw AND (piKind = 5 OR piKind = 6) THEN DO:
        CREATE TEMP-TABLE hCopy.
        hCopy:CREATE-LIKE(hBuf).
        hCopy:TEMP-TABLE-PREPARE("ttTrigger").
        hFrom = hCopy:DEFAULT-BUFFER-HANDLE.
    END.
    ghQuery[piKind]:QUERY-PREPARE("FOR EACH bK" + STRING(piKind) + " " + pcWhere + " NO-LOCK").
    ghQuery[piKind]:QUERY-OPEN().
    REPEAT:
        ghQuery[piKind]:GET-NEXT(NO-LOCK).
        IF ghQuery[piKind]:QUERY-OFF-END THEN LEAVE.
        IF plCut THEN DO:
            CREATE ttCut.
            ttCut.iRecid = INT64(hBuf:RECID).
        END.
        IF NOT plRaw THEN NEXT.
        IF VALID-HANDLE(hCopy) THEN DO:
            hFrom:EMPTY-TEMP-TABLE().
            hFrom:BUFFER-CREATE().
            lOk = hFrom:BUFFER-COPY(hBuf) NO-ERROR.
            IF ERROR-STATUS:ERROR OR lOk <> TRUE THEN DO:
                RUN failWith("cannot copy a record of " + hBuf:TABLE).
                LEAVE.
            END.
        END.
        lOk = hFrom:RAW-TRANSFER(TRUE, ghRawFld) NO-ERROR.
        IF ERROR-STATUS:ERROR OR lOk <> TRUE THEN DO:
            RUN failWith("cannot read a record of " + hBuf:TABLE + " as raw bytes").
            LEAVE.
        END.
        rRec = ttRaw.rRec.
        iLen = LENGTH(rRec, "RAW").
        IF giUsed + iLen + 13 > giChunk THEN RUN rawFlush.
        PUT-BYTE(gmChunk, giUsed + 1) = piKind.
        PUT-INT64(gmChunk, giUsed + 2) = INT64(hBuf:RECID).
        PUT-LONG(gmChunk, giUsed + 10) = iLen.
        PUT-BYTES(gmChunk, giUsed + 14) = rRec.
        giUsed = giUsed + 13 + iLen.
        giRawRows = giRawRows + 1.
    END.
    ghQuery[piKind]:QUERY-CLOSE().
    IF VALID-HANDLE(hCopy) THEN DELETE OBJECT hCopy.
END PROCEDURE.

/* Ends one piece of the raw digest with a RAW line. */
PROCEDURE rawSend:
    DEFINE INPUT PARAMETER pcPiece AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcLow   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcHigh  AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cSha AS CHARACTER NO-UNDO.

    RUN rawFlush.
    cSha = LOWER(HEX-ENCODE(grSum)).
    RUN sendLine("RAW" + gcTab + toWire(gcLdb) + gcTab + pcPiece + gcTab + pcLow + gcTab + pcHigh
                 + gcTab + intText(giRawRows) + gcTab + cSha).
    giEntries = giEntries + 1.
    giUsed = 0.
    giRawRows = 0.
END PROCEDURE.

/* The share of the raw digest of one connected database that worker piPart of
   piParts makes. The digest covers every row of the eight metaschema tables
   of the image, user tables or not, as raw bytes. The rows of _File, _Sequence
   and _Db are the piece `head`, which part 0 makes. The other rows are split
   into piBuckets pieces by the record id of the _File or _Index row they
   belong to; the bounds are record ids of _File rows, so every worker finds
   the same ones, and a piece does not depend on the number of workers. Worker
   piPart makes the pieces whose number is piPart modulo piParts. One RAW line
   for each piece, with its bounds, then RAW-END with the number of pieces,
   the number of _File rows and the physical name of the database. */
PROCEDURE rawDigest:
    DEFINE INPUT PARAMETER pcLdb     AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER piPart    AS INTEGER   NO-UNDO.
    DEFINE INPUT PARAMETER piParts   AS INTEGER   NO-UNDO.
    DEFINE INPUT PARAMETER piBuckets AS INTEGER   NO-UNDO.

    DEFINE VARIABLE i      AS INTEGER   NO-UNDO.
    DEFINE VARIABLE k      AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iFiles AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iNext  AS INTEGER   NO-UNDO.
    DEFINE VARIABLE cCuts  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cLow   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cHigh  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cName  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cWhere AS CHARACTER NO-UNDO.

    IF NOT CONNECTED(pcLdb) THEN DO:
        RUN failWith("database " + pcLdb + " is not connected").
        RETURN.
    END.
    IF piParts < 1 OR piPart < 0 OR piPart >= piParts OR piBuckets < 1 THEN DO:
        RUN failWith("bad share " + intText(piPart) + " of " + intText(piParts)
                     + " in " + intText(piBuckets) + " pieces").
        RETURN.
    END.
    gcLdb = pcLdb.
    giEntries = 0.
    giUsed = 0.
    giRawRows = 0.
    IF GET-SIZE(gmChunk) = 0 THEN DO:
        SET-SIZE(gmChunk) = giChunk.
        SET-BYTE-ORDER(gmChunk) = BIG-ENDIAN.
        CREATE ttRaw.
        ghRawFld = BUFFER ttRaw:BUFFER-FIELD("rRec").
    END.
    EMPTY TEMP-TABLE ttCut.
    RUN openKinds.
    RUN rawScan(1, "", piPart = 0, TRUE).
    IF piPart = 0 AND NOT glQuit THEN DO:
        RUN rawScan(7, "", TRUE, FALSE).
        IF NOT glQuit THEN RUN rawScan(8, "", TRUE, FALSE).
        IF NOT glQuit THEN RUN rawSend("head", "-", "-").
    END.
    /* Bound i, for i from 1 to piBuckets - 1, is the record id at place
       i * files / buckets of the sorted record ids; 0 when there are fewer
       files than buckets. */
    FOR EACH ttCut:
        iFiles = iFiles + 1.
    END.
    i = 0.
    iNext = 1.
    FOR EACH ttCut BY ttCut.iRecid:
        DO WHILE iNext < piBuckets AND INTEGER(TRUNCATE(iNext * iFiles / piBuckets, 0)) = i:
            cCuts = cCuts + (IF cCuts = "" THEN "" ELSE ",") + STRING(ttCut.iRecid).
            iNext = iNext + 1.
        END.
        i = i + 1.
    END.
    DO WHILE iNext < piBuckets:
        cCuts = cCuts + (IF cCuts = "" THEN "" ELSE ",") + "0".
        iNext = iNext + 1.
    END.
    DO i = 0 TO piBuckets - 1:
        IF glQuit THEN LEAVE.
        IF i MODULO piParts <> piPart THEN NEXT.
        cLow = (IF i = 0 THEN "-" ELSE ENTRY(i, cCuts)).
        cHigh = (IF i = piBuckets - 1 THEN "-" ELSE ENTRY(i + 1, cCuts)).
        DO k = 2 TO 6:
            IF glQuit THEN LEAVE.
            cName = "bK" + STRING(k) + (IF k = 4 THEN "._Index-recid" ELSE "._File-recid").
            IF cLow = "-" AND cHigh = "-" THEN cWhere = "".
            ELSE cWhere = "WHERE " + (IF cLow = "-" THEN "" ELSE cName + " >= " + cLow)
                        + (IF cLow <> "-" AND cHigh <> "-" THEN " AND " ELSE "")
                        + (IF cHigh = "-" THEN " AND " + cName + " <> ?" ELSE cName + " < " + cHigh).
            RUN rawScan(k, cWhere, TRUE, FALSE).
            /* A row that names no record is in the first piece. */
            IF i = 0 AND cWhere <> "" AND NOT glQuit THEN
                RUN rawScan(k, "WHERE " + cName + " = ?", TRUE, FALSE).
        END.
        IF NOT glQuit THEN RUN rawSend(intText(i), cLow, cHigh).
    END.
    RUN closeKinds.
    EMPTY TEMP-TABLE ttCut.
    IF NOT glQuit THEN
        RUN sendLine("RAW-END" + gcTab + toWire(pcLdb) + gcTab + intText(giEntries)
                     + gcTab + intText(iFiles) + gcTab + toWire(PDBNAME(pcLdb))).
END PROCEDURE.

/* A cheap description of a connected database: its GUID and the stamp of its
   last schema change. The stamp has a resolution of one second and not every
   schema change moves it, so it only tells workers apart. */
PROCEDURE fingerprint:
    DEFINE INPUT PARAMETER pcLdb AS CHARACTER NO-UNDO.

    DEFINE VARIABLE hBuf   AS HANDLE    NO-UNDO.
    DEFINE VARIABLE hQuery AS HANDLE    NO-UNDO.
    DEFINE VARIABLE cGuid  AS CHARACTER NO-UNDO INITIAL "?".
    DEFINE VARIABLE cStamp AS CHARACTER NO-UNDO INITIAL "?".

    IF NOT CONNECTED(pcLdb) THEN DO:
        RUN failWith("database " + pcLdb + " is not connected").
        RETURN.
    END.
    CREATE BUFFER hBuf FOR TABLE pcLdb + "._Db" BUFFER-NAME "bFp".
    CREATE QUERY hQuery.
    hQuery:SET-BUFFERS(hBuf).
    hQuery:QUERY-PREPARE("FOR EACH bFp NO-LOCK").
    hQuery:QUERY-OPEN().
    hQuery:GET-FIRST(NO-LOCK).
    IF NOT hQuery:QUERY-OFF-END THEN cGuid = bv(hBuf, "_Db-guid").
    hQuery:QUERY-CLOSE().
    DELETE OBJECT hQuery.
    DELETE OBJECT hBuf.
    CREATE BUFFER hBuf FOR TABLE pcLdb + "._DbStatus" BUFFER-NAME "bFs".
    CREATE QUERY hQuery.
    hQuery:SET-BUFFERS(hBuf).
    hQuery:QUERY-PREPARE("FOR EACH bFs NO-LOCK").
    hQuery:QUERY-OPEN().
    hQuery:GET-FIRST(NO-LOCK).
    IF NOT hQuery:QUERY-OFF-END THEN cStamp = bv(hBuf, "_DbStatus-CacheStamp").
    hQuery:QUERY-CLOSE().
    DELETE OBJECT hQuery.
    DELETE OBJECT hBuf.
    RUN sendLine("FPRINT" + gcTab + toWire(pcLdb) + gcTab + toWire(cGuid) + gcTab + toWire(cStamp)).
END PROCEDURE.

/* Finds what is at a worker-side path: file with its size and SHA-256, dir or none. */
PROCEDURE hashPath:
    DEFINE INPUT  PARAMETER pcPath AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcKind AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcSize AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER pcSha  AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cPath AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cDlc  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE mData AS MEMPTR    NO-UNDO.
    DEFINE VARIABLE iSize AS INT64     NO-UNDO.

    ASSIGN pcKind = "none" pcSize = "-" pcSha = "-".
    cDlc = OS-GETENV("DLC").
    IF cDlc = ? THEN cDlc = "".
    cDlc = slashed(cDlc).
    cPath = slashed(pcPath).
    IF cPath = "$DLC" THEN cPath = cDlc.
    ELSE IF cPath BEGINS "$DLC/" THEN cPath = RIGHT-TRIM(cDlc, "/") + "/" + SUBSTRING(cPath, 6).
    /* An absolute name, so that FILE-INFO does not search the PROPATH. */
    IF NOT isAbsPath(cPath) THEN cPath = slashed(gcCwd) + "/" + cPath.

    FILE-INFO:FILE-NAME = cPath.
    IF FILE-INFO:FULL-PATHNAME = ? THEN RETURN.
    IF INDEX(FILE-INFO:FILE-TYPE, "D") > 0 THEN DO:
        pcKind = "dir".
        RETURN.
    END.
    IF INDEX(FILE-INFO:FILE-TYPE, "F") = 0 THEN RETURN.

    iSize = FILE-INFO:FILE-SIZE.
    pcKind = "file".
    pcSize = intText(iSize).
    IF iSize = 0 THEN
        pcSha = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855".
    ELSE DO:
        cPath = FILE-INFO:FULL-PATHNAME.
        COPY-LOB FROM FILE cPath TO mData NO-ERROR.
        /* A file that this user cannot read is a fact to report, not a failure of the worker. */
        IF ERROR-STATUS:ERROR THEN DO:
            SET-SIZE(mData) = 0.
            ASSIGN pcKind = "unreadable" pcSize = "-" pcSha = "-".
            RETURN.
        END.
        pcSha = LOWER(HEX-ENCODE(MESSAGE-DIGEST("SHA-256", mData))).
        SET-SIZE(mData) = 0.
    END.
END PROCEDURE.

PROCEDURE hashOne:
    DEFINE INPUT PARAMETER pcId   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcPath AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cKind AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSize AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSha  AS CHARACTER NO-UNDO.

    RUN hashPath(pcPath, OUTPUT cKind, OUTPUT cSize, OUTPUT cSha).
    RUN sendLine("HASHED" + gcTab + toWire(pcId) + gcTab + cKind + gcTab + cSize + gcTab + cSha).
END PROCEDURE.

/* HASHSET: reads the PATH lines, then answers with the SHA-256 of the lines
   "<path> TAB <digest, dir or none> LF". */
PROCEDURE hashSet:
    DEFINE INPUT PARAMETER pcId    AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER piCount AS INTEGER   NO-UNDO.

    DEFINE VARIABLE lcList AS LONGCHAR  NO-UNDO.
    DEFINE VARIABLE iList  AS INTEGER   NO-UNDO INITIAL 0.
    DEFINE VARIABLE mList  AS MEMPTR    NO-UNDO.
    DEFINE VARIABLE cLine  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cPath  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cKind  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSize  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cSha   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cWord  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE i      AS INTEGER   NO-UNDO.

    DO i = 1 TO piCount:
        IF OPSYS = "WIN32" THEN IMPORT UNFORMATTED cLine.
        ELSE IMPORT STREAM sIn UNFORMATTED cLine.
        cLine = RIGHT-TRIM(cLine, CHR(13)).
        IF ENTRY(1, cLine, gcTab) <> "OXW1" OR ENTRY(2, cLine, gcTab) <> "PATH" THEN DO:
            RUN failWith("expected PATH").
            RETURN.
        END.
        cPath = fromWire(ENTRY(4, cLine, gcTab)).
        RUN hashPath(cPath, OUTPUT cKind, OUTPUT cSize, OUTPUT cSha).
        cWord = IF cKind = "file" THEN cSha ELSE cKind.
        RUN appendLong(INPUT-OUTPUT lcList, INPUT-OUTPUT iList, cPath + gcTab + cWord + CHR(10)).
    END.
    IF piCount = 0 THEN
        cSha = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855".
    ELSE DO:
        COPY-LOB FROM lcList TO mList.
        cSha = LOWER(HEX-ENCODE(MESSAGE-DIGEST("SHA-256", mList))).
        SET-SIZE(mList) = 0.
    END.
    RUN sendLine("HASHSET-DONE" + gcTab + toWire(pcId) + gcTab + cSha).
END PROCEDURE.

/* HASHTREE: lists the regular files below a worker-side directory, links
   followed, with the size and the modification time (seconds since 1970: the
   local time of the file less the offset of this session today, which is not
   UTC for a file of the other daylight-saving period) of each. FULL-PATHNAME
   does not resolve a link, so a link loop is bounded by piDepth levels of
   directories and piLimit files or directories. The answer is "TREE id tree
   count now" and count lines "TREE-FILE id path size time"; "none" when the
   path is not a directory; "limit" when there are more than piLimit files or
   directories; "deep" when a directory lies more than piDepth levels down. The files are hashed afterwards, with HASH,
   by the files that the caller does not know. */
PROCEDURE hashTree:
    DEFINE INPUT PARAMETER pcId    AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcPath  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER piLimit AS INT64     NO-UNDO.
    DEFINE INPUT PARAMETER piDepth AS INT64     NO-UNDO.

    DEFINE VARIABLE cDlc    AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cRoot   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cDir    AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cPrefix AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cName   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cFull   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cAttr   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE iHead   AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iTail   AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iLevel  AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iFiles  AS INTEGER   NO-UNDO.
    DEFINE VARIABLE lOver   AS LOGICAL   NO-UNDO INITIAL FALSE.
    DEFINE VARIABLE lDeep   AS LOGICAL   NO-UNDO INITIAL FALSE.
    DEFINE VARIABLE iNow    AS INT64     NO-UNDO.

    EMPTY TEMP-TABLE ttDir.
    EMPTY TEMP-TABLE ttTreeFile.
    iNow = INT64(TODAY - DATE(1, 1, 1970)) * 86400 + TIME - TIMEZONE * 60.
    cDlc = OS-GETENV("DLC").
    IF cDlc = ? THEN cDlc = "".
    cDlc = slashed(cDlc).
    cRoot = slashed(pcPath).
    IF cRoot = "$DLC" THEN cRoot = cDlc.
    ELSE IF cRoot BEGINS "$DLC/" THEN cRoot = RIGHT-TRIM(cDlc, "/") + "/" + SUBSTRING(cRoot, 6).
    /* An absolute name, so that FILE-INFO does not search the PROPATH. */
    IF NOT isAbsPath(cRoot) THEN cRoot = slashed(gcCwd) + "/" + cRoot.
    FILE-INFO:FILE-NAME = cRoot.
    IF FILE-INFO:FULL-PATHNAME = ? OR INDEX(FILE-INFO:FILE-TYPE, "D") = 0 THEN DO:
        RUN sendLine("TREE" + gcTab + toWire(pcId) + gcTab + "none" + gcTab + "0" + gcTab + intText(iNow)).
        RETURN.
    END.
    cRoot = slashed(FILE-INFO:FULL-PATHNAME).

    CREATE ttDir.
    ASSIGN ttDir.iSeq = 1 ttDir.cRel = "" ttDir.iDepth = 0.
    ASSIGN iHead = 1 iTail = 1.
    DO WHILE iHead <= iTail AND NOT lOver AND NOT lDeep:
        FIND ttDir WHERE ttDir.iSeq = iHead.
        ASSIGN cPrefix = IF ttDir.cRel = "" THEN "" ELSE ttDir.cRel + "/"
               cDir    = IF ttDir.cRel = "" THEN cRoot ELSE cRoot + "/" + ttDir.cRel
               iLevel  = ttDir.iDepth + 1
               iHead   = iHead + 1.
        INPUT STREAM sDir FROM OS-DIR(cDir).
        REPEAT:
            IMPORT STREAM sDir cName cFull cAttr.
            IF cName = "." OR cName = ".." THEN NEXT.
            FILE-INFO:FILE-NAME = cFull.
            /* A link to nothing is no file. */
            IF FILE-INFO:FULL-PATHNAME = ? THEN NEXT.
            IF INDEX(FILE-INFO:FILE-TYPE, "D") > 0 THEN DO:
                /* FULL-PATHNAME does not resolve a link, so a link back to a
                   directory above has a new name at each level: the depth and
                   the count bound the walk, and either one fails it. */
                IF iLevel > piDepth THEN DO:
                    lDeep = TRUE.
                    LEAVE.
                END.
                iTail = iTail + 1.
                IF iTail > piLimit THEN DO:
                    lOver = TRUE.
                    LEAVE.
                END.
                CREATE ttDir.
                ASSIGN ttDir.iSeq = iTail ttDir.cRel = cPrefix + cName
                       ttDir.iDepth = iLevel.
                NEXT.
            END.
            IF INDEX(FILE-INFO:FILE-TYPE, "F") = 0 THEN NEXT.
            iFiles = iFiles + 1.
            IF iFiles > piLimit THEN DO:
                lOver = TRUE.
                LEAVE.
            END.
            CREATE ttTreeFile.
            ASSIGN ttTreeFile.iSeq  = iFiles
                   ttTreeFile.cRel  = cPrefix + cName
                   ttTreeFile.iSize = FILE-INFO:FILE-SIZE
                   ttTreeFile.iMod  = INT64(FILE-INFO:FILE-MOD-DATE - DATE(1, 1, 1970)) * 86400
                                      + FILE-INFO:FILE-MOD-TIME - TIMEZONE * 60.
        END.
        INPUT STREAM sDir CLOSE.
    END.
    IF lDeep THEN DO:
        RUN sendLine("TREE" + gcTab + toWire(pcId) + gcTab + "deep" + gcTab + "0" + gcTab + intText(iNow)).
        RETURN.
    END.
    IF lOver THEN DO:
        RUN sendLine("TREE" + gcTab + toWire(pcId) + gcTab + "limit" + gcTab + "0" + gcTab + intText(iNow)).
        RETURN.
    END.
    RUN sendLine("TREE" + gcTab + toWire(pcId) + gcTab + "tree" + gcTab + intText(iFiles) + gcTab + intText(iNow)).
    FOR EACH ttTreeFile BY ttTreeFile.iSeq:
        RUN sendLine("TREE-FILE" + gcTab + toWire(pcId) + gcTab + toWire(ttTreeFile.cRel) + gcTab
                     + intText(ttTreeFile.iSize) + gcTab + intText(ttTreeFile.iMod)).
    END.
    EMPTY TEMP-TABLE ttDir.
    EMPTY TEMP-TABLE ttTreeFile.
END PROCEDURE.

/* PROPATH id entry...: the compile part remembers a PROPATH under its id. */
PROCEDURE onPropath:
    DEFINE INPUT PARAMETER pcLine AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cList AS CHARACTER NO-UNDO.
    DEFINE VARIABLE i     AS INTEGER   NO-UNDO.

    DO i = 4 TO NUM-ENTRIES(pcLine, gcTab):
        cList = cList + (IF i > 4 THEN gcTab ELSE "") + fromWire(ENTRY(i, pcLine, gcTab)).
    END.
    RUN definePropath(fromWire(ENTRY(3, pcLine, gcTab)), cList).
    RUN sendLine("OK" + gcTab + toWire(fromWire(ENTRY(3, pcLine, gcTab)))).
END PROCEDURE.

/* OPTIONS id name=value...: the compile part remembers the compile options
   under their id. */
PROCEDURE onOptions:
    DEFINE INPUT PARAMETER pcLine AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cPairs AS CHARACTER NO-UNDO.
    DEFINE VARIABLE i      AS INTEGER   NO-UNDO.

    DO i = 4 TO NUM-ENTRIES(pcLine, gcTab):
        cPairs = cPairs + (IF i > 4 THEN gcTab ELSE "") + fromWire(ENTRY(i, pcLine, gcTab)).
    END.
    RUN defineOptions(fromWire(ENTRY(3, pcLine, gcTab)), cPairs).
    RUN sendLine("OK" + gcTab + toWire(fromWire(ENTRY(3, pcLine, gcTab)))).
END PROCEDURE.

/* One MSG line. A number, row or column that the compiler does not give is 0. */
PROCEDURE sendMsg:
    DEFINE INPUT PARAMETER pcReq  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcName AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcType AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER piNum  AS INT64     NO-UNDO.
    DEFINE INPUT PARAMETER pcFile AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER piRow  AS INT64     NO-UNDO.
    DEFINE INPUT PARAMETER piCol  AS INT64     NO-UNDO.
    DEFINE INPUT PARAMETER pcText AS CHARACTER NO-UNDO.

    RUN sendLine("MSG" + gcTab + toWire(pcReq) + gcTab + toWire(pcName) + gcTab + pcType
                 + gcTab + posText(piNum) + gcTab + toWire(pcFile) + gcTab + posText(piRow)
                 + gcTab + posText(piCol) + gcTab + toWire(pcText)).
    giMsgs = giMsgs + 1.
END PROCEDURE.

/* Sends the MSG lines of the last compile and the DONE of the unit. A failure
   before the compile counts as a failed unit with a message of number 0. DONE
   carries the number of MSG lines sent for the unit; the elapsed time starts
   at the last ETIME(TRUE). */
PROCEDURE reportCompile:
    DEFINE INPUT PARAMETER pcReq       AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcName      AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER plRunFailed AS LOGICAL   NO-UNDO.
    DEFINE INPUT PARAMETER pcRunText   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcCompErr   AS CHARACTER NO-UNDO.

    DEFINE VARIABLE lOk   AS LOGICAL   NO-UNDO INITIAL TRUE.
    DEFINE VARIABLE iMsg  AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iMs   AS INT64     NO-UNDO.
    DEFINE VARIABLE cType AS CHARACTER NO-UNDO.

    IF plRunFailed THEN DO:
        lOk = FALSE.
        RUN sendMsg(pcReq, pcName, "error", 0, pcName, 0, 0, pcRunText).
    END.
    ELSE DO:
        IF COMPILER:ERROR THEN lOk = FALSE.
        IF pcCompErr <> "" THEN DO:
            lOk = FALSE.
            RUN sendMsg(pcReq, pcName, "error", 0, pcName, 0, 0, pcCompErr).
        END.
        DO iMsg = 1 TO COMPILER:NUM-MESSAGES:
            cType = IF COMPILER:GET-MESSAGE-TYPE(iMsg) = 1 THEN "error" ELSE "warning".
            RUN sendMsg(pcReq, pcName, cType, COMPILER:GET-NUMBER(iMsg),
                        COMPILER:GET-FILE-NAME(iMsg), COMPILER:GET-ROW(iMsg),
                        COMPILER:GET-COLUMN(iMsg), COMPILER:GET-MESSAGE(iMsg)).
        END.
    END.
    iMs = ETIME.
    RUN sendLine("DONE" + gcTab + toWire(pcReq) + gcTab + toWire(pcName) + gcTab
                 + (IF lOk THEN "ok" ELSE "fail") + gcTab + intText(iMs) + gcTab + intText(giMsgs)).
END PROCEDURE.

/* Compiles one unit into the stage and answers with its messages and DONE. */
PROCEDURE compileUnit:
    DEFINE INPUT PARAMETER pcReq   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcName  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcStage AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcOpt   AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcXref  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER plDebug AS LOGICAL   NO-UNDO.
    DEFINE INPUT PARAMETER plList  AS LOGICAL   NO-UNDO.

    DEFINE VARIABLE cCompErr  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cRunText  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE lKnown    AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE lRunFail  AS LOGICAL   NO-UNDO.

    ETIME(TRUE).
    giMsgs = 0.
    RUN compileOne(pcName, pcStage, pcOpt, pcXref, plDebug, plList,
                   OUTPUT lKnown, OUTPUT lRunFail, OUTPUT cRunText, OUTPUT cCompErr).
    IF NOT lKnown THEN DO:
        RUN failWith("unknown OPTIONS " + pcOpt).
        RETURN.
    END.
    RUN reportCompile(pcReq, pcName, lRunFail, cRunText, cCompErr).
END PROCEDURE.

/* COMPILE req propath options stage xref debug-list listing count, then count
   UNIT lines. Each unit gets its MSG lines and a DONE; END closes the request. */
PROCEDURE compileRequest:
    DEFINE INPUT PARAMETER pcLine AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cReq   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cProp  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cOpt   AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cStage AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cXref  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE lDebug AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE lList  AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE lFound AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE iCount AS INTEGER   NO-UNDO.
    DEFINE VARIABLE cRead  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE i      AS INTEGER   NO-UNDO.

    cReq = fromWire(ENTRY(3, pcLine, gcTab)).
    cProp = fromWire(ENTRY(4, pcLine, gcTab)).
    cOpt = fromWire(ENTRY(5, pcLine, gcTab)).
    cStage = fromWire(ENTRY(6, pcLine, gcTab)).
    cXref = fromWire(ENTRY(7, pcLine, gcTab)).
    lDebug = (fromWire(ENTRY(8, pcLine, gcTab)) = "1").
    lList = (fromWire(ENTRY(9, pcLine, gcTab)) = "1").
    iCount = INTEGER(fromWire(ENTRY(10, pcLine, gcTab))).

    EMPTY TEMP-TABLE ttUnit.
    DO i = 1 TO iCount:
        IF OPSYS = "WIN32" THEN IMPORT UNFORMATTED cRead.
        ELSE IMPORT STREAM sIn UNFORMATTED cRead.
        cRead = RIGHT-TRIM(cRead, CHR(13)).
        IF ENTRY(1, cRead, gcTab) <> "OXW1" OR ENTRY(2, cRead, gcTab) <> "UNIT" THEN DO:
            RUN failWith("expected UNIT").
            RETURN.
        END.
        CREATE ttUnit.
        ASSIGN ttUnit.iSeq = i
               ttUnit.cName = fromWire(ENTRY(4, cRead, gcTab)).
    END.
    RUN usePropath(cProp, OUTPUT lFound).
    IF NOT lFound THEN DO:
        RUN failWith("unknown PROPATH " + cProp).
        RETURN.
    END.
    FOR EACH ttUnit BY ttUnit.iSeq:
        RUN compileUnit(cReq, ttUnit.cName, cStage, cOpt, cXref, lDebug, lList).
        IF glQuit THEN RETURN.
    END.
    RUN sendLine("END" + gcTab + toWire(cReq)).
END PROCEDURE.

/* VIEW req propath options stage kind unit: one compile whose output is a
   view (a listing, a debug list, an XREF, the preprocessed text) or only its
   messages (kind syntax). The view part of the program makes no r-code. The
   answer is the MSG lines, one DONE and END. */
PROCEDURE viewRequest:
    DEFINE INPUT PARAMETER pcLine AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cReq      AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cProp     AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cOpt      AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cStage    AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cKind     AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cName     AS CHARACTER NO-UNDO.
    DEFINE VARIABLE lFound    AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE lKnown    AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE lRunFail  AS LOGICAL   NO-UNDO.
    DEFINE VARIABLE cRunText  AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cCompErr  AS CHARACTER NO-UNDO.

    cReq = fromWire(ENTRY(3, pcLine, gcTab)).
    cProp = fromWire(ENTRY(4, pcLine, gcTab)).
    cOpt = fromWire(ENTRY(5, pcLine, gcTab)).
    cStage = fromWire(ENTRY(6, pcLine, gcTab)).
    cKind = fromWire(ENTRY(7, pcLine, gcTab)).
    cName = fromWire(ENTRY(8, pcLine, gcTab)).
    RUN usePropath(cProp, OUTPUT lFound).
    IF NOT lFound THEN DO:
        RUN failWith("unknown PROPATH " + cProp).
        RETURN.
    END.
    ETIME(TRUE).
    giMsgs = 0.
    RUN viewOne(cName, cStage, cOpt, cKind,
                OUTPUT lKnown, OUTPUT lRunFail, OUTPUT cRunText, OUTPUT cCompErr).
    IF NOT lKnown THEN DO:
        RUN failWith("unknown OPTIONS " + cOpt).
        RETURN.
    END.
    RUN reportCompile(cReq, cName, lRunFail, cRunText, cCompErr).
    RUN sendLine("END" + gcTab + toWire(cReq)).
END PROCEDURE.

/* DUMPDF: the schema of one connected database as a .df file. */
PROCEDURE dumpRequest:
    DEFINE INPUT PARAMETER pcReq  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcLdb  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcFile AS CHARACTER NO-UNDO.

    DEFINE VARIABLE iBytes AS INT64     NO-UNDO.
    DEFINE VARIABLE cText  AS CHARACTER NO-UNDO.

    RUN dumpDf(pcLdb, pcFile, OUTPUT iBytes, OUTPUT cText).
    IF cText <> "" THEN
        RUN sendLine("FAILED" + gcTab + toWire(pcReq) + gcTab + toWire(cText)).
    ELSE
        RUN sendLine("DUMPED" + gcTab + toWire(pcReq) + gcTab + toWire(pcLdb) + gcTab
                     + STRING(iBytes)).
END PROCEDURE.

/* LOADDF: a .df file into the scratch database. The schema part refuses unless
   SCRATCH named the one connected database. */
PROCEDURE loadRequest:
    DEFINE INPUT PARAMETER pcReq  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcLdb  AS CHARACTER NO-UNDO.
    DEFINE INPUT PARAMETER pcFile AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cRefused AS CHARACTER NO-UNDO.
    DEFINE VARIABLE cText    AS CHARACTER NO-UNDO.

    RUN loadDf(pcLdb, pcFile, gcScratch, OUTPUT cRefused, OUTPUT cText).
    IF cRefused <> "" THEN
        RUN sendLine("FAILED" + gcTab + toWire(pcReq) + gcTab + toWire(cRefused)).
    ELSE IF cText <> "" THEN
        RUN sendLine("LOADERR" + gcTab + toWire(pcReq) + gcTab + toWire(cText)).
    ELSE
        RUN sendLine("LOADED" + gcTab + toWire(pcReq)).
END PROCEDURE.

/* Handles one request line. */
PROCEDURE dispatch:
    DEFINE INPUT PARAMETER pcLine AS CHARACTER NO-UNDO.

    DEFINE VARIABLE cType AS CHARACTER NO-UNDO.

    IF NUM-ENTRIES(pcLine, gcTab) < 2 OR ENTRY(1, pcLine, gcTab) <> "OXW1" THEN DO:
        RUN failWith("not a protocol line").
        RETURN.
    END.
    cType = ENTRY(2, pcLine, gcTab).
    CASE cType:
        WHEN "HELLO" THEN DO:
            IF fromWire(ENTRY(3, pcLine, gcTab)) <> "2" THEN
                RUN failWith("unsupported protocol version " + fromWire(ENTRY(3, pcLine, gcTab))).
            ELSE
                RUN hello(fromWire(ENTRY(4, pcLine, gcTab)),
                          IF NUM-ENTRIES(pcLine, gcTab) >= 5 THEN fromWire(ENTRY(5, pcLine, gcTab)) ELSE "",
                          IF NUM-ENTRIES(pcLine, gcTab) >= 6 THEN fromWire(ENTRY(6, pcLine, gcTab)) ELSE "",
                          wireTail(pcLine, 7)).
        END.
        WHEN "SCHEMA" THEN
            RUN schemaImage(fromWire(ENTRY(3, pcLine, gcTab)),
                            INTEGER(fromWire(ENTRY(4, pcLine, gcTab))),
                            INTEGER(fromWire(ENTRY(5, pcLine, gcTab)))).
        WHEN "RAWDIGEST" THEN
            RUN rawDigest(fromWire(ENTRY(3, pcLine, gcTab)),
                          INTEGER(fromWire(ENTRY(4, pcLine, gcTab))),
                          INTEGER(fromWire(ENTRY(5, pcLine, gcTab))),
                          INTEGER(fromWire(ENTRY(6, pcLine, gcTab)))).
        WHEN "FINGERPRINT" THEN RUN fingerprint(fromWire(ENTRY(3, pcLine, gcTab))).
        WHEN "STAMPS" THEN RUN tableStamps(fromWire(ENTRY(3, pcLine, gcTab))).
        WHEN "HASH" THEN RUN hashOne(fromWire(ENTRY(3, pcLine, gcTab)), fromWire(ENTRY(4, pcLine, gcTab))).
        WHEN "HASHSET" THEN RUN hashSet(fromWire(ENTRY(3, pcLine, gcTab)), INTEGER(fromWire(ENTRY(4, pcLine, gcTab)))).
        WHEN "HASHTREE" THEN RUN hashTree(fromWire(ENTRY(3, pcLine, gcTab)), fromWire(ENTRY(4, pcLine, gcTab)), INT64(fromWire(ENTRY(5, pcLine, gcTab))), INT64(fromWire(ENTRY(6, pcLine, gcTab)))).
        WHEN "PROPATH" THEN RUN onPropath(pcLine).
        WHEN "OPTIONS" THEN RUN onOptions(pcLine).
        WHEN "COMPILE" THEN RUN compileRequest(pcLine).
        WHEN "VIEW" THEN RUN viewRequest(pcLine).
        WHEN "SCRATCH" THEN DO:
            gcScratch = wireTail(pcLine, 4).
            RUN sendLine("OK" + gcTab + toWire(fromWire(ENTRY(3, pcLine, gcTab)))).
        END.
        WHEN "DUMPDF" THEN
            RUN dumpRequest(fromWire(ENTRY(3, pcLine, gcTab)), fromWire(ENTRY(4, pcLine, gcTab)),
                            fromWire(ENTRY(5, pcLine, gcTab))).
        WHEN "LOADDF" THEN
            RUN loadRequest(fromWire(ENTRY(3, pcLine, gcTab)), fromWire(ENTRY(4, pcLine, gcTab)),
                            fromWire(ENTRY(5, pcLine, gcTab))).
        WHEN "PING" THEN RUN sendLine("PONG" + gcTab + toWire(fromWire(ENTRY(3, pcLine, gcTab)))).
        WHEN "QUIT" THEN DO:
            RUN sendLine("BYE").
            glQuit = TRUE.
        END.
        OTHERWISE RUN failWith("unsupported request " + cType).
    END CASE.
END PROCEDURE.

/* Main block. End of input ends the loop, so a worker whose parent died
   quits at its next read. */
DEFINE VARIABLE cLine AS CHARACTER NO-UNDO.

DEFINE VARIABLE iSafe AS INTEGER NO-UNDO.
DO iSafe = 32 TO 126:
    IF iSafe <> 37 THEN gcSafe = gcSafe + CHR(iSafe).
END.
gcTab = CHR(9).
gcStartPath = PROPATH.
RUN setupCompile.

/* Standard input. Another system reads it as the file /dev/stdin. OpenEdge
   12.8 on Windows gives the lines of standard input to the unnamed input
   stream of a batch session, and has no such file, so each IMPORT below reads
   that stream there. */
IF OPSYS <> "WIN32" THEN INPUT STREAM sIn FROM VALUE("/dev/stdin").

mainLoop:
REPEAT ON ENDKEY UNDO mainLoop, LEAVE mainLoop
       ON ERROR UNDO mainLoop, LEAVE mainLoop:
    IF OPSYS = "WIN32" THEN IMPORT UNFORMATTED cLine.
    ELSE IMPORT STREAM sIn UNFORMATTED cLine.
    cLine = RIGHT-TRIM(cLine, CHR(13)).
    RUN dispatch(cLine) NO-ERROR.
    IF ERROR-STATUS:ERROR THEN DO:
        RUN failWith(IF ERROR-STATUS:NUM-MESSAGES > 0 THEN ERROR-STATUS:GET-MESSAGE(1) ELSE "error").
    END.
    IF glQuit THEN LEAVE mainLoop.
END.

QUIT.
