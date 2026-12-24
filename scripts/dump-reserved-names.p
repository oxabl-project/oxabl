/* dump-reserved-names.p -- compile `DEFINE VARIABLE <name>` for each word of
   OXABL_NAMES_IN and each of its prefixes of two characters or more.

   OXABL_NAMES_OUT gets every refused word, and every word of the input that
   compiles. Used by scripts/gen-reserved-names.sh. */

ROUTINE-LEVEL ON ERROR UNDO, THROW.

DEFINE TEMP-TABLE ttName NO-UNDO
  FIELD cName   AS CHARACTER
  FIELD lListed AS LOGICAL
  INDEX byName IS PRIMARY UNIQUE cName.

DEFINE STREAM sIn.
DEFINE STREAM sProgram.
DEFINE STREAM sOut.

DEFINE VARIABLE cWord    AS CHARACTER NO-UNDO.
DEFINE VARIABLE cProgram AS CHARACTER NO-UNDO INITIAL "name.p":U.
DEFINE VARIABLE iLength  AS INTEGER   NO-UNDO.

INPUT STREAM sIn FROM VALUE(OS-GETENV("OXABL_NAMES_IN":U)).
REPEAT:
  IMPORT STREAM sIn UNFORMATTED cWord.
  DO iLength = 2 TO LENGTH(cWord):
    FIND ttName WHERE ttName.cName = SUBSTRING(cWord, 1, iLength) NO-ERROR.
    IF NOT AVAILABLE ttName THEN DO:
      CREATE ttName.
      ttName.cName = SUBSTRING(cWord, 1, iLength).
    END.
    IF iLength = LENGTH(cWord) THEN ttName.lListed = TRUE.
  END.
END.
INPUT STREAM sIn CLOSE.

OUTPUT STREAM sOut TO VALUE(OS-GETENV("OXABL_NAMES_OUT":U)).
FOR EACH ttName:
  OUTPUT STREAM sProgram TO VALUE(cProgram).
  PUT STREAM sProgram UNFORMATTED
    "DEFINE VARIABLE " ttName.cName " AS INTEGER NO-UNDO." SKIP.
  OUTPUT STREAM sProgram CLOSE.
  COMPILE VALUE(cProgram) SAVE=FALSE NO-ERROR.
  IF COMPILER:ERROR THEN
    PUT STREAM sOut UNFORMATTED ttName.cName " " COMPILER:GET-NUMBER(1) SKIP.
  ELSE IF ttName.lListed THEN
    PUT STREAM sOut UNFORMATTED ttName.cName " ok" SKIP.
END.
OUTPUT STREAM sOut CLOSE.

QUIT.
