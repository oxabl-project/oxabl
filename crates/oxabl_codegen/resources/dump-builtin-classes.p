/* dump-builtin-classes.p -- reflect the built-in classes of the AVM and write
   their facts to a text file, one fact on each line, fields separated by a TAB.

   The dump is the input of `cargo run -p oxabl_codegen -- builtin-catalog`.
   The form of each line is in docs/design/builtin-catalog.md, "The dump".
   Run it through `cargo run -p oxabl_codegen -- builtin-reflect`: the command
   embeds this program, sets the PROPATH and the three variables below.

     OXABL_REFLECT_LIST  the types to reflect, one name for each line; a
                         generic type has its documented parameters
                         (`Progress.Collections.HashMap<K,V>`)
     OXABL_REFLECT_OUT   the dump to write
     DLC                 the installation (its `version` file gives the release)

   A type that does not load (message 15287) gives a NOTLOADED line. Any other
   error ends the program with a message, before the END line, and removes the
   dump. */

BLOCK-LEVEL ON ERROR UNDO, THROW.

USING Progress.Reflect.DataType.
USING Progress.Reflect.Flags.

&SCOPED-DEFINE TAB CHR(9)
&SCOPED-DEFINE MAX-TYPES 3000
&SCOPED-DEFINE NOT-LOADED 15287
&SCOPED-DEFINE SENTINELS-A "Progress.Lang.AppError,Progress.Lang.SysError,Progress.Lang.SoapFaultError"
&SCOPED-DEFINE SENTINELS-B "Progress.Json.ObjectModel.JsonObject,Progress.Json.ObjectModel.JsonArray,Progress.Lang.ParameterList"

DEFINE STREAM sDump.

/* The types to reflect, in the order of the list; the closure adds to it. */
DEFINE TEMP-TABLE ttReq NO-UNDO
  FIELD iSeq  AS INTEGER
  FIELD cName AS CHARACTER
  FIELD cForm AS CHARACTER
  INDEX ixSeq IS UNIQUE PRIMARY iSeq.

/* Every type name that was asked for or is on the list, without its
   parameters. The index folds the case, as the catalog does. */
DEFINE TEMP-TABLE ttSeen NO-UNDO
  FIELD cName AS CHARACTER
  INDEX ixName IS UNIQUE PRIMARY cName.

DEFINE VARIABLE cList  AS CHARACTER NO-UNDO.
DEFINE VARIABLE cOut   AS CHARACTER NO-UNDO.
DEFINE VARIABLE cDlc   AS CHARACTER NO-UNDO.
DEFINE VARIABLE cLine  AS CHARACTER NO-UNDO.
DEFINE VARIABLE cBase  AS CHARACTER NO-UNDO.
DEFINE VARIABLE iNext  AS INTEGER   NO-UNDO.
DEFINE VARIABLE iLast  AS INTEGER   NO-UNDO.
DEFINE VARIABLE iTypes AS INTEGER   NO-UNDO.
DEFINE VARIABLE iBare  AS INTEGER   NO-UNDO.
DEFINE VARIABLE iRun   AS INTEGER   NO-UNDO.
DEFINE VARIABLE iParam AS INTEGER   NO-UNDO.
DEFINE VARIABLE lDone  AS LOGICAL   NO-UNDO.

/* A value that goes in a field of the dump: it must be known, not empty and
   free of the characters that end a field or a line. */
FUNCTION Checked RETURNS CHARACTER (INPUT pcValue AS CHARACTER, INPUT pcWhat AS CHARACTER):
  IF pcValue EQ ? OR pcValue EQ "" THEN
    UNDO, THROW NEW Progress.Lang.AppError(SUBSTITUTE("&1 is empty", pcWhat), 0).
  IF INDEX(pcValue, CHR(9)) GT 0 OR INDEX(pcValue, CHR(10)) GT 0
     OR INDEX(pcValue, CHR(13)) GT 0 THEN
    UNDO, THROW NEW Progress.Lang.AppError(SUBSTITUTE("&1 holds a TAB or a line end", pcWhat), 0).
  RETURN pcValue.
END FUNCTION.

/* A name inside a list or a type text: it must not hold the separators of
   the dump either. */
FUNCTION Word RETURNS CHARACTER (INPUT pcValue AS CHARACTER, INPUT pcWhat AS CHARACTER):
  Checked(pcValue, pcWhat).
  IF INDEX(pcValue, ":") GT 0 OR INDEX(pcValue, ";") GT 0 OR INDEX(pcValue, " ") GT 0 THEN
    UNDO, THROW NEW Progress.Lang.AppError(SUBSTITUTE("&1 `&2` holds a separator", pcWhat, pcValue), 0).
  RETURN pcValue.
END FUNCTION.

/* A class name. A .NET generic type comes with the assembly of each argument,
   which holds separators: that list is left out. */
FUNCTION ClassName RETURNS CHARACTER (INPUT pcValue AS CHARACTER, INPUT pcWhat AS CHARACTER):
  DEFINE VARIABLE iTick  AS INTEGER   NO-UNDO.
  DEFINE VARIABLE iArgs  AS INTEGER   NO-UNDO.
  DEFINE VARIABLE cArray AS CHARACTER NO-UNDO.
  IF pcValue BEGINS "System." THEN DO:
    ASSIGN iTick = INDEX(pcValue, "`").
    IF iTick GT 0 THEN ASSIGN iArgs = INDEX(pcValue, "[[", iTick).
    IF iArgs GT 0 THEN DO:
      IF SUBSTRING(pcValue, LENGTH(pcValue) - 3) EQ "]][]" THEN ASSIGN cArray = "[]".
      ASSIGN pcValue = SUBSTRING(pcValue, 1, iArgs - 1) + cArray.
    END.
  END.
  RETURN Word(pcValue, pcWhat).
END FUNCTION.

FUNCTION ExtentText RETURNS CHARACTER (INPUT piExtent AS INT64):
  IF piExtent EQ ? THEN RETURN "?".
  RETURN STRING(piExtent).
END FUNCTION.

/* `<DataType>:<DataTypeName or ->:<Extent>`. Only an Object has a class name.
   A .NET array (`X[]`) is an array of `X` to the ABL. */
FUNCTION TypeText RETURNS CHARACTER (INPUT poType AS DataType,
                                     INPUT pcName AS CHARACTER,
                                     INPUT piExtent AS INT64):
  DEFINE VARIABLE cType AS CHARACTER NO-UNDO.
  IF NOT VALID-OBJECT(poType) THEN
    UNDO, THROW NEW Progress.Lang.AppError("a member has no data type", 0).
  ASSIGN cType = Word(poType:ToString(), "a data type").
  IF cType EQ "Object" AND pcName MATCHES "*[]" THEN
    ASSIGN pcName   = SUBSTRING(pcName, 1, LENGTH(pcName) - 2)
           piExtent = ?.
  IF cType EQ "Object" THEN
    RETURN SUBSTITUTE("&1:&2:&3", cType, ClassName(pcName, "a class name"), ExtentText(piExtent)).
  IF pcName NE ? AND pcName NE "" THEN
    UNDO, THROW NEW Progress.Lang.AppError(SUBSTITUTE("the data type `&1` has a class name", cType), 0).
  RETURN SUBSTITUTE("&1:-:&2", cType, ExtentText(piExtent)).
END FUNCTION.

/* A list of `<Mode>:<Name>:<type>` separated by `;`, or `-`. The mode is the
   names of the ParameterMode values that are set; a BUFFER has none. */
FUNCTION ParamsText RETURNS CHARACTER (INPUT poParams AS Progress.Reflect.Parameter EXTENT):
  DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cMode AS CHARACTER NO-UNDO.
  DEFINE VARIABLE i     AS INTEGER   NO-UNDO.
  IF EXTENT(poParams) EQ ? OR EXTENT(poParams) EQ 0 THEN RETURN "-".
  DO i = 1 TO EXTENT(poParams):
    IF NOT VALID-OBJECT(poParams[i]:Mode) THEN
      UNDO, THROW NEW Progress.Lang.AppError("a parameter has no mode", 0).
    ASSIGN cMode = poParams[i]:Mode:ToString().
    IF cMode NE "" THEN Word(cMode, "a parameter mode").
    ASSIGN cText = cText + (IF i GT 1 THEN ";" ELSE "")
                 + SUBSTITUTE("&1:&2:&3", cMode, Word(poParams[i]:Name, "a parameter name"),
                              TypeText(poParams[i]:DataType, poParams[i]:DataTypeName,
                                       poParams[i]:Extent)).
  END.
  RETURN cText.
END FUNCTION.

FUNCTION FlagsText RETURNS CHARACTER (INPUT plStatic AS LOGICAL, INPUT plAbstract AS LOGICAL,
                                      INPUT plFinal AS LOGICAL, INPUT plOverride AS LOGICAL):
  DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
  IF plStatic   THEN ASSIGN cText = cText + ",static".
  IF plAbstract THEN ASSIGN cText = cText + ",abstract".
  IF plFinal    THEN ASSIGN cText = cText + ",final".
  IF plOverride THEN ASSIGN cText = cText + ",override".
  IF cText EQ "" THEN RETURN "-".
  RETURN SUBSTRING(cText, 2).
END FUNCTION.

/* A class name that a reflected type names. A name that is not on the list
   and was not asked for yet becomes a request of its own, so the catalog holds
   every class it names. The name may have type arguments: each class in it
   counts. A .NET type is not in the catalog. */
FUNCTION NoteType RETURNS LOGICAL (INPUT pcName AS CHARACTER):
  DEFINE BUFFER bReq  FOR ttReq.
  DEFINE BUFFER bSeen FOR ttSeen.
  DEFINE VARIABLE cWords AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cWord  AS CHARACTER NO-UNDO.
  DEFINE VARIABLE i      AS INTEGER   NO-UNDO.
  IF pcName EQ ? OR pcName EQ "" OR pcName BEGINS "System." THEN RETURN FALSE.
  ASSIGN cWords = REPLACE(REPLACE(pcName, "<", ","), ">", ",").
  DO i = 1 TO NUM-ENTRIES(cWords):
    ASSIGN cWord = REPLACE(ENTRY(i, cWords), "[]", "").
    IF cWord EQ "" OR cWord BEGINS "System."
       OR CAN-FIND(bSeen WHERE bSeen.cName EQ cWord) THEN NEXT.
    CREATE bSeen.
    ASSIGN bSeen.cName = cWord.
    CREATE bReq.
    ASSIGN iLast       = iLast + 1
           bReq.iSeq   = iLast
           bReq.cName  = cWord
           bReq.cForm  = "closure".
  END.
  RETURN TRUE.
END FUNCTION.

/* The class names of the parameters go in the closure. */
PROCEDURE NoteParams:
  DEFINE INPUT PARAMETER poParams AS Progress.Reflect.Parameter NO-UNDO EXTENT.
  DEFINE VARIABLE i AS INTEGER NO-UNDO.
  IF EXTENT(poParams) EQ ? THEN RETURN.
  DO i = 1 TO EXTENT(poParams):
    NoteType(poParams[i]:DataTypeName).
  END.
END PROCEDURE.

/* The constructors, methods, properties, events and variables that the type
   declares, with the private and package members as HIDDEN lines. */
PROCEDURE DumpMembers:
  DEFINE INPUT PARAMETER poClass  AS Progress.Lang.Class NO-UNDO.
  DEFINE INPUT PARAMETER pcSimple AS CHARACTER NO-UNDO.

  DEFINE VARIABLE oK      AS Progress.Reflect.Constructor NO-UNDO EXTENT.
  DEFINE VARIABLE oM      AS Progress.Reflect.Method      NO-UNDO EXTENT.
  DEFINE VARIABLE oP      AS Progress.Reflect.Property    NO-UNDO EXTENT.
  DEFINE VARIABLE oE      AS Progress.Reflect.Event       NO-UNDO EXTENT.
  DEFINE VARIABLE oV      AS Progress.Reflect.Variable    NO-UNDO EXTENT.
  DEFINE VARIABLE fMember AS Flags     NO-UNDO.
  DEFINE VARIABLE fCtor   AS Flags     NO-UNDO.
  DEFINE VARIABLE cAccess AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cGet    AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cSet    AS CHARACTER NO-UNDO.
  DEFINE VARIABLE lListed AS LOGICAL   NO-UNDO.
  DEFINE VARIABLE i       AS INTEGER   NO-UNDO.

  /* Every access, and only what the type declares: the inherited members are
     the supertype's own lines. */
  ASSIGN fMember = Flags:Public OR Flags:Protected OR Flags:Private
                   OR Flags:Package-Private OR Flags:Package-Protected
                   OR Flags:Instance OR Flags:Static OR Flags:DeclaredOnly.
  /* A static constructor is an error (18042). */
  ASSIGN fCtor = fMember:UnsetFlag(Flags:Static).

  ASSIGN oK = poClass:GetConstructors(fCtor).
  DO i = 1 TO EXTENT(oK):
    ASSIGN cAccess = Word(oK[i]:AccessMode:ToString(), "an access mode").
    ASSIGN lListed = cAccess EQ "Public" OR cAccess EQ "Protected".
    IF lListed THEN DO:
      RUN NoteParams(oK[i]:GetParameters()).
      PUT STREAM sDump UNFORMATTED "CONSTRUCTOR" {&TAB} cAccess {&TAB}
        ParamsText(oK[i]:GetParameters()) SKIP.
    END.
    ELSE
      PUT STREAM sDump UNFORMATTED "HIDDEN" {&TAB} "constructor" {&TAB}
        Word(pcSimple, "a type name") {&TAB} cAccess SKIP.
  END.

  ASSIGN oM = poClass:GetMethods(fMember).
  DO i = 1 TO EXTENT(oM):
    ASSIGN cAccess = Word(oM[i]:AccessMode:ToString(), "an access mode").
    ASSIGN lListed = cAccess EQ "Public" OR cAccess EQ "Protected".
    IF lListed THEN DO:
      NoteType(oM[i]:ReturnTypeName).
      RUN NoteParams(oM[i]:GetParameters()).
      PUT STREAM sDump UNFORMATTED "METHOD" {&TAB} Word(oM[i]:Name, "a method name") {&TAB} cAccess {&TAB}
        FlagsText(oM[i]:IsStatic, oM[i]:IsAbstract, oM[i]:IsFinal, oM[i]:IsOverride) {&TAB}
        TypeText(oM[i]:ReturnType, oM[i]:ReturnTypeName, oM[i]:ReturnExtent) {&TAB}
        ParamsText(oM[i]:GetParameters()) SKIP.
    END.
    ELSE
      PUT STREAM sDump UNFORMATTED "HIDDEN" {&TAB} "method" {&TAB}
        Word(oM[i]:Name, "a method name") {&TAB} cAccess SKIP.
  END.

  ASSIGN oP = poClass:GetProperties(fMember).
  DO i = 1 TO EXTENT(oP):
    ASSIGN cAccess = Word(oP[i]:AccessMode:ToString(), "an access mode").
    ASSIGN lListed = cAccess EQ "Public" OR cAccess EQ "Protected".
    IF lListed THEN DO:
      /* A property with no getter or no setter has no access for it. */
      ASSIGN cGet = "-"
             cSet = "-".
      IF oP[i]:CanRead THEN
        ASSIGN cGet = Word(oP[i]:GetterAccessMode:ToString(), "a getter access").
      IF oP[i]:CanWrite THEN
        ASSIGN cSet = Word(oP[i]:SetterAccessMode:ToString(), "a setter access").
      NoteType(oP[i]:DataTypeName).
      PUT STREAM sDump UNFORMATTED "PROPERTY" {&TAB} Word(oP[i]:Name, "a property name") {&TAB} cAccess {&TAB}
        FlagsText(oP[i]:IsStatic, oP[i]:IsAbstract, oP[i]:IsFinal, oP[i]:IsOverride) {&TAB}
        TypeText(oP[i]:DataType, oP[i]:DataTypeName, oP[i]:Extent) {&TAB}
        cGet {&TAB} cSet SKIP.
    END.
    ELSE
      PUT STREAM sDump UNFORMATTED "HIDDEN" {&TAB} "property" {&TAB}
        Word(oP[i]:Name, "a property name") {&TAB} cAccess SKIP.
  END.

  ASSIGN oE = poClass:GetEvents(fMember).
  DO i = 1 TO EXTENT(oE):
    ASSIGN cAccess = Word(oE[i]:AccessMode:ToString(), "an access mode").
    ASSIGN lListed = cAccess EQ "Public" OR cAccess EQ "Protected".
    IF lListed THEN DO:
      RUN NoteParams(oE[i]:GetHandlerParameters()).
      PUT STREAM sDump UNFORMATTED "EVENT" {&TAB} Word(oE[i]:Name, "an event name") {&TAB} cAccess {&TAB}
        FlagsText(oE[i]:IsStatic, oE[i]:IsAbstract, FALSE, oE[i]:IsOverride) {&TAB}
        ParamsText(oE[i]:GetHandlerParameters()) SKIP.
    END.
    ELSE
      PUT STREAM sDump UNFORMATTED "HIDDEN" {&TAB} "event" {&TAB}
        Word(oE[i]:Name, "an event name") {&TAB} cAccess SKIP.
  END.

  ASSIGN oV = poClass:GetVariables(fMember).
  DO i = 1 TO EXTENT(oV):
    ASSIGN cAccess = Word(oV[i]:AccessMode:ToString(), "an access mode").
    ASSIGN lListed = cAccess EQ "Public" OR cAccess EQ "Protected".
    IF lListed THEN DO:
      NoteType(oV[i]:DataTypeName).
      PUT STREAM sDump UNFORMATTED "VARIABLE" {&TAB} Word(oV[i]:Name, "a variable name") {&TAB} cAccess {&TAB}
        FlagsText(oV[i]:IsStatic, FALSE, FALSE, FALSE) {&TAB}
        TypeText(oV[i]:DataType, oV[i]:DataTypeName, oV[i]:Extent) SKIP.
    END.
    ELSE
      PUT STREAM sDump UNFORMATTED "HIDDEN" {&TAB} "variable" {&TAB}
        Word(oV[i]:Name, "a variable name") {&TAB} cAccess SKIP.
  END.
END PROCEDURE.

/* One group of the dump: a REQUEST line, then a NOTLOADED line or a TYPE line
   with its member lines. `piNotLoaded` is the message number when the type does
   not load, and 0 when it does. */
PROCEDURE Reflect:
  DEFINE INPUT  PARAMETER pcAsked     AS CHARACTER NO-UNDO.
  DEFINE INPUT  PARAMETER pcForm      AS CHARACTER NO-UNDO.
  DEFINE INPUT  PARAMETER pcLoad      AS CHARACTER NO-UNDO.
  DEFINE OUTPUT PARAMETER piNotLoaded AS INTEGER   NO-UNDO.

  DEFINE VARIABLE oClass  AS Progress.Lang.Class NO-UNDO.
  DEFINE VARIABLE oIface  AS Progress.Lang.Class NO-UNDO EXTENT.
  DEFINE VARIABLE cBare   AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cKind   AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cFlags  AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cSuper  AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cNames  AS CHARACTER NO-UNDO.
  DEFINE VARIABLE cValues AS CHARACTER NO-UNDO.
  DEFINE VARIABLE i       AS INTEGER   NO-UNDO.

  IF iTypes GE {&MAX-TYPES} THEN
    UNDO, THROW NEW Progress.Lang.AppError(SUBSTITUTE("more than &1 types", {&MAX-TYPES}), 0).

  ASSIGN cBare = ENTRY(1, pcLoad, "<").
  PUT STREAM sDump UNFORMATTED "REQUEST" {&TAB} Word(pcAsked, "a request") {&TAB} pcForm SKIP.

  DO ON ERROR UNDO, THROW:
    ASSIGN oClass = Progress.Lang.Class:GetClass(pcLoad).
    CATCH eLoad AS Progress.Lang.Error:
      IF eLoad:GetMessageNum(1) NE {&NOT-LOADED} THEN UNDO, THROW eLoad.
      ASSIGN piNotLoaded = eLoad:GetMessageNum(1).
    END CATCH.
  END.
  IF piNotLoaded NE 0 THEN DO:
    PUT STREAM sDump UNFORMATTED "NOTLOADED" {&TAB} Word(cBare, "a type name") {&TAB} piNotLoaded SKIP.
    RETURN.
  END.
  IF NOT VALID-OBJECT(oClass) THEN
    UNDO, THROW NEW Progress.Lang.AppError(SUBSTITUTE("`&1` gave no class and no error", pcLoad), 0).
  /* The class must be the one that was asked for, or the groups of the dump
     would not match their requests. */
  IF oClass:TypeName NE pcLoad THEN
    UNDO, THROW NEW Progress.Lang.AppError(
      SUBSTITUTE("`&1` loaded `&2`", pcLoad, oClass:TypeName), 0).

  /* The bare run and the two closed runs of a generic type need its documented
     parameters, which only the list has. */
  IF pcForm EQ "closure" AND oClass:IsGeneric() THEN
    UNDO, THROW NEW Progress.Lang.AppError(
      SUBSTITUTE("\`&1\` is generic and is not on the list", pcLoad), 0).

  ASSIGN iTypes = iTypes + 1.

  IF oClass:IsInterface() THEN ASSIGN cKind = "interface".
  ELSE IF oClass:IsEnum() OR oClass:IsFlagsEnum() THEN ASSIGN cKind = "enum".
  ELSE ASSIGN cKind = "class".

  /* In the fixed order of the note. */
  IF oClass:IsAbstract()     THEN ASSIGN cFlags = cFlags + ",abstract".
  IF oClass:IsFinal()        THEN ASSIGN cFlags = cFlags + ",final".
  IF oClass:IsFlagsEnum()    THEN ASSIGN cFlags = cFlags + ",flagsenum".
  IF oClass:IsGeneric()      THEN ASSIGN cFlags = cFlags + ",generic".
  IF oClass:IsSerializable() THEN ASSIGN cFlags = cFlags + ",serializable".
  IF oClass:HasStatics()     THEN ASSIGN cFlags = cFlags + ",statics".
  IF oClass:IsInstantiable() THEN ASSIGN cFlags = cFlags + ",instantiable".
  IF cFlags EQ "" THEN ASSIGN cFlags = "-".
  ELSE ASSIGN cFlags = SUBSTRING(cFlags, 2).

  IF VALID-OBJECT(oClass:SuperClass) THEN DO:
    ASSIGN cSuper = ClassName(oClass:SuperClass:TypeName, "a superclass").
    NoteType(cSuper).
  END.
  ELSE ASSIGN cSuper = "-".

  PUT STREAM sDump UNFORMATTED "TYPE" {&TAB} Word(oClass:TypeName, "a type name") {&TAB} cKind {&TAB}
    cFlags {&TAB} cSuper SKIP.

  ASSIGN oIface = oClass:GetInterfaces().
  DO i = 1 TO EXTENT(oIface):
    NoteType(oIface[i]:TypeName).
    PUT STREAM sDump UNFORMATTED "IMPLEMENTS" {&TAB} ClassName(oIface[i]:TypeName, "an interface") SKIP.
  END.

  IF cKind EQ "enum" THEN DO:
    ASSIGN cNames  = oClass:GetEnumNames()
           cValues = oClass:GetEnumValues().
    IF cNames EQ ? OR cValues EQ ? OR NUM-ENTRIES(cNames) NE NUM-ENTRIES(cValues) THEN
      UNDO, THROW NEW Progress.Lang.AppError(
        SUBSTITUTE("the names and values of `&1` do not match", pcLoad), 0).
    DO i = 1 TO NUM-ENTRIES(cNames):
      /* INT64 stops the program on a value that is not a number. */
      PUT STREAM sDump UNFORMATTED "ENUM" {&TAB} Word(ENTRY(i, cNames), "an enum name") {&TAB}
        INT64(ENTRY(i, cValues)) SKIP.
    END.
  END.

  RUN DumpMembers(oClass, ENTRY(NUM-ENTRIES(cBare, "."), cBare, ".")).
END PROCEDURE.

/* The closed name of a generic type: its sentinel classes in the parameters. */
FUNCTION ClosedName RETURNS CHARACTER (INPUT pcBase AS CHARACTER,
                                       INPUT pcSentinels AS CHARACTER,
                                       INPUT piParams AS INTEGER):
  DEFINE VARIABLE cArgs AS CHARACTER NO-UNDO.
  DEFINE VARIABLE i     AS INTEGER   NO-UNDO.
  DO i = 1 TO piParams:
    ASSIGN cArgs = cArgs + (IF i GT 1 THEN "," ELSE "") + ENTRY(i, pcSentinels).
  END.
  RETURN SUBSTITUTE("&1<&2>", pcBase, cArgs).
END FUNCTION.

/* ---- main ---- */

ASSIGN cList = OS-GETENV("OXABL_REFLECT_LIST")
       cOut  = OS-GETENV("OXABL_REFLECT_OUT")
       cDlc  = OS-GETENV("DLC").

IF cOut EQ ? OR cOut EQ "" THEN DO:
  MESSAGE "dump-builtin-classes.p: set OXABL_REFLECT_OUT".
  QUIT.
END.

/* A named stream, so that anything the runtime prints on its own cannot land
   in the dump. */
OUTPUT STREAM sDump TO VALUE(cOut).

DO ON ERROR UNDO, THROW:
  IF cList EQ ? OR cList EQ "" OR cDlc EQ ? OR cDlc EQ "" THEN
    UNDO, THROW NEW Progress.Lang.AppError("set OXABL_REFLECT_LIST and DLC", 0).

  /* The list. */
  INPUT FROM VALUE(cList).
  REPEAT:
    IMPORT UNFORMATTED cLine.
    ASSIGN cLine = TRIM(cLine).
    IF cLine EQ "" THEN NEXT.
    ASSIGN cBase = ENTRY(1, cLine, "<").
    Word(cBase, "a listed name").
    IF CAN-FIND(ttSeen WHERE ttSeen.cName EQ cBase) THEN
      UNDO, THROW NEW Progress.Lang.AppError(SUBSTITUTE("`&1` is on the list twice", cBase), 0).
    CREATE ttSeen.
    ASSIGN ttSeen.cName = cBase.
    CREATE ttReq.
    ASSIGN iLast       = iLast + 1
           ttReq.iSeq  = iLast
           ttReq.cName = cLine
           ttReq.cForm = "plain".
  END.
  INPUT CLOSE.
  IF iLast EQ 0 THEN UNDO, THROW NEW Progress.Lang.AppError("the list is empty", 0).

  /* The header. `OPENEDGE` is the first line of `$DLC/version`. */
  INPUT FROM VALUE(cDlc + "/version").
  IMPORT UNFORMATTED cLine.
  INPUT CLOSE.
  PUT STREAM sDump UNFORMATTED
    "OXABL-REFLECT" {&TAB} "1" SKIP
    "OPENEDGE" {&TAB} Checked(TRIM(cLine), "the release") SKIP
    "PROVERSION" {&TAB} Checked(PROVERSION, "the version") SKIP
    "PROPATH" {&TAB} Checked(PROPATH, "the PROPATH") SKIP.

  ASSIGN iNext = 1.
  DO WHILE iNext LE iLast:
    FIND ttReq WHERE ttReq.iSeq EQ iNext NO-LOCK.
    ASSIGN iNext = iNext + 1
           cBase = ENTRY(1, ttReq.cName, "<").

    IF INDEX(ttReq.cName, "<") EQ 0 THEN DO:
      RUN Reflect(ttReq.cName, ttReq.cForm, ttReq.cName, OUTPUT iBare).
      NEXT.
    END.

    /* A generic type: the bare name, then a closed name for each list of
       sentinels. The bare run gives the members; the closed runs say which
       positions are type parameters. */
    ASSIGN iParam = NUM-ENTRIES(SUBSTRING(ttReq.cName, INDEX(ttReq.cName, "<")), ",").
    IF iParam LT 1 OR iParam GT 3 THEN
      UNDO, THROW NEW Progress.Lang.AppError(
        SUBSTITUTE("`&1` has more than 3 type parameters", ttReq.cName), 0).
    RUN Reflect(ttReq.cName, "bare", cBase, OUTPUT iBare).
    DO iRun = 1 TO 2:
      IF iBare NE 0 THEN DO:
        PUT STREAM sDump UNFORMATTED
          "REQUEST" {&TAB} Word(ttReq.cName, "a request") {&TAB} (IF iRun EQ 1 THEN "closed-a" ELSE "closed-b") SKIP
          "NOTLOADED" {&TAB} cBase {&TAB} iBare SKIP.
        NEXT.
      END.
      RUN Reflect(ttReq.cName, (IF iRun EQ 1 THEN "closed-a" ELSE "closed-b"),
                  ClosedName(cBase, (IF iRun EQ 1 THEN {&SENTINELS-A} ELSE {&SENTINELS-B}), iParam),
                  OUTPUT iBare).
      /* A type that loads bare must load with arguments. */
      IF iBare NE 0 THEN
        UNDO, THROW NEW Progress.Lang.AppError(
          SUBSTITUTE("`&1` loads bare and not closed", cBase), 0).
    END.
  END.

  /* A trailer that the import requires. Without it a dump that a runtime
     error cut short cannot be told from a complete one. */
  PUT STREAM sDump UNFORMATTED "END" {&TAB} iTypes SKIP.
  ASSIGN lDone = TRUE.

  CATCH eAny AS Progress.Lang.Error:
    DEFINE VARIABLE iMsg AS INTEGER NO-UNDO.
    MESSAGE "dump-builtin-classes.p failed at request" (iNext - 1) "of" iLast.
    DO iMsg = 1 TO eAny:NumMessages:
      MESSAGE eAny:GetMessage(iMsg) "(" eAny:GetMessageNum(iMsg) ")".
    END.
  END CATCH.
END.

OUTPUT STREAM sDump CLOSE.

/* `QUIT` has no exit code: `builtin-reflect` reads the END line. A failed run also
   leaves no dump behind. */
IF NOT lDone THEN OS-DELETE VALUE(cOut).

QUIT.
