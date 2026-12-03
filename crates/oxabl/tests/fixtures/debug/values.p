DEFINE TEMP-TABLE ttOrder NO-UNDO
    FIELD ordNum  AS INTEGER
    FIELD ordName AS CHARACTER
    FIELD ordAmt  AS DECIMAL
    INDEX ix1 IS PRIMARY UNIQUE ordNum.
DEFINE DATASET dsOrder FOR ttOrder.
DEFINE BUFFER bOrder FOR ttOrder.
DEFINE VARIABLE iCount  AS INTEGER   NO-UNDO.
DEFINE VARIABLE iOut    AS INTEGER   NO-UNDO.
DEFINE VARIABLE cText   AS CHARACTER NO-UNDO.
DEFINE VARIABLE lFlag   AS LOGICAL   NO-UNDO.
DEFINE VARIABLE dRate   AS DECIMAL   NO-UNDO.
DEFINE VARIABLE aInt    AS INTEGER   NO-UNDO EXTENT 3.
DEFINE VARIABLE aBig    AS INTEGER   NO-UNDO EXTENT 1500.
DEFINE VARIABLE oHolder AS Holder    NO-UNDO.

PROCEDURE sub1:
    DEFINE INPUT  PARAMETER ipName AS CHARACTER NO-UNDO.
    DEFINE OUTPUT PARAMETER opNum  AS INTEGER   NO-UNDO.
    DEFINE VARIABLE iLocal AS INTEGER NO-UNDO.
    iLocal = 7.
    opNum = 8.
END PROCEDURE.

iCount = 1.
cText = "alpha;beta".
lFlag = TRUE.
dRate = 2.5.
aInt[1] = 10.
aInt[2] = 20.
CREATE ttOrder.
ASSIGN ttOrder.ordNum = 1 ttOrder.ordName = "first" ttOrder.ordAmt = 10.5.
CREATE ttOrder.
ASSIGN ttOrder.ordNum = 2 ttOrder.ordName = "second" ttOrder.ordAmt = 20.25.
oHolder = NEW Holder("holder").
oHolder:Describe("pre-").
RUN sub1 (INPUT "abc", OUTPUT iOut).
iCount = iCount + 1.
MESSAGE "values done" iCount.
RUN sub2 (INPUT TABLE ttOrder).

PROCEDURE sub2:
    DEFINE INPUT PARAMETER TABLE FOR ttOrder.
    DEFINE VARIABLE iSeen AS INTEGER NO-UNDO.
    iSeen = 1.
END PROCEDURE.
