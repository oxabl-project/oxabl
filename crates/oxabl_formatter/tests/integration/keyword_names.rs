//! Unreserved keywords (`image`, `menu`, `server`, ...) are recased only where
//! they are used as keywords, never where they name something.

use oxabl_formatter::format;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_style::{KeywordCase, StyleGuide};

fn fmt(src: &str, case: KeywordCase) -> String {
    let tokens = tokenize(src);
    let program = Parser::new(&tokens, src).parse_program();
    assert!(program.is_ok(), "{src}: {:?}", program.errors);
    let mut style = StyleGuide::default_base();
    style.keyword_case = case;
    style.indent_size = 2;
    format(src, &program, &style).unwrap_or_else(|e| panic!("unexpected bail: {e}"))
}

#[track_caller]
fn assert_formats(src: &str, upper: &str, lower: &str) {
    assert_eq!(fmt(src, KeywordCase::Uppercase), upper, "uppercase");
    assert_eq!(fmt(src, KeywordCase::Lowercase), lower, "lowercase");
}

#[test]
fn declared_names_keep_their_spelling() {
    let src = "\
Define Variable image As Character No-Undo.
Define Variable Menu As Character No-Undo.
Define Variable server As Integer No-Undo.
Define Temp-Table ttx No-Undo
  Field Image As Character
  Field socket As Character.
Image = \"a\".
Menu = image + \"b\".
Create ttx.
ttx.Image = image.
Message image Menu server ttx.socket.
";
    let upper = "\
DEFINE VARIABLE image AS CHARACTER NO-UNDO.
DEFINE VARIABLE Menu AS CHARACTER NO-UNDO.
DEFINE VARIABLE server AS INTEGER NO-UNDO.
DEFINE TEMP-TABLE ttx NO-UNDO
  FIELD Image AS CHARACTER
  FIELD socket AS CHARACTER.
Image = \"a\".
Menu = image + \"b\".
CREATE ttx.
ttx.Image = image.
MESSAGE image Menu server ttx.socket.
";
    let lower = upper
        .replace("DEFINE VARIABLE", "define variable")
        .replace("AS CHARACTER", "as character")
        .replace("AS INTEGER", "as integer")
        .replace("NO-UNDO", "no-undo")
        .replace("DEFINE TEMP-TABLE", "define temp-table")
        .replace("FIELD", "field")
        .replace("CREATE", "create")
        .replace("MESSAGE", "message");
    assert_formats(src, upper, &lower);
}

#[test]
fn procedure_function_and_parameter_names_keep_their_spelling() {
    let src = "\
Procedure Menu:
  Define Input Parameter Socket As Integer No-Undo.
  Message socket.
End Procedure.
Function image Returns Character (Input server As Character):
  Return server.
End Function.
Run Menu (Input 1).
Message image(\"a\").
";
    let upper = "\
PROCEDURE Menu:
  DEFINE INPUT PARAMETER Socket AS INTEGER NO-UNDO.
  MESSAGE socket.
END PROCEDURE.
FUNCTION image RETURNS CHARACTER (INPUT server AS CHARACTER):
  RETURN server.
END FUNCTION.
RUN Menu (INPUT 1).
MESSAGE image(\"a\").
";
    let lower = "\
procedure Menu:
  define input parameter Socket as integer no-undo.
  message socket.
end procedure.
function image returns character (input server as character):
  return server.
end function.
run Menu (input 1).
message image(\"a\").
";
    assert_formats(src, upper, lower);
}

#[test]
fn class_member_and_qualified_names_keep_their_spelling() {
    let src = "\
Using Progress.Lang.*.
Class pkg.Server:
  Define Public Property Image As Character No-Undo Get. Set.
  Define Private Variable editor As Character No-Undo.
  Method Public Void Socket(Input server As Character):
    Define Variable o As pkg.Server No-Undo.
    Define Variable e As Progress.Lang.Object No-Undo.
    o = New pkg.Server().
    o:Image = server.
    This-Object:Menu = o:Image.
    o:Socket(editor).
  End Method.
End Class.
";
    let upper = "\
USING Progress.Lang.*.
CLASS pkg.Server:
  DEFINE PUBLIC PROPERTY Image AS CHARACTER NO-UNDO GET. SET.
  DEFINE PRIVATE VARIABLE editor AS CHARACTER NO-UNDO.
  METHOD PUBLIC VOID Socket(INPUT server AS CHARACTER):
    DEFINE VARIABLE o AS pkg.Server NO-UNDO.
    DEFINE VARIABLE e AS Progress.Lang.Object NO-UNDO.
    o = NEW pkg.Server().
    o:Image = server.
    THIS-OBJECT:Menu = o:Image.
    o:Socket(editor).
  END METHOD.
END CLASS.
";
    let lower = "\
using Progress.Lang.*.
class pkg.Server:
  define public property Image as character no-undo get. set.
  define private variable editor as character no-undo.
  method public void Socket(input server as character):
    define variable o as pkg.Server no-undo.
    define variable e as Progress.Lang.Object no-undo.
    o = new pkg.Server().
    o:Image = server.
    this-object:Menu = o:Image.
    o:Socket(editor).
  end method.
end class.
";
    assert_formats(src, upper, lower);
}

#[test]
fn a_keyword_used_as_a_type_is_still_recased() {
    let src = "\
Define Variable ed As Character View-As Editor Size 10 By 2.
Create Button hb In Widget-Pool \"p\".
Create Image hi.
Create Menu hm.
";
    let upper = "\
DEFINE VARIABLE ed AS CHARACTER VIEW-AS EDITOR SIZE 10 BY 2.
CREATE BUTTON hb IN WIDGET-POOL \"p\".
CREATE IMAGE hi.
CREATE MENU hm.
";
    let lower = "\
define variable ed as character view-as editor size 10 by 2.
create button hb in widget-pool \"p\".
create image hi.
create menu hm.
";
    assert_formats(src, upper, lower);
}

#[test]
fn delete_object_and_widget_keep_their_keyword_recasing() {
    let src = "Delete Object hQ.\nDelete Widget hW.\nRelease Object hC.\nDelete Procedure This-Procedure.\n";
    let upper = "DELETE OBJECT hQ.\nDELETE WIDGET hW.\nRELEASE OBJECT hC.\nDELETE PROCEDURE THIS-PROCEDURE.\n";
    let lower = "delete object hQ.\ndelete widget hW.\nrelease object hC.\ndelete procedure this-procedure.\n";
    assert_formats(src, upper, lower);
}

#[test]
fn class_names_in_type_positions_keep_their_spelling() {
    let src = "\
Using pkg.*.
Class pkg2.Client Inherits Server Implements pkg.IFoo, Socket, Image:
  Method Public Void Go(Input o As Progress.Lang.Object):
    Define Variable s As Server No-Undo.
    s = Cast(o, Server).
    If Type-Of(o, Socket) Then Message \"x\".
    Message Get-Class(Image):TypeName.
    s = Dynamic-Cast(o, Menu).
    s = New Server().
    Menu:StaticCall().
  End Method.
End Class.
";
    let upper = "\
USING pkg.*.
CLASS pkg2.Client INHERITS Server IMPLEMENTS pkg.IFoo, Socket, Image:
  METHOD PUBLIC VOID Go(INPUT o AS Progress.Lang.Object):
    DEFINE VARIABLE s AS Server NO-UNDO.
    s = CAST(o, Server).
    IF TYPE-OF(o, Socket) THEN MESSAGE \"x\".
    MESSAGE Get-Class(Image):TypeName.
    s = Dynamic-Cast(o, Menu).
    s = NEW Server().
    Menu:StaticCall().
  END METHOD.
END CLASS.
";
    let lower = "\
using pkg.*.
class pkg2.Client inherits Server implements pkg.IFoo, Socket, Image:
  method public void Go(input o as Progress.Lang.Object):
    define variable s as Server no-undo.
    s = cast(o, Server).
    if type-of(o, Socket) then message \"x\".
    message Get-Class(Image):TypeName.
    s = Dynamic-Cast(o, Menu).
    s = new Server().
    Menu:StaticCall().
  end method.
end class.
";
    assert_formats(src, upper, lower);
}

#[test]
fn widget_operand_keywords_are_recased_after_create_define_and_view_as() {
    let src = "\
Define Button bOk Label \"Ok\".
Define Image iLogo File \"a.bmp\".
Define Variable cTxt As Character View-As Editor Size 10 By 2.
Define Variable lTgl As Logical View-As Toggle-Box.
Create Server hServer.
Create Socket hSock.
Delete Object hSock.
";
    let upper = "\
DEFINE BUTTON bOk LABEL \"Ok\".
DEFINE IMAGE iLogo File \"a.bmp\".
DEFINE VARIABLE cTxt AS CHARACTER VIEW-AS EDITOR SIZE 10 BY 2.
DEFINE VARIABLE lTgl AS LOGICAL VIEW-AS TOGGLE-BOX.
CREATE SERVER hServer.
CREATE SOCKET hSock.
DELETE OBJECT hSock.
";
    let lower = "\
define button bOk label \"Ok\".
define image iLogo File \"a.bmp\".
define variable cTxt as character view-as editor size 10 by 2.
define variable lTgl as logical view-as toggle-box.
create server hServer.
create socket hSock.
delete object hSock.
";
    assert_formats(src, upper, lower);
}

#[test]
fn a_new_keyword_that_names_a_table_keeps_its_spelling() {
    let src = "\
Define Temp-Table Image No-Undo Field id As Integer.
Create Image.
Delete Image.
Create Button hb.
";
    let upper = "\
DEFINE TEMP-TABLE Image NO-UNDO FIELD id AS INTEGER.
CREATE Image.
DELETE Image.
CREATE BUTTON hb.
";
    assert_eq!(fmt(src, KeywordCase::Uppercase), upper);
}

#[test]
fn system_handle_receivers_are_recased() {
    let src = "\
Message log-manager:logfile-name security-policy:xml-schema profiler:enabled.
Message audit-control:appl-context-id rcode-info:file-name error-status:error.
";
    let upper = "\
MESSAGE LOG-MANAGER:logfile-name SECURITY-POLICY:xml-schema PROFILER:enabled.
MESSAGE AUDIT-CONTROL:appl-context-id RCODE-INFO:file-name ERROR-STATUS:error.
";
    assert_eq!(fmt(src, KeywordCase::Uppercase), upper);
}

#[test]
fn members_after_a_colon_keep_their_spelling() {
    let src = "\
Define Variable hq As Handle No-Undo.
Define Variable hb As Handle No-Undo.
hq:Num-Results = hb:Label + hb:Title + hb:Num-Entries.
hb:Screen-Value = String(hq:Handle).
";
    let upper = "\
DEFINE VARIABLE hq AS HANDLE NO-UNDO.
DEFINE VARIABLE hb AS HANDLE NO-UNDO.
hq:Num-Results = hb:Label + hb:Title + hb:Num-Entries.
hb:Screen-Value = String(hq:Handle).
";
    assert_eq!(fmt(src, KeywordCase::Uppercase), upper);
}

#[test]
fn a_field_with_a_keyword_spelling_keeps_it_at_every_use() {
    let src = "\
Define Temp-Table tt No-Undo Field name As Character Field label As Character.
Display tt.name Label \"Name\".
Message label.
";
    let upper = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD name AS CHARACTER FIELD label AS CHARACTER.
DISPLAY tt.name Label \"Name\".
MESSAGE label.
";
    assert_eq!(fmt(src, KeywordCase::Uppercase), upper);
}

#[test]
fn a_field_named_like_an_introducer_does_not_protect_the_next_word() {
    let src = "If b.Class Eq \"x\" Then Message \"y\".\nRun fill.p.\nRun Fill.p (Input 1).\n";
    let upper = "IF b.CLASS EQ \"x\" THEN MESSAGE \"y\".\nRUN fill.p.\nRUN Fill.p (INPUT 1).\n";
    assert_eq!(fmt(src, KeywordCase::Uppercase), upper);
}

#[test]
fn the_type_list_scan_stays_linear() {
    // Every entry after a comma asks whether it is in an `IMPLEMENTS` list; a
    // scan back over each statement, or over the whole file, is quadratic.
    let mut src = "on choose of a, b in frame f return no-apply.\n".repeat(8000);
    src.push_str("on choose of a0");
    for i in 1..8000 {
        src.push_str(&format!(", a{i}"));
    }
    src.push_str(" in frame f return no-apply.\n");
    let start = std::time::Instant::now();
    let out = fmt(&src, KeywordCase::Uppercase);
    let took = start.elapsed();
    assert!(out.starts_with("ON CHOOSE OF a, b IN FRAME f RETURN NO-APPLY.\n"));
    assert!(took.as_millis() < 3000, "{took:?}");
}

#[test]
fn format_option_and_printer_words_used_as_names_keep_their_spelling() {
    let src = "\
Define Variable row As Integer No-Undo.
Define Variable Col As Integer No-Undo.
Define Variable printer As Character No-Undo.
row = 1.
Col = row + bgcolor.
Display row Col printer.
";
    let upper = "\
DEFINE VARIABLE row AS INTEGER NO-UNDO.
DEFINE VARIABLE Col AS INTEGER NO-UNDO.
DEFINE VARIABLE printer AS CHARACTER NO-UNDO.
row = 1.
Col = row + bgcolor.
DISPLAY row Col printer.
";
    let lower = "\
define variable row as integer no-undo.
define variable Col as integer no-undo.
define variable printer as character no-undo.
row = 1.
Col = row + bgcolor.
display row Col printer.
";
    assert_formats(src, upper, lower);
}

/// The format pass with a keyword case and full keywords, for the names that the
/// compiler reads as text.
fn fmt_full(src: &str) -> String {
    let tokens = tokenize(src);
    let program = Parser::new(&tokens, src).parse_program();
    assert!(program.is_ok(), "{src}: {:?}", program.errors);
    let mut style = StyleGuide::default_base();
    style.keyword_case = KeywordCase::Uppercase;
    style.keyword_abbreviation = oxabl_style::KeywordAbbreviation::AbbreviateNothing;
    format(src, &program, &style).unwrap_or_else(|e| panic!("unexpected bail: {e}"))
}

/// `run src/init.p` must not run `src/INITIAL.p`: the compiler finds a file by
/// its spelling.
#[test]
fn the_words_of_an_unquoted_file_name_are_not_respelled() {
    for (src, expected) in [
        ("run src/init.p.\n", "RUN src/init.p.\n"),
        (
            "run lib/init.p persistent set h.\n",
            "RUN lib/init.p PERSISTENT SET h.\n",
        ),
        ("run app/var/load.p.\n", "RUN app/var/load.p.\n"),
        ("run sys/disp.r.\n", "RUN sys/disp.r.\n"),
        ("run util/def.p.\n", "RUN util/def.p.\n"),
        (
            "run input/load.p (input \"x\").\n",
            "RUN input/load.p (INPUT \"x\").\n",
        ),
        ("run init.p.\n", "RUN init.p.\n"),
        (
            "input from data/input.txt.\n",
            "INPUT FROM data/input.txt.\n",
        ),
        ("input from input.txt.\n", "INPUT FROM input.txt.\n"),
        (
            "output to report/output.txt.\n",
            "OUTPUT TO report/output.txt.\n",
        ),
        ("output to output.txt.\n", "OUTPUT TO output.txt.\n"),
        ("input through ls def/x.\n", "INPUT THROUGH ls def/x.\n"),
        ("compile util/def.p save.\n", "COMPILE util/def.p SAVE.\n"),
        (
            "input stream s from init.txt.\n",
            "INPUT STREAM s FROM init.txt.\n",
        ),
        (
            "output stream s to var.txt append.\n",
            "OUTPUT STREAM s TO var.txt APPEND.\n",
        ),
        ("input from init.\n", "INPUT FROM init.\n"),
        ("output to terminal.\n", "OUTPUT TO TERMINAL.\n"),
        ("os-copy init.txt var.txt.\n", "OS-COPY init.txt var.txt.\n"),
        ("os-rename a.txt def.txt.\n", "OS-RENAME a.txt def.txt.\n"),
        // A slash between operands divides.
        ("x = a/int(a).\n", "x = a/INTEGER(a).\n"),
    ] {
        assert_eq!(fmt_full(src), expected, "{src}");
    }
}

/// `AS Variable` and `NEW Log()` are classes, found by their file names.
#[test]
fn class_names_keep_their_spelling_in_the_format_pass() {
    let src = "\
using acme.* from propath.
o = cast(p, Variable).
if type-of(o, Session) then x = 1.
o = Format:Instance.
o = new Log().
def var a as Log no-undo.
def var b as Int no-undo.
def var c as int no-undo.
o:init().
";
    assert_eq!(
        fmt_full(src),
        "\
USING acme.* FROM PROPATH.
o = CAST(p, Variable).
IF TYPE-OF(o, Session) THEN x = 1.
o = Format:Instance.
o = NEW Log().
DEFINE VARIABLE a AS Log NO-UNDO.
DEFINE VARIABLE b AS Int NO-UNDO.
DEFINE VARIABLE c AS INTEGER NO-UNDO.
o:init().
"
    );
}

/// The format pass keeps the spelling of a declared name, at its declaration and
/// at every use, and of a member after `:`.
#[test]
fn declared_names_and_members_keep_their_spelling_in_the_format_pass() {
    let src = "\
Def var Procedure as charact format \"x(76)\" Label \"L\".
def temp-table tt no-undo field Init as int field Term as char.
procedure Input:
  def input param Image as char no-undo.
  message Image.
end.
Update Procedure.
if Procedure matches \"*.p\" then message tt.Init tt.Term.
o:Add(\"a\", 1).
";
    assert_eq!(
        fmt_full(src),
        "\
DEFINE VARIABLE Procedure AS CHARACTER FORMAT \"x(76)\" LABEL \"L\".
DEFINE TEMP-TABLE tt NO-UNDO FIELD Init AS INTEGER FIELD Term AS CHARACTER.
procedure Input:
    DEFINE input PARAMETER Image AS CHARACTER NO-UNDO.
    MESSAGE Image.
END.
UPDATE Procedure.
IF Procedure MATCHES \"*.p\" THEN MESSAGE tt.Init tt.Term.
o:Add(\"a\", 1).
"
    );
}

/// The format pass never expands the `VAR` statement either.
#[test]
fn the_var_statement_is_never_expanded_in_the_format_pass() {
    let tidy = |src: &str| fmt_full(src).replace("    ", "  ");
    assert_eq!(
        tidy(
            "\
var logical a, b.
var char c.
var int n = 5, m.
var char[3] arr = \"x\".
procedure p1:
  var logical a1, b1.
  var char c1 = \"x\".
end.
def var x1 as int.
define new shared var y1 as int.
"
        ),
        "\
VAR LOGICAL a, b.
VAR CHARACTER c.
VAR INTEGER n = 5, m.
VAR CHARACTER[3] arr = \"x\".
PROCEDURE p1:
  VAR LOGICAL a1, b1.
  VAR CHARACTER c1 = \"x\".
END.
DEFINE VARIABLE x1 AS INTEGER.
DEFINE NEW SHARED VARIABLE y1 AS INTEGER.
"
    );
    assert_eq!(
        tidy(
            "\
class acme.Foo:
  var private char pc.
  var public static int sn = 3.
  var protected int[3] arr.
  method public void M():
    var logical a, b.
    var char c = \"x\".
    def var d as int.
  end method.
end class.
"
        ),
        "\
CLASS acme.Foo:
  VAR PRIVATE CHARACTER pc.
  VAR PUBLIC STATIC INTEGER sn = 3.
  VAR PROTECTED INTEGER[3] arr.
  METHOD PUBLIC VOID M():
    VAR LOGICAL a, b.
    VAR CHARACTER c = \"x\".
    DEFINE VARIABLE d AS INTEGER.
  END METHOD.
END CLASS.
"
    );
}
