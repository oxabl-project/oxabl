//! The small language of a condition and of a log message: literals, references, comparisons,
//! `AND`, `OR`, `NOT` and parentheses. Nothing else parses, so the text of a condition can never
//! ask for more than a read of a value (`docs/design/debugger.md`, "Conditions, hit counts and
//! log messages"). The text is never sent to the AVM.
//!
//! Every input is bounded: the text, the tokens, the tree (a node holds at least one token) and its depth.

use std::fmt;

type Chars<'a> = std::iter::Peekable<std::str::Chars<'a>>;

/// The longest text of a condition or of one expression of a log message.
pub const TEXT_CHARS_MAX: usize = 256;
/// The most tokens of one expression.
const TOKENS_MAX: usize = 64;
/// The deepest nesting of parentheses and `NOT`.
const DEPTH_MAX: u32 = 8;
/// The longest string literal.
const STRING_CHARS_MAX: usize = 128;
/// The most digits of a number. A product of two of them fits in an `i128`.
const DIGITS_MAX: usize = 18;

/// A number: the value is `mantissa` divided by ten to the power `scale`. It holds `INTEGER`,
/// `INT64` and `DECIMAL` values with no rounding, so `2.50` equals `2.5` and `3` equals `3.0`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Num {
    mantissa: i128,
    scale: u32,
}

impl Num {
    /// Reads `-12`, `3.14`. No exponent, no sign other than `-`, no group separator.
    #[must_use]
    pub fn parse(text: &str) -> Option<Num> {
        let (negative, digits) = match text.strip_prefix('-') {
            Some(rest) => (true, rest),
            None => (false, text),
        };
        let (whole, fraction) = digits.split_once('.').unwrap_or((digits, ""));
        let all_digits = |part: &str| part.bytes().all(|byte| byte.is_ascii_digit());
        if whole.is_empty() || !all_digits(whole) || !all_digits(fraction) {
            return None;
        }
        if digits.contains('.') && fraction.is_empty() {
            return None;
        }
        if whole.len() + fraction.len() > DIGITS_MAX {
            return None;
        }
        let mut mantissa: i128 = 0;
        for byte in whole.bytes().chain(fraction.bytes()) {
            mantissa = mantissa * 10 + i128::from(byte - b'0');
        }
        let scale = u32::try_from(fraction.len()).ok()?;
        Some(Num {
            mantissa: if negative { -mantissa } else { mantissa },
            scale,
        })
    }

    /// The order of two numbers. Both have at most `DIGITS_MAX` digits, so aligning the scales
    /// cannot overflow.
    #[must_use]
    pub fn compare(self, other: Num) -> std::cmp::Ordering {
        let scale = self.scale.max(other.scale);
        let align = |number: Num| number.mantissa * 10_i128.pow(scale - number.scale);
        align(self).cmp(&align(other))
    }
}

impl fmt::Display for Num {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let sign = if self.mantissa < 0 { "-" } else { "" };
        let digits = self.mantissa.unsigned_abs().to_string();
        let scale = usize::try_from(self.scale).unwrap_or(0);
        if scale == 0 {
            return write!(formatter, "{sign}{digits}");
        }
        let padded = format!("{digits:0>width$}", width = scale + 1);
        let (whole, fraction) = padded.split_at(padded.len() - scale);
        write!(formatter, "{sign}{whole}.{fraction}")
    }
}

/// A value of a condition.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Val {
    Num(Num),
    Text(String),
    Logical(bool),
    /// The unknown value, `?`.
    Unknown,
}

impl Val {
    /// What the value is, for the text of an error.
    #[must_use]
    pub fn kind(&self) -> &'static str {
        match self {
            Val::Num(_) => "a number",
            Val::Text(_) => "a string",
            Val::Logical(_) => "a logical value",
            Val::Unknown => "the unknown value",
        }
    }
}

/// A name that a condition reads: `name`, `name[3]`, `buffer.field` or `buffer.field[3]`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Reference {
    pub name: String,
    pub field: Option<String>,
    pub index: Option<u32>,
}

impl fmt::Display for Reference {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}", self.name)?;
        if let Some(field) = &self.field {
            write!(formatter, ".{field}")?;
        }
        if let Some(index) = self.index {
            write!(formatter, "[{index}]")?;
        }
        Ok(())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Op {
    Eq,
    Ne,
    Lt,
    Gt,
    Le,
    Ge,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expr {
    Literal(Val),
    Ref(Reference),
    Not(Box<Expr>),
    And(Box<Expr>, Box<Expr>),
    Or(Box<Expr>, Box<Expr>),
    Compare(Op, Box<Expr>, Box<Expr>),
}

impl Expr {
    /// Whether the expression reads a value of the program.
    #[must_use]
    pub fn reads(&self) -> bool {
        match self {
            Expr::Literal(_) => false,
            Expr::Ref(_) => true,
            Expr::Not(inner) => inner.reads(),
            Expr::And(left, right) | Expr::Or(left, right) | Expr::Compare(_, left, right) => {
                left.reads() || right.reads()
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Token {
    Number(String),
    Text(String),
    Word(String),
    Symbol(&'static str),
}

fn is_word_char(character: char) -> bool {
    character.is_alphanumeric() || matches!(character, '_' | '-' | '$' | '&' | '%' | '#')
}

fn lex_string(chars: &mut Chars<'_>, quote: char) -> Result<String, String> {
    let mut text = String::new();
    loop {
        let Some(character) = chars.next() else {
            return Err("a string is not closed".to_string());
        };
        match character {
            c if c == quote => return Ok(text),
            '~' => match chars.next() {
                Some(escaped @ ('"' | '\'' | '~')) => text.push(escaped),
                _ => {
                    return Err(
                        "only ~\", ~' and ~~ are read in a string: another escape is not"
                            .to_string(),
                    );
                }
            },
            other => text.push(other),
        }
        if text.chars().count() > STRING_CHARS_MAX {
            return Err(format!(
                "a string is longer than {STRING_CHARS_MAX} characters"
            ));
        }
    }
}

fn lex_number(chars: &mut Chars<'_>) -> Result<String, String> {
    let mut text = String::new();
    if chars.peek() == Some(&'-') {
        text.push('-');
        chars.next();
    }
    while let Some(&next) = chars.peek() {
        if next.is_ascii_digit() || next == '.' {
            text.push(next);
            chars.next();
        } else {
            break;
        }
    }
    match chars.peek() {
        Some(&next) if is_word_char(next) => Err(format!("{text}{next} is not a number")),
        _ => Ok(text),
    }
}

fn lex_symbol(chars: &mut Chars<'_>) -> Result<Token, String> {
    let first = chars.next().unwrap_or(' ');
    let symbol = match (first, chars.peek().copied()) {
        ('<', Some('>')) => {
            chars.next();
            "<>"
        }
        ('<', Some('=')) => {
            chars.next();
            "<="
        }
        ('>', Some('=')) => {
            chars.next();
            ">="
        }
        ('<', _) => "<",
        ('>', _) => ">",
        ('=', _) => "=",
        ('(', _) => "(",
        (')', _) => ")",
        ('[', _) => "[",
        (']', _) => "]",
        ('.', _) => ".",
        ('?', _) => "?",
        (other, _) => {
            return Err(format!(
                "`{other}` is not read: a condition has comparisons, AND, OR, NOT, names and literals"
            ));
        }
    };
    Ok(Token::Symbol(symbol))
}

fn lex(text: &str) -> Result<Vec<Token>, String> {
    if text.chars().count() > TEXT_CHARS_MAX {
        return Err(format!(
            "the text is longer than {TEXT_CHARS_MAX} characters"
        ));
    }
    let mut tokens = Vec::new();
    let mut chars = text.chars().peekable();
    while let Some(&next) = chars.peek() {
        if next.is_whitespace() {
            chars.next();
            continue;
        }
        // The count is checked where a token is made, so a blank after the last one is no token.
        if tokens.len() >= TOKENS_MAX {
            return Err(format!("more than {TOKENS_MAX} tokens"));
        }
        if next == '"' || next == '\'' {
            chars.next();
            tokens.push(Token::Text(lex_string(&mut chars, next)?));
        } else if next.is_ascii_digit() || next == '-' {
            tokens.push(Token::Number(lex_number(&mut chars)?));
        } else if is_word_char(next) {
            let mut word = String::new();
            while let Some(&more) = chars.peek() {
                if !is_word_char(more) {
                    break;
                }
                word.push(more);
                chars.next();
            }
            tokens.push(Token::Word(word));
        } else {
            tokens.push(lex_symbol(&mut chars)?);
        }
    }
    Ok(tokens)
}

struct Parser {
    tokens: Vec<Token>,
    at: usize,
}

fn keyword(token: &Token, word: &str) -> bool {
    matches!(token, Token::Word(text) if text.eq_ignore_ascii_case(word))
}

fn comparison(token: &Token) -> Option<Op> {
    match token {
        Token::Symbol("=") => Some(Op::Eq),
        Token::Symbol("<>") => Some(Op::Ne),
        Token::Symbol("<") => Some(Op::Lt),
        Token::Symbol(">") => Some(Op::Gt),
        Token::Symbol("<=") => Some(Op::Le),
        Token::Symbol(">=") => Some(Op::Ge),
        Token::Word(word) => match word.to_ascii_uppercase().as_str() {
            "EQ" => Some(Op::Eq),
            "NE" => Some(Op::Ne),
            "LT" => Some(Op::Lt),
            "GT" => Some(Op::Gt),
            "LE" => Some(Op::Le),
            "GE" => Some(Op::Ge),
            _ => None,
        },
        _ => None,
    }
}

impl Parser {
    fn peek(&self) -> Option<&Token> {
        self.tokens.get(self.at)
    }

    fn take(&mut self) -> Option<Token> {
        let token = self.tokens.get(self.at).cloned();
        self.at += 1;
        token
    }

    fn eat_keyword(&mut self, word: &str) -> bool {
        if self.peek().is_some_and(|token| keyword(token, word)) {
            self.at += 1;
            return true;
        }
        false
    }

    fn or(&mut self, depth: u32) -> Result<Expr, String> {
        let mut left = self.and(depth)?;
        while self.eat_keyword("OR") {
            let right = self.and(depth)?;
            left = Expr::Or(Box::new(left), Box::new(right));
        }
        Ok(left)
    }

    fn and(&mut self, depth: u32) -> Result<Expr, String> {
        let mut left = self.not(depth)?;
        while self.eat_keyword("AND") {
            let right = self.not(depth)?;
            left = Expr::And(Box::new(left), Box::new(right));
        }
        Ok(left)
    }

    fn not(&mut self, depth: u32) -> Result<Expr, String> {
        if depth >= DEPTH_MAX {
            return Err(format!("nested deeper than {DEPTH_MAX}"));
        }
        if self.eat_keyword("NOT") {
            let inner = self.not(depth + 1)?;
            return Ok(Expr::Not(Box::new(inner)));
        }
        self.compare(depth)
    }

    fn compare(&mut self, depth: u32) -> Result<Expr, String> {
        let left = self.primary(depth)?;
        let Some(op) = self.peek().and_then(comparison) else {
            return Ok(left);
        };
        self.at += 1;
        let right = self.primary(depth)?;
        Ok(Expr::Compare(op, Box::new(left), Box::new(right)))
    }

    fn primary(&mut self, depth: u32) -> Result<Expr, String> {
        let Some(token) = self.take() else {
            return Err("the text ends where a value is expected".to_string());
        };
        match token {
            Token::Symbol("(") => {
                let inner = self.or(depth + 1)?;
                match self.take() {
                    Some(Token::Symbol(")")) => Ok(inner),
                    _ => Err("a `(` is not closed".to_string()),
                }
            }
            Token::Symbol("?") => Ok(Expr::Literal(Val::Unknown)),
            Token::Number(text) => {
                let number = Num::parse(&text).ok_or_else(|| {
                    format!("{text} is not a number that is read (at most {DIGITS_MAX} digits)")
                })?;
                Ok(Expr::Literal(Val::Num(number)))
            }
            Token::Text(text) => Ok(Expr::Literal(Val::Text(text))),
            Token::Word(word) => self.word(word),
            Token::Symbol(symbol) => Err(format!("`{symbol}` is not where a value is expected")),
        }
    }

    fn word(&mut self, word: String) -> Result<Expr, String> {
        let upper = word.to_ascii_uppercase();
        match upper.as_str() {
            "YES" | "TRUE" => return Ok(Expr::Literal(Val::Logical(true))),
            "NO" | "FALSE" => return Ok(Expr::Literal(Val::Logical(false))),
            "AND" | "OR" | "NOT" | "EQ" | "NE" | "LT" | "GT" | "LE" | "GE" => {
                return Err(format!("{word} is not where a value is expected"));
            }
            _ => {}
        }
        if word.starts_with(|c: char| !(c.is_alphabetic() || c == '_')) {
            return Err(format!("{word} is not a name"));
        }
        let (name, field) = match (self.peek(), self.tokens.get(self.at + 1)) {
            (Some(Token::Symbol(".")), Some(Token::Word(field))) => {
                let field = field.clone();
                self.at += 2;
                (word, Some(field))
            }
            _ => (word, None),
        };
        let index = self.index()?;
        self.reject_calls()?;
        Ok(Expr::Ref(Reference { name, field, index }))
    }

    // `[3]` after a name: a number, never a name (the AVM gives no value for an index that is a
    // name).
    fn index(&mut self) -> Result<Option<u32>, String> {
        if self.peek() != Some(&Token::Symbol("[")) {
            return Ok(None);
        }
        self.at += 1;
        let number = match self.take() {
            Some(Token::Number(text)) => text.parse::<u32>().ok().filter(|&n| n >= 1),
            _ => None,
        };
        match (number, self.take()) {
            (Some(number), Some(Token::Symbol("]"))) => Ok(Some(number)),
            _ => Err("an index is a whole number from 1: `name[2]`".to_string()),
        }
    }

    // A name followed by `(`, `:` or a second `.` would be a call, a property or a path. The
    // lexer has no `:`; a `.` and a `(` are caught here.
    fn reject_calls(&self) -> Result<(), String> {
        match self.peek() {
            Some(Token::Symbol("(")) => {
                Err("a function or a method is not called in a condition".to_string())
            }
            Some(Token::Symbol(".")) => {
                Err("only `buffer.field` is read: a longer path is not".to_string())
            }
            _ => Ok(()),
        }
    }
}

/// Parses a condition or one expression of a log message.
///
/// # Errors
///
/// The text that says what is not read.
pub fn parse(text: &str) -> Result<Expr, String> {
    let tokens = lex(text)?;
    if tokens.is_empty() {
        return Err("the text is empty".to_string());
    }
    let mut parser = Parser { tokens, at: 0 };
    let expr = parser.or(0)?;
    if let Some(extra) = parser.peek() {
        let shown = match extra {
            Token::Word(word) | Token::Number(word) => word.clone(),
            Token::Text(_) => "a string".to_string(),
            Token::Symbol(symbol) => (*symbol).to_string(),
        };
        return Err(format!("{shown} is not where an operator is expected"));
    }
    Ok(expr)
}

/// Why a condition that has this shape can never be a logical value, if it cannot.
#[must_use]
pub fn not_logical(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Literal(Val::Num(_) | Val::Text(_)) => {
            Some("a condition is a comparison or a logical value".to_string())
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn ok(text: &str) -> Expr {
        parse(text).unwrap_or_else(|error| panic!("{text:?}: {error}"))
    }

    #[test]
    fn numbers_compare_by_value_whatever_their_spelling() {
        let number = |text: &str| Num::parse(text).unwrap();
        assert_eq!(
            number("2.50").compare(number("2.5")),
            std::cmp::Ordering::Equal
        );
        assert_eq!(
            number("3").compare(number("3.0")),
            std::cmp::Ordering::Equal
        );
        assert_eq!(
            number("-1").compare(number("0.5")),
            std::cmp::Ordering::Less
        );
        assert_eq!(
            number("10").compare(number("9.99")),
            std::cmp::Ordering::Greater
        );
        assert_eq!(number("-0.5").to_string(), "-0.5");
        assert_eq!(number("0.05").to_string(), "0.05");
        assert_eq!(number("12").to_string(), "12");
        assert!(Num::parse("1.").is_none());
        assert!(Num::parse(".5").is_none());
        assert!(Num::parse("1e3").is_none());
        assert!(Num::parse("1,000").is_none());
        assert!(Num::parse(&"9".repeat(DIGITS_MAX + 1)).is_none());
        assert!(Num::parse(&"9".repeat(DIGITS_MAX)).is_some());
    }

    #[test]
    fn a_comparison_has_names_and_literals() {
        for text in [
            "iCount = 3",
            "iCount EQ 3",
            "cName <> \"abc\"",
            "cName = 'a b'",
            "lFlag",
            "NOT lFlag",
            "lFlag = yes",
            "dRate >= 2.5 AND dRate < 10",
            "(iA = 1 OR iB = 2) AND NOT lDone",
            "aInt[2] > 5",
            "ttOrder.ordNum = 2",
            "bOrder.ordAmt[3] <= -1.5",
            "iValue = ?",
            "my-var = 1",
            "cText = \"say ~\"hi~\"\"",
        ] {
            ok(text);
        }
    }

    #[test]
    fn a_hyphen_is_part_of_a_name_and_a_minus_is_part_of_a_number() {
        assert_eq!(
            ok("my-var = -3"),
            Expr::Compare(
                Op::Eq,
                Box::new(Expr::Ref(Reference {
                    name: "my-var".into(),
                    field: None,
                    index: None
                })),
                Box::new(Expr::Literal(Val::Num(Num::parse("-3").unwrap())))
            )
        );
    }

    #[test]
    fn the_precedence_is_not_over_comparison_over_and_over_or() {
        let tree = ok("a = 1 OR b = 2 AND NOT c = 3");
        let Expr::Or(_, right) = tree else {
            panic!("an OR at the top");
        };
        let Expr::And(_, not) = *right else {
            panic!("an AND under it");
        };
        assert!(matches!(*not, Expr::Not(_)));
    }

    #[test]
    fn anything_that_could_do_more_than_read_is_refused() {
        for text in [
            "",
            "   ",
            "f(1) = 2",
            "DYNAMIC-FUNCTION(\"f\") = 1",
            "oObj:Prop = 1",
            "oObj:Method() = 1",
            "h:NAME = \"a\"",
            "a.b.c = 1",
            "Pkg.Stat:Prop = 1",
            "iA + 1 = 2",
            "iA * 2 = 4",
            "iA = 1;",
            "iA = 1, iB = 2",
            "iA[iB] = 1",
            "iA[0] = 1",
            "iA[1][2] = 1",
            "iA = ",
            "= 1",
            "iA = = 1",
            "iA = 1 = 1",
            "(iA = 1",
            "iA = 1)",
            "iA = \"open",
            "iA = \"bad ~n escape\"",
            "iA = 1e3",
            "iA = 1.",
            "iA = 5abc",
            "iA @ 1",
            "iA = 1 AND",
            "AND iA = 1",
            "RUN x",
        ] {
            assert!(parse(text).is_err(), "{text:?} was read");
        }
        // A line feed is a blank.
        assert!(parse("iA = 1\n").is_ok());
    }

    #[test]
    fn the_size_and_the_depth_are_bounded() {
        assert!(parse(&"a".repeat(TEXT_CHARS_MAX + 1)).is_err());
        let deep = format!("{}iA = 1{}", "(".repeat(20), ")".repeat(20));
        assert!(parse(&deep).unwrap_err().contains("nested"));
        let nots = format!("{}iA", "NOT ".repeat(40));
        assert!(parse(&nots).unwrap_err().contains("nested"));
        let wide = vec!["a=1"; 20].join(" OR ");
        assert!(parse(&wide).unwrap_err().contains("tokens"));
        // Exactly 64 tokens is read, with blanks around them; 65 is not.
        let edge = format!("  {} \n ", vec!["a"; TOKENS_MAX].join(" "));
        assert_eq!(lex(&edge).unwrap().len(), TOKENS_MAX);
        let over = vec!["a"; TOKENS_MAX + 1].join(" ");
        assert!(lex(&over).unwrap_err().contains("tokens"));
        let at_the_edge = format!("{}iA = 1{}", "(".repeat(7), ")".repeat(7));
        assert!(parse(&at_the_edge).is_ok());
        assert!(parse(&format!("a = \"{}\"", "x".repeat(STRING_CHARS_MAX + 1))).is_err());
    }

    #[test]
    fn a_literal_that_is_no_logical_value_is_no_condition() {
        assert!(not_logical(&ok("3")).is_some());
        assert!(not_logical(&ok("\"x\"")).is_some());
        assert!(not_logical(&ok("yes")).is_none());
        assert!(not_logical(&ok("iA")).is_none());
        assert!(not_logical(&ok("iA = 1")).is_none());
    }

    #[test]
    fn only_a_reference_reads_a_value() {
        assert!(!ok("1 = 1").reads());
        assert!(ok("iA = 1").reads());
        assert!(ok("1 = 1 AND NOT (2 = b.c)").reads());
    }
}
