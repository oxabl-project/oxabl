//! The text that differs between two runs of one binary.

/// Text that differs between two runs of one binary. A mask replaces it in the output and the
/// files that it names.
pub(super) struct Mask {
    pub name: &'static str,
    /// The ends of the paths of the files, or `stdout` and `stderr`.
    pub applies: &'static [&'static str],
    pub apply: fn(&str) -> String,
}

/// What `build` prints or writes.
const BUILD_OUTPUT: &[&str] = &["stdout", "stderr", "report.json"];

pub(super) const MASKS: &[Mask] = &[
    Mask {
        name: "the id of a build (a ULID)",
        applies: BUILD_OUTPUT,
        apply: build_ids,
    },
    Mask {
        name: "a time in milliseconds (`ms` and `*_ms` in --events and --report)",
        applies: BUILD_OUTPUT,
        apply: milliseconds,
    },
    Mask {
        name: "the duration of a build in its summary line",
        applies: BUILD_OUTPUT,
        apply: summary_duration,
    },
    Mask {
        name: "the time of the probe (`at` in build --plan --probe)",
        applies: &["stdout"],
        apply: probe_time,
    },
    Mask {
        name: "the thread id in a panic message",
        applies: &["stderr"],
        apply: thread_id,
    },
    Mask {
        name: "the order of the unit events of build --events, and the worker of each",
        applies: &["stdout"],
        apply: event_order,
    },
    Mask {
        name: "the order of the lines on stderr (threads print their warnings as they come)",
        applies: &["stderr"],
        apply: sorted_lines,
    },
];

/// A ULID is 26 upper case letters and digits; one of this century starts with `01`.
fn build_ids(text: &str) -> String {
    let in_word = |c: char| c.is_ascii_alphanumeric();
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(start) = rest.find(in_word) {
        out.push_str(&rest[..start]);
        rest = &rest[start..];
        let end = rest.find(|c| !in_word(c)).unwrap_or(rest.len());
        let word = &rest[..end];
        let id = word.len() == 26
            && word.starts_with("01")
            && !word.bytes().any(|byte| byte.is_ascii_lowercase());
        out.push_str(if id { "<id>" } else { word });
        rest = &rest[end..];
    }
    out.push_str(rest);
    out
}

/// `text` with `<n>` in place of the digits that follow each `marker`.
fn number_after(text: &str, marker: &str) -> String {
    let mut parts = text.split(marker);
    let mut out = parts.next().unwrap_or_default().to_owned();
    for part in parts {
        let tail = part.trim_start_matches(|c: char| c.is_ascii_digit());
        out.push_str(marker);
        out.push_str(if tail.len() < part.len() { "<n>" } else { "" });
        out.push_str(tail);
    }
    out
}

/// The JSON of `--events` has no space after the colon; that of `--report` has one.
fn milliseconds(text: &str) -> String {
    ["\"ms\":", "\"ms\": ", "_ms\":", "_ms\": "]
        .iter()
        .fold(text.to_owned(), |text, marker| number_after(&text, marker))
}

fn summary_duration(text: &str) -> String {
    const BEFORE: &str = " up to date in ";
    text.split_inclusive('\n')
        .map(|line| match line.split_once(BEFORE) {
            Some((head, tail)) if tail.trim_end().ends_with('s') => {
                let end = if tail.ends_with('\n') { "\n" } else { "" };
                format!("{head}{BEFORE}<time>{end}")
            }
            _ => line.to_owned(),
        })
        .collect()
}

fn probe_time(text: &str) -> String {
    const BEFORE: &str = "\"at\": \"";
    let mut parts = text.split(BEFORE);
    let mut out = parts.next().unwrap_or_default().to_owned();
    for part in parts {
        let tail = part.find('"').map_or("", |end| &part[end..]);
        out.push_str(BEFORE);
        out.push_str("<time>");
        out.push_str(tail);
    }
    out
}

fn thread_id(text: &str) -> String {
    text.split_inclusive('\n')
        .map(|line| {
            let split = line
                .split_once("' (")
                .and_then(|(head, tail)| Some((head, tail.split_once(") panicked")?)));
            match split {
                Some((head, (id, tail))) if id.bytes().all(|byte| byte.is_ascii_digit()) => {
                    format!("{head}' (<id>) panicked{tail}")
                }
                _ => line.to_owned(),
            }
        })
        .collect()
}

/// Which worker takes a unit, and the order in which the units start and finish, depend on the
/// timing of the workers. Only a stream of events is changed.
fn event_order(text: &str) -> String {
    if text.contains("\"event\":\"build-started\"") {
        sorted_lines(&number_after(text, "\"worker\":"))
    } else {
        text.to_owned()
    }
}

fn sorted_lines(text: &str) -> String {
    let mut lines: Vec<&str> = text.split_inclusive('\n').collect();
    lines.sort_unstable();
    lines.concat()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every mask but the one of stderr, which sorts any text.
    fn all(text: &str) -> String {
        MASKS
            .iter()
            .filter(|mask| !mask.name.starts_with("the order of the lines"))
            .fold(text.to_owned(), |text, mask| (mask.apply)(&text))
    }

    #[test]
    fn two_runs_of_one_binary_mask_to_the_same_text() {
        let pairs = [
            (
                r#"{"build":"01MAMMQTAAXCCWH6Y5EJQN730X","event":"unit-finished","ms":2}"#,
                r#"{"build":"01MAMMQVTS6YHK3G61DZC5V3JP","event":"unit-finished","ms":14}"#,
            ),
            (
                "\"log\": \"logs/01MAMMQTAAXCCWH6Y5EJQN730X/build.log\"\n\"elapsed_ms\": 444,\n",
                "\"log\": \"logs/01MAMMQVTS6YHK3G61DZC5V3JP/build.log\"\n\"elapsed_ms\": 7,\n",
            ),
            (
                "compiled 1040, 0 up to date in 6.2s\n",
                "compiled 1040, 0 up to date in 1m 2s\n",
            ),
            (
                r#"  "at": "2026-12-24T18:28:44Z","#,
                r#"  "at": "2026-12-24T18:28:45Z","#,
            ),
            (
                "thread '<unnamed>' (1312736) panicked at a.rs:1:2:\n",
                "thread '<unnamed>' (7) panicked at a.rs:1:2:\n",
            ),
            (
                "{\"event\":\"build-started\"}\n{\"path\":\"a\",\"worker\":1}\n{\"path\":\"b\",\"worker\":2}\n",
                "{\"event\":\"build-started\"}\n{\"path\":\"b\",\"worker\":1}\n{\"path\":\"a\",\"worker\":8}\n",
            ),
        ];
        for (first, second) in pairs {
            assert_eq!(all(first), all(second), "{first}");
        }
    }

    #[test]
    fn a_mask_keeps_what_a_binary_decides() {
        for text in [
            r#"{"rebuild":300,"units":300,"workers":1,"exit":0}"#,
            "compiled 3, 1 up to date\n",
            "compiled 1040, 0 up to date in 6.2s",
            "a.p:1: LINT001 name (26) panicked\n",
            "01ABCDEFGHIJKLMNOPQRSTUVW is 25, abcdefghij01234567890123456 is lower case",
        ] {
            let masked = all(text);
            let expected = if text.ends_with("6.2s") {
                "compiled 1040, 0 up to date in <time>"
            } else {
                text
            };
            assert_eq!(masked, expected);
        }
    }
}
