//! The entries of a `PROPATH` value, as a project writes it: split at `,` and `;`, and at `:` when
//! the colon does not end a drive letter. `C:\work` and `D:/lib` are one entry each, so a
//! Windows path list reads the same as a Unix one.

/// The non-empty entries of `value`.
pub fn entries(value: &str) -> Vec<String> {
    let mut entries = Vec::new();
    let mut entry = String::new();
    let mut chars = value.chars().peekable();
    while let Some(c) = chars.next() {
        let drive = c == ':'
            && entry.len() == 1
            && entry.starts_with(|first: char| first.is_ascii_alphabetic())
            && matches!(chars.peek(), Some('\\' | '/'));
        match c {
            ',' | ';' => entries.push(std::mem::take(&mut entry)),
            ':' if !drive => entries.push(std::mem::take(&mut entry)),
            _ => entry.push(c),
        }
    }
    entries.push(entry);
    entries.retain(|entry| !entry.is_empty());
    entries
}

#[cfg(test)]
mod tests {
    use super::entries;

    #[test]
    fn unix_entries_split_at_a_comma_and_a_colon() {
        assert_eq!(entries("/a,/b:/c"), ["/a", "/b", "/c"]);
        assert_eq!(entries(",/a,,/b:"), ["/a", "/b"]);
        assert_eq!(entries(""), Vec::<String>::new());
    }

    #[test]
    fn a_drive_letter_keeps_its_colon() {
        assert_eq!(entries(r"C:\work,D:/lib"), [r"C:\work", "D:/lib"]);
        assert_eq!(entries(r"C:\work;D:\lib"), [r"C:\work", r"D:\lib"]);
        assert_eq!(entries(r"C:\work:/opt/x"), [r"C:\work", "/opt/x"]);
    }

    #[test]
    fn a_one_letter_directory_before_a_colon_is_not_a_drive_without_a_separator() {
        assert_eq!(entries("a:b"), ["a", "b"]);
        assert_eq!(entries("/x/a:/b"), ["/x/a", "/b"]);
    }
}
