/// Decode a string formatted as with `printf %q` in Bash.
///
/// This reproduces the parsing behavior of bash as much as possible, supporting:
/// - single quotes
/// - ANSI C strings within $'' with backslash-escapes
/// - direct quote with backslash outside of ANSI C strings
/// - unquoted unicode characters
///
/// Returns None if parsing fails.
pub(crate) fn bash_printf_q(input: &str) -> Option<String> {
    let bytes = input.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;

    while i < bytes.len() {
        if bytes[i] == b'$' && bytes.get(i + 1) == Some(&b'\'') {
            // Special quote $'' that embeds a string parsed in ANSI C.
            i += 2;
            i = ansi_c_str(bytes, i, &mut out)?;
        } else if bytes[i] == b'\'' {
            // A straight-up unparsed string
            i += 1;
            let start = i;
            while i < bytes.len() && bytes[i] != b'\'' {
                i += 1;
            }
            if i >= bytes.len() {
                return None;
            }
            out.extend_from_slice(&bytes[start..i]);
            i += 1;
        } else if bytes[i] == b'\\' {
            // This is a very limited form of backslash implemented by
            // bash outside of $'' strings that's used to escape bash
            // special characters. It's not ANSI C backslash. in bash,
            // `echo a\nb` outputs `anb`.
            i += 1;
            if i >= bytes.len() {
                return None;
            }
            out.push(bytes[i]);
            i += 1;
        } else {
            out.push(bytes[i]);
            i += 1;
        }
    }

    String::from_utf8(out).ok()
}

/// Parse `bytes` from `i` as an C string, opened with `$'`.
///
/// Return the position in `bytes` where the string ends.
fn ansi_c_str(bytes: &[u8], mut i: usize, out: &mut Vec<u8>) -> Option<usize> {
    while i < bytes.len() {
        let b = bytes[i];
        if b == b'\'' {
            return Some(i + 1);
        }
        if b != b'\\' {
            out.push(b);
            i += 1;
            continue;
        }
        i += 1;
        i = ansi_c_backslash(bytes, i, out)?;
    }
    None
}

/// Handles a backslashed character as in a C string in `bytes` at
/// position `i`.
///
/// Return a new value for `i` as characters are consumed.
fn ansi_c_backslash(bytes: &[u8], mut i: usize, out: &mut Vec<u8>) -> Option<usize> {
    if i >= bytes.len() {
        return None;
    }

    match bytes[i] {
        b'a' => {
            out.push(0x07);
            i += 1;
        }
        b'b' => {
            out.push(0x08);
            i += 1;
        }
        b'e' | b'E' => {
            out.push(0x1b);
            i += 1;
        }
        b'f' => {
            out.push(0x0c);
            i += 1;
        }
        b'n' => {
            out.push(b'\n');
            i += 1;
        }
        b'r' => {
            out.push(b'\r');
            i += 1;
        }
        b't' => {
            out.push(b'\t');
            i += 1;
        }
        b'v' => {
            out.push(0x0b);
            i += 1;
        }
        b'\\' => {
            out.push(b'\\');
            i += 1;
        }
        b'\'' => {
            out.push(b'\'');
            i += 1;
        }
        b'"' => {
            out.push(b'"');
            i += 1;
        }
        b'?' => {
            out.push(b'?');
            i += 1;
        }
        b'0'..=b'7' => {
            let mut val: u32 = 0;
            let mut count = 0;
            while i < bytes.len() && count < 3 && (b'0'..=b'7').contains(&bytes[i]) {
                val = (val << 3) | u32::from(bytes[i] - b'0');
                i += 1;
                count += 1;
            }
            out.push((val & 0xff) as u8);
        }
        b'x' => {
            i += 1;
            let (val, count) = read_hex_digits(bytes, &mut i, 2);
            if count == 0 {
                out.push(b'\\');
                out.push(b'x');
            } else {
                out.push(val as u8);
            }
        }
        b'u' => {
            i += 1;
            i = read_char(bytes, i, b'u', 4, out)?;
        }
        b'U' => {
            i += 1;
            i = read_char(bytes, i, b'U', 8, out)?;
        }
        b'c' => {
            i += 1;
            if i >= bytes.len() {
                return None;
            }
            let c = bytes[i];
            i += 1;
            if c == b'?' {
                out.push(0x7f);
            } else {
                out.push(c.to_ascii_uppercase() & 0x1f);
            }
        }
        other => {
            // Upon encountering an unsupported backslash bash just
            // ouputs it without modification. We do the same here.
            out.push(b'\\');
            out.push(other);
            i += 1;
        }
    }

    Some(i)
}

fn read_char(
    bytes: &[u8],
    mut i: usize,
    char_id: u8,
    max_digits: usize,
    out: &mut Vec<u8>,
) -> Option<usize> {
    let (val, count) = read_hex_digits(bytes, &mut i, max_digits);
    if count == 0 {
        out.push(b'\\');
        out.push(char_id);
    } else {
        let ch = char::from_u32(val)?;
        let mut buf = [0u8; 4];
        out.extend_from_slice(ch.encode_utf8(&mut buf).as_bytes());
    }

    Some(i)
}

fn read_hex_digits(bytes: &[u8], i: &mut usize, max_digits: usize) -> (u32, usize) {
    let mut val: u32 = 0;
    let mut count = 0;
    while *i < bytes.len() && count < max_digits {
        let digit = match bytes[*i] {
            b'0'..=b'9' => bytes[*i] - b'0',
            b'a'..=b'f' => bytes[*i] - b'a' + 10,
            b'A'..=b'F' => bytes[*i] - b'A' + 10,
            _ => break,
        };
        val = (val << 4) | u32::from(digit);
        *i += 1;
        count += 1;
    }
    (val, count)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bash_printf_q_empty_string() {
        assert_eq!(Some(String::new()), bash_printf_q("''"));
        assert_eq!(Some(String::new()), bash_printf_q(""));
    }

    #[test]
    fn bash_printf_q_plain_unquoted() {
        assert_eq!(Some("ls".to_string()), bash_printf_q("ls"));
    }

    #[test]
    fn bash_printf_q_single_quoted_segments() {
        assert_eq!(Some("foo'bar".to_string()), bash_printf_q("'foo'\\''bar'"));
    }

    #[test]
    fn bash_printf_q_backslash_escapes() {
        assert_eq!(
            Some("echo \"hello world\"".to_string()),
            bash_printf_q(r#"echo\ \"hello\ world\""#)
        );
        assert_eq!(
            Some("echo 'a' $HOME a\\b".to_string()),
            bash_printf_q(r"echo\ \'a\'\ \$HOME\ a\\b")
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_named_escapes() {
        assert_eq!(
            Some("line1\nline2\t\r\x07\x08\x1b\x1b\x0c\x0b\\'\"?".to_string()),
            bash_printf_q(r#"$'line1\nline2\t\r\a\b\e\E\f\v\\\'\"\?'"#)
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_octal_escapes() {
        assert_eq!(
            Some("a\x01b\x7fc\x07d\neA8A1".to_string()),
            bash_printf_q(r"$'a\001b\177c\7d\12e\1018\1011'")
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_octal_utf8() {
        assert_eq!(
            Some("hello 世界".to_string()),
            bash_printf_q(r"$'hello \344\270\226\347\225\214'")
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_hex_escapes() {
        assert_eq!(
            Some("\x1b[31m\nAG世界".to_string()),
            bash_printf_q(r"$'\x1b[31m\xa\x41G\xe4\xb8\x96\xe7\x95\x8c'")
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_unicode_escapes() {
        assert_eq!(
            Some("世界😀".to_string()),
            bash_printf_q(r"$'\u4e16\u754c\U0001f600'")
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_control_escapes() {
        assert_eq!(
            Some("\x01\x01\x1b\x7f".to_string()),
            bash_printf_q(r"$'\cA\ca\c[\c?'")
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_unknown_escapes_preserved() {
        assert_eq!(
            Some(r"\z\xZ\uZ\UZ".to_string()),
            bash_printf_q(r"$'\z\xZ\uZ\UZ'")
        );
    }

    #[test]
    fn bash_printf_q_ansi_c_literal_utf8() {
        assert_eq!(
            Some("echo \"hello 世界\"\n".to_string()),
            bash_printf_q("$'echo \"hello 世界\"\\n'")
        );
    }

    #[test]
    fn bash_printf_q_unterminated_quotes() {
        assert_eq!(None, bash_printf_q("'unterminated"));
        assert_eq!(None, bash_printf_q("$'unterminated"));
        assert_eq!(None, bash_printf_q(r"$'trailing\"));
    }

    #[test]
    fn bash_printf_q_trailing_backslash() {
        assert_eq!(None, bash_printf_q(r"trailing\"));
    }

    #[test]
    fn bash_printf_q_invalid_utf8() {
        assert_eq!(None, bash_printf_q(r"$'\377'"));
        assert_eq!(None, bash_printf_q(r"$'\xff'"));
    }

    #[test]
    fn bash_printf_q_invalid_unicode_scalar() {
        assert_eq!(None, bash_printf_q(r"$'\uD800'"));
        assert_eq!(None, bash_printf_q(r"$'\U00110000'"));
    }
}
