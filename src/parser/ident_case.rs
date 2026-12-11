//! Identifier case policy for the parser.
//!
//! Upstream `DDlog` splits identifiers into lowercase names (`LcName`) and
//! uppercase names (`UcName`) by their first character (`Parse.hs` sets
//! `identStart = lower <|> char '_'` for lowercase identifiers). The lexer is
//! ASCII-only, so the shared predicates here test ASCII classes.
//!
//! This module owns identifier-case policy. Callers pass one identifier-shaped
//! token, which the lexer restricts to `[A-Za-z_][A-Za-z0-9_]*`.

/// Return whether `text` is an upstream lowercase name.
///
/// The predicate inspects only the first byte: the lexer has already limited
/// the remainder to identifier characters, so a leading `_` or ASCII lowercase
/// letter is the whole difference between `LcName` and `UcName`.
///
/// # Examples
///
/// ```rust,ignore
/// assert!(is_lc_name("row"));
/// assert!(is_lc_name("_row"));
/// assert!(!is_lc_name("Row"));
/// ```
pub(crate) fn is_lc_name(text: &str) -> bool {
    text.as_bytes()
        .first()
        .is_some_and(|first| matches!(first, b'_' | b'a'..=b'z'))
}

/// Return whether `text` is an upstream uppercase name.
///
/// # Examples
///
/// ```rust,ignore
/// assert!(is_uc_name("Row"));
/// assert!(!is_uc_name("row"));
/// assert!(!is_uc_name("_row"));
/// ```
pub(crate) fn is_uc_name(text: &str) -> bool {
    text.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
}

#[cfg(test)]
mod tests {
    //! Unit tests and properties for the identifier-case predicates.

    use proptest::prelude::*;
    use rstest::rstest;

    use super::{is_lc_name, is_uc_name};

    /// Text matching the lexer's identifier pattern.
    fn identifier_text() -> impl Strategy<Value = String> {
        let letter = prop_oneof![
            Just('_'),
            prop::char::range('a', 'z'),
            prop::char::range('A', 'Z')
        ];
        let continuation = prop_oneof![
            Just('_'),
            prop::char::range('a', 'z'),
            prop::char::range('A', 'Z'),
            prop::char::range('0', '9')
        ];
        (letter, prop::collection::vec(continuation, 0..=16))
            .prop_map(|(first, rest)| std::iter::once(first).chain(rest).collect())
    }

    proptest! {
        /// `L-LEX` and `INV-REFAC`: for identifier text, lowercase holds
        /// exactly when the first character is `_` or ASCII lowercase, and
        /// uppercase exactly when it is ASCII uppercase. This is the same
        /// classification the former private helpers implemented.
        #[test]
        fn lc_matches_the_leading_character(text in identifier_text()) {
            let first = text.chars().next().expect("generator yields a leading character");
            let expected_lc = first == '_' || first.is_ascii_lowercase();
            let expected_uc = first.is_ascii_uppercase();
            prop_assert_eq!(is_lc_name(&text), expected_lc, "text: {:?}", text);
            prop_assert_eq!(is_uc_name(&text), expected_uc, "text: {:?}", text);
        }
    }

    #[rstest]
    #[case::lowercase("row", true, false)]
    #[case::underscore("_row", true, false)]
    #[case::mixed_case_lower_start("rowId", true, false)]
    #[case::uppercase("Row", false, true)]
    #[case::mixed_case_upper_start("RowId", false, true)]
    #[case::digits_after_underscore("_2", true, false)]
    fn classifies_identifier_case(
        #[case] text: &str,
        #[case] expected_lc: bool,
        #[case] expected_uc: bool,
    ) {
        assert_eq!(
            is_lc_name(text),
            expected_lc,
            "unexpected lowercase classification for {text:?}"
        );
        assert_eq!(
            is_uc_name(text),
            expected_uc,
            "unexpected uppercase classification for {text:?}"
        );
    }

    #[test]
    fn empty_and_non_identifier_starts_are_neither_case() {
        for text in ["", "2row", "-row"] {
            assert!(!is_lc_name(text), "unexpected lowercase match for {text:?}");
            assert!(!is_uc_name(text), "unexpected uppercase match for {text:?}");
        }
    }
}
