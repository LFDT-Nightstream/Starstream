// A line comment ends at LF (U+000A) only; CR and Unicode line breaks remain inside the comment.
k::lexical! {
    StarstreamLineComment = "(\\/\\/[^\\n]*)";
}

// Match Starstream's White_Space characters while preserving K's comment boundaries.
k::layout! {
    r"(\/\*([^\*]|(\*+([^\*\/])))*\*+\/)",
    r"{StarstreamLineComment}",
    "[\\ \\t\\n-\\r\u{0085}\u{00A0}\u{1680}\u{2000}-\u{200A}\u{2028}\u{2029}\u{202F}\u{205F}\u{3000}]",
}
