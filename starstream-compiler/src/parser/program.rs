use starstream_types::ast::{Definition, Spanned};

use super::{Parser, error::ParseContext};

impl Parser<'_> {
    /// Parse a full Starstream source file (sequence of top-level definitions).
    pub(crate) fn parse_program_definitions(&mut self) -> Vec<Spanned<Definition>> {
        self.with_context(ParseContext::Program, |p| {
            let mut definitions = Vec::new();
            while !p.at_eof() {
                let before = p.pos;
                if let Some(def) = p.parse_definition() {
                    definitions.push(def);
                } else {
                    p.sync_to_top_level();
                    // Guarantee forward progress on any unrecognized token.
                    if p.pos == before && !p.at_eof() {
                        p.bump();
                    }
                }
            }
            definitions
        })
    }
}
