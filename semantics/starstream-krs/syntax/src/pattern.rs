//! Pattern forms used in binding, matching, and effect handlers.

use crate::{
    BindingPattern, BindingPatternSort, ScalarPattern, ScalarPatternSort, ScopedName,
    SourceIdentifier,
};

k::sorts! {
    DestructuringPattern: BindingPattern + ScalarPattern;
    StructuredBindingPattern: DestructuringPattern;
    PatternArguments;
    impl PatternArguments for BindingPattern;
    PatternFields;
    PatternField: PatternFields;
}

#[k::constructors(sort = StructuredBindingPattern, result = k::KResult)]
pub enum Structure {
    #[k::syntax("{name}({fields})")]
    NamedTuplePattern {
        name: ScopedName,
        fields: PatternArguments,
    },
    #[k::syntax("{name}()")]
    EmptyNamedTuplePattern { name: ScopedName },
    #[k::syntax("{name} {{ {fields} }}")]
    RecordPattern {
        name: ScopedName,
        fields: PatternFields,
    },
    #[k::syntax("{name} {{}}")]
    EmptyRecordPattern { name: ScopedName },
}

#[k::constructors(sort = PatternArguments, result = k::KResult)]
#[k::precedence((TrailingPatternArgument) > right(MorePatternArguments))]
pub enum PatternArgumentList {
    #[k::syntax("{value}, {rest}")]
    MorePatternArguments {
        value: BindingPattern,
        rest: PatternArguments,
    },
    #[k::syntax("{value},")]
    TrailingPatternArgument { value: BindingPattern },
}

#[k::constructors(sort = PatternField, result = k::KResult)]
pub enum Field {
    #[k::syntax("{name}: {pattern}")]
    FieldPattern {
        name: SourceIdentifier,
        pattern: BindingPattern,
    },
    #[k::syntax("{name}")]
    FieldShorthand { name: SourceIdentifier },
}

#[k::constructors(sort = PatternFields, result = k::KResult)]
#[k::precedence((TrailingPatternField) > right(MorePatternFields))]
pub enum PatternFieldList {
    #[k::syntax("{field}, {rest}")]
    MorePatternFields {
        field: PatternField,
        rest: PatternFields,
    },
    #[k::syntax("{field},")]
    TrailingPatternField { field: PatternField },
}
