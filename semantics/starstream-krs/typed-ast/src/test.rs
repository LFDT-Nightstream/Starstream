//! Descriptions attached to embedded test declarations.

use k::builtin::string;

k::sorts! { TestDescription; }

#[k::constructors(sort = TestDescription, result = k::KResult, internal)]
pub enum Description {
    #[k::syntax("#anonymousTest")]
    Anonymous(),
    #[k::syntax("#namedTest({value})")]
    Named { value: string::String },
}

#[k::function(total, internal)]
pub fn DescriptionText(description: k::Term<TestDescription>) -> k::Term<string::String>;

k::equations! {
    for DescriptionText;
    anonymous_description: (Description::Anonymous()) => "";
    named_description: (Description::Named(value)) => value;
}
