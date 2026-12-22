//! A variant named `Error` must not clash with `TryFrom::Error`.

use diesel::deserialize::FromSqlRow;
use diesel::expression::AsExpression;
use diesel::sql_types::{Integer, VarChar};
use diesel_enum_case::DbEnum;
use std::convert::TryFrom;

#[derive(Debug)]
pub struct Unknown(pub String);

impl std::fmt::Display for Unknown {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for Unknown {}

impl Unknown {
    fn new(message: String) -> Self {
        Self(message)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, FromSqlRow, AsExpression, DbEnum)]
#[diesel(sql_type = VarChar)]
#[diesel_enum(error_fn = Unknown::new)]
#[diesel_enum(error_type = Unknown)]
#[diesel_enum(case = "camelCase")]
pub enum Text {
    InProgress,
    Error,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, FromSqlRow, AsExpression, DbEnum)]
#[diesel(sql_type = Integer)]
#[diesel_enum(error_fn = Unknown::new)]
#[diesel_enum(error_type = Unknown)]
pub enum Number {
    Ok,
    Error,
}

#[test]
fn text_variants_convert_both_ways() {
    for (variant, stored) in [(Text::InProgress, "inProgress"), (Text::Error, "error")] {
        let written: String = variant.into();
        assert_eq!(written, stored);
        assert_eq!(Text::try_from(stored.to_string()).unwrap(), variant);
    }
}

#[test]
fn integer_variants_convert_both_ways() {
    for (variant, stored) in [(Number::Ok, 0), (Number::Error, 1)] {
        let written: i32 = variant.into();
        assert_eq!(written, stored);
        assert_eq!(Number::try_from(stored).unwrap(), variant);
    }
}

#[test]
fn an_unknown_value_returns_the_configured_error() {
    let Unknown(message) = Text::try_from("missing".to_string()).unwrap_err();
    assert_eq!(message, "Unexpected `Text`: missing");
}
