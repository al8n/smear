//! The waivable class: the codes of smear's catalogue whose waiver smear-codegen honours.
//!
//! Deny by default. A waiver is honoured only for a code that meets two conditions:
//!
//! 1. **Its refusal keeps in the model what it refuses,** so that the generator's own rules still
//!    see it: each such shape the generator has no rule for is then `smear::codegen::unsupported`
//!    or `smear::codegen::unresolved`, never a file that leaves it out in silence. That denies the
//!    `smear::syntax` family, `unknown-item`, `invalid-directory-name` and `resource-limit`, each
//!    of which removes content from the model.
//! 2. **The generator can write what it refuses,** in this release or in a planned one, so that the
//!    waiver can buy a file. Where the generator would refuse every instance, a waiver buys another
//!    error code and nothing else. That denies `generic-enum` and `one-of-field-not-nullable`: the
//!    generator has no item for an enum with a type parameter, and no variant for a non-null field
//!    of a `@oneOf`.
//!
//! Every other code's waiver is ignored, and `analysis-not-ok`'s help says so. So is that of a code
//! a later smear adds, until a person classifies it.
//!
//! A code joins the class only with a test of what the model keeps for it, and the golden
//! `tests/golden/waivers.txt` lists every code of the catalogue with its class, so a code smear adds
//! fails that test until it is classified.
//!
//! # Only the rules' codes
//!
//! Each code of the class is one that smear's rules alone report. A rule reads the finished model
//! and writes nothing to it, so what it refuses stays in the model as it was written; and the rules'
//! errors mark the model only once every rule has walked, so no rule says less for another's.
//!
//! A phase's code is neither. A phase builds the model, and may leave out what it refuses; and its
//! error marks the contribution it points into before the rules walk, and every rule then says
//! nothing within that contribution. So two codes that keep most of what they refuse are denied
//! all the same, for what they do not keep:
//!
//! - `undefined-type`, name resolution's: it drops a whole where-predicate whose left side names
//!   nothing, as in `scalar Token<T> where Missing: MapKey`, and keeps no occurrence of it;
//! - `invalid-default-value`, coercion's: a default judged at an instantiation it does not fit, as
//!   `input Range<T = Int> { max: T = 10 }` is at `Range<String>`, keeps no unresolved value, and
//!   the error, at the occurrence, silences every rule in that occurrence's contribution.
//!
//! al8n/smear#339 asks smear to keep a trace of what each drops; `waivers::tests` pins both shapes,
//! and fails once smear keeps one, when the code may be classified again.

use smear_compiler::graphqlx::schema;
use tokora::diagnostic::Code;

/// The codes whose waiver is honoured, each with what the model keeps for it and the test that
/// pins that.
pub(crate) const WAIVABLE: &[Code] = &[
  // Keeps everything: no content is refused. A library analyzed as the root package has no query
  // root. Pinned by `a_library_without_a_query_root_generates_once_the_code_is_waived`.
  schema::MISSING_QUERY_ROOT_OPERATION_TYPE,
  // Keeps the union and its members, a member that is no object type included. Pinned by
  // `a_waived_non_object_union_member_is_a_variant`.
  schema::UNION_MEMBER_NOT_OBJECT,
  // Keeps the extension and everything it gives the schema, a route included: a library has no
  // schema to extend, and a downstream's route is an `extend schema`. Pinned by
  // `a_library_takes_a_route`.
  schema::SCHEMA_EXTENSION_WITHOUT_SCHEMA,
];

/// Whether a waiver of `code` is honoured: whether `code` is in the waivable class.
pub(crate) fn waivable(code: Code) -> bool {
  WAIVABLE.contains(&code)
}

#[cfg(test)]
mod tests;
