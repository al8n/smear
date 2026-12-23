//! Draft §6.1 `GetOperation`: selecting the operation a request runs.
//!
//! One walk serves both [`get_operation`] (used before execution, e.g. by the session) and the
//! executor's metered lookup (`find`), so they can never disagree on which operation a name
//! selects.

use smear_parser::graphql::ast::{ExecutableDefinition, ExecutableDocument, OperationDefinition};

use crate::StartError;

#[cfg(all(test, feature = "std"))]
mod tests;

/// Draft §6.1 `GetOperation`, over every definition in document order.
///
/// `charge` is called once before each definition is inspected; returning `false` stops the walk
/// immediately with [`StartError::OperationLookupRefused`], reading nothing further.
pub(crate) fn find<'d, S>(
  doc: &'d ExecutableDocument<S>,
  name: Option<&str>,
  mut charge: impl FnMut() -> bool,
) -> Result<&'d OperationDefinition<S>, StartError>
where
  S: AsRef<[u8]>,
{
  let mut found = None;
  for described in doc.definitions() {
    if !charge() {
      return Err(StartError::OperationLookupRefused);
    }
    let ExecutableDefinition::Operation(operation) = described.node() else {
      continue;
    };
    match name {
      None => {
        if found.is_some() {
          return Err(StartError::AmbiguousOperation);
        }
        found = Some(operation);
      }
      Some(wanted) => {
        if let OperationDefinition::Named(named) = operation
          && named
            .name()
            .is_some_and(|op_name| op_name.source().as_ref() == wanted.as_bytes())
        {
          return Ok(operation);
        }
      }
    }
  }
  match (name, found) {
    (Some(_), _) => Err(StartError::UnknownOperation),
    (None, Some(operation)) => Ok(operation),
    (None, None) => Err(StartError::NoOperation),
  }
}

/// Draft §6.1 `GetOperation`: selects the operation named `name`, or the document's sole
/// operation when `name` is `None`.
///
/// # Errors
///
/// - [`StartError::NoOperation`] when `name` is `None` and the document holds no operation.
/// - [`StartError::AmbiguousOperation`] when `name` is `None` and the document holds more than
///   one operation.
/// - [`StartError::UnknownOperation`] when `name` is `Some` and no operation carries that name.
#[inline]
pub fn get_operation<'d, S>(
  doc: &'d ExecutableDocument<S>,
  name: Option<&str>,
) -> Result<&'d OperationDefinition<S>, StartError>
where
  S: AsRef<[u8]>,
{
  find(doc, name, || true)
}
