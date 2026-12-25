//! The headers that the application adds to a response.

use graphql_http_proto::{ResponseHeaderError, ResponseHeaders};

use super::Harness;
use crate::app::Addition;

impl Harness {
  /// Has the application add the header `name: value` wherever `at` runs: `begin`, or the resolver
  /// of the field with that name.
  pub fn adds(&mut self, at: &'static str, name: &str, value: impl AsRef<[u8]>) {
    self.handler.adds.push(Addition {
      at,
      name: name.to_owned(),
      value: value.as_ref().to_vec(),
      told: Vec::new(),
    });
  }

  /// What the application was told for each header that it added so: the headers in the order of
  /// the calls to [`adds`](Self::adds), and each as often as it was added.
  pub fn told(&self) -> Vec<Result<(), ResponseHeaderError>> {
    let adds = self.handler.adds.iter();
    adds.flat_map(|addition| &addition.told).copied().collect()
  }

  /// Has the application keep what each operation from here on has for its response's headers.
  pub fn keep_headers(&mut self) {
    self.handler.headers = Some(Vec::new());
  }

  /// What the last operation that began had.
  pub fn headers(&self) -> Result<ResponseHeaders, ResponseHeaderError> {
    let kept = self.handler.headers.as_ref().expect("they are kept");
    kept.last().expect("an operation began").clone()
  }
}
