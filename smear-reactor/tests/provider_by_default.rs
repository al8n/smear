//! The provider where none is installed. What is installed is the process's, so this has a process
//! of its own.

use smear_reactor::tls::{provider, rustls::crypto::CryptoProvider};

#[test]
fn the_provider_by_default() {
  assert!(CryptoProvider::get_default().is_none());
  let name = format!("{:?}", provider().secure_random);
  assert_eq!(name, "AwsLcRs");
  assert!(
    CryptoProvider::get_default().is_none(),
    "asking installs none"
  );
}
