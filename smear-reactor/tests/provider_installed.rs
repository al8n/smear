//! The provider where one is installed. What is installed is the process's, so this has a process
//! of its own.

use smear_reactor::tls::{provider, rustls::crypto};

#[test]
#[allow(deprecated, reason = "it is the one that is not the default")]
fn the_provider_installed() {
  let installed = crypto::ring::default_provider().install_default();
  assert!(installed.is_ok());
  let name = format!("{:?}", provider().secure_random);
  assert_eq!(name, "Ring");
}
