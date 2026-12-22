use std::io;

use super::{After, after};

#[test]
fn after_an_error() {
  let own = [
    io::ErrorKind::ConnectionAborted,
    io::ErrorKind::ConnectionReset,
    io::ErrorKind::Interrupted,
  ];
  for kind in own {
    assert_eq!(after(&kind.into()), After::Again, "{kind:?}");
  }
  let others = [
    io::ErrorKind::OutOfMemory,
    io::ErrorKind::PermissionDenied,
    io::ErrorKind::InvalidInput,
    io::ErrorKind::Other,
  ];
  for kind in others {
    assert_eq!(after(&kind.into()), After::Wait, "{kind:?}");
  }
  assert_eq!(after(&io::Error::from_raw_os_error(24)), After::Wait);
}
