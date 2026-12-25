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

#[cfg(feature = "tokio")]
#[tokio::test]
async fn nodelay_is_set() {
  use agnostic_net::{TcpStream as _, tokio::TcpListener};

  use super::Accepts;

  let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
  let address = listener.local_addr().unwrap();
  let listener = TcpListener::from(listener);
  let _client = tokio::net::TcpStream::connect(address).await.unwrap();
  let (socket, _) = Accepts::accept(&listener).await.unwrap();
  let stream = Accepts::prepare(&listener, socket).unwrap();
  assert!(stream.nodelay().unwrap());
}
