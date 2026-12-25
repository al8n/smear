#![no_main]

use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
  graphql_http_proto_fuzz::bytes::multipart(data);
});
