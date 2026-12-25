#![no_main]

use graphql_http_proto_fuzz::script::{self, Script};
use libfuzzer_sys::fuzz_target;

fuzz_target!(|input: Script| {
  script::http(input);
});
