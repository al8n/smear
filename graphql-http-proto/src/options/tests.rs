use core::{num::NonZeroU32, time::Duration};

use super::{Options, ResponseMedia, RoutePath};
use crate::cors::{AllowedOrigins, CorsPolicy, HeaderName, Origin};

#[test]
fn the_defaults_are_the_expected_values() {
  let opts = Options::default();

  // Routes.
  assert_eq!(opts.graphql_path().as_str(), "/graphql");
  assert_eq!(opts.download_prefix(), None);

  // Buffers and WebSocket feed slice.
  assert_eq!(opts.input_buffer_max().get(), 65_536);
  assert_eq!(opts.transmit_high_water().get(), 262_144);
  assert_eq!(opts.ws_feed_chunk().get(), 16_384);

  // Request bodies and h1-proto connection limits.
  assert_eq!(opts.plain_body_max(), 1_048_576);
  assert_eq!(opts.upload_total_max(), 1_073_741_824);
  assert_eq!(opts.max_body_bytes(), 1_073_741_824);
  assert_eq!(opts.max_chunk_framing_bytes(), 1_048_576);

  // WebSocket limits.
  assert_eq!(opts.ws_max_frame().get(), 1_048_576);
  assert_eq!(opts.ws_max_message().get(), 1_048_576);
  assert_eq!(opts.ws_keepalive(), Some(Duration::from_secs(30)));
  assert_eq!(opts.ws_close_timeout(), Duration::from_secs(5));

  // Multipart upload limits.
  assert_eq!(opts.part_head_max().get(), 8_192);
  assert_eq!(opts.operations_max().get(), 1_048_576);
  assert_eq!(opts.map_max().get(), 65_536);
  assert_eq!(opts.max_uploads(), 64);
  assert_eq!(opts.bytes_per_upload(), 1_073_741_824);
  assert_eq!(opts.upload_credit_max().get(), 262_144);
  assert_eq!(opts.spool_inflight_max().get(), 1_048_576);
  assert_eq!(opts.upload_wait_spool(), Duration::from_secs(1));

  // Document and response limits.
  assert_eq!(opts.json_max_depth().get(), 64);
  assert_eq!(opts.document_bytes_max().get(), 131_072);
  assert_eq!(opts.response_bytes_max().get(), 16_777_216);
  assert_eq!(opts.max_response_headers(), 32);
  assert_eq!(opts.response_header_bytes_max().get(), 8_192);

  // Timers and minimum rates.
  assert_eq!(opts.init_timeout(), Duration::from_secs(3));
  assert_eq!(opts.header_timeout(), Duration::from_secs(10));
  assert_eq!(opts.idle_timeout(), Duration::from_secs(60));
  assert_eq!(opts.body_idle_timeout(), Duration::from_secs(30));
  assert_eq!(opts.write_stall_timeout(), Duration::from_secs(30));
  assert_eq!(opts.min_request_rate().get(), 1_024);
  assert_eq!(opts.min_response_rate().get(), 1_024);
  assert_eq!(opts.rate_window(), Duration::from_secs(30));
  assert_eq!(opts.sse_keepalive(), Duration::from_secs(15));
  assert_eq!(opts.discard_max(), 1_048_576);
  assert_eq!(opts.linger_timeout(), Duration::from_secs(5));
  assert_eq!(opts.drain_timeout(), Duration::from_secs(30));
  assert_eq!(opts.abandoned_timeout(), Duration::from_secs(30));

  // Downloads splice chunk.
  assert_eq!(opts.splice_chunk_max().get(), 4_194_304);

  // CORS, WebSocket origins, CSRF, negotiation and expiry switches.
  assert_eq!(opts.cors(), &CorsPolicy::default());
  assert!(opts.ws_allowed_origins().is_empty());
  let csrf: Vec<&str> = opts.csrf_headers().iter().map(HeaderName::as_str).collect();
  assert_eq!(
    csrf,
    [
      "GraphQL-Require-Preflight",
      "Apollo-Require-Preflight",
      "X-Apollo-Operation-Name",
    ]
  );
  assert_eq!(opts.absent_accept(), ResponseMedia::Json);
  assert!(!opts.csrf_on_get());
  assert!(!opts.expiry_ends_downloads());
}

#[test]
fn default_is_new() {
  assert_eq!(Options::default(), Options::new());
}

#[test]
fn route_paths() {
  for bad in ["graphql", "/a?b", "/a#b", "", "/a b", "/a%2", "/a%ZZ"] {
    assert!(RoutePath::new(bad).is_err(), "expected `{bad}` refused");
  }
  for good in ["/", "/graphql", "/a%20b"] {
    let path = RoutePath::new(good).unwrap_or_else(|e| panic!("expected `{good}` accepted: {e}"));
    assert_eq!(path.as_str(), good);
  }
}

#[test]
fn the_feed_slice_reads_at_most_the_input_buffer() {
  let opts = Options::new().with_ws_feed_chunk(NonZeroU32::new(131_072).unwrap());
  assert_eq!(opts.ws_feed_chunk().get(), 65_536);

  let smaller = opts.with_input_buffer_max(NonZeroU32::new(32_768).unwrap());
  assert_eq!(smaller.ws_feed_chunk().get(), 32_768);
}

#[test]
fn the_input_buffer_holds_at_least_the_largest_request_head() {
  for (set, read) in [
    (1, 16_384),
    (8_192, 16_384),
    (16_383, 16_384),
    (16_384, 16_384),
    (16_385, 16_385),
  ] {
    let opts = Options::new()
      .with_input_buffer_max(NonZeroU32::new(set).unwrap())
      .with_ws_feed_chunk(NonZeroU32::MAX);
    assert_eq!(opts.input_buffer_max().get(), read, "set to {set}");
    assert_eq!(opts.ws_feed_chunk().get(), read, "set to {set}");
  }
}

#[test]
fn the_body_limits_resolve_against_each_other() {
  const GIB: u64 = 1_073_741_824;
  let read = |opts: &Options| {
    (
      opts.plain_body_max(),
      opts.upload_total_max(),
      opts.bytes_per_upload(),
    )
  };

  // The ceiling caps the route limits, and an unset file limit follows the total.
  let low = Options::new().with_max_body_bytes(1_000);
  assert_eq!(read(&low), (1_000, 1_000, 1_000));

  // Raising a route limit alone stops at the ceiling, which nothing raises implicitly.
  let total = Options::new().with_upload_total_max(4 * GIB);
  assert_eq!(read(&total), (1_048_576, GIB, GIB));
  assert_eq!(total.max_body_bytes(), GIB);
  let plain = Options::new().with_plain_body_max(4 * GIB);
  assert_eq!(read(&plain), (GIB, GIB, GIB));

  // Raising both moves the file limit too, in either order.
  let both = Options::new()
    .with_upload_total_max(4 * GIB)
    .with_max_body_bytes(8 * GIB);
  assert_eq!(read(&both), (1_048_576, 4 * GIB, 4 * GIB));
  let reversed = Options::new()
    .with_max_body_bytes(8 * GIB)
    .with_upload_total_max(4 * GIB);
  assert_eq!(reversed, both);

  // A file limit that is set stays as set.
  let per_file = both.with_bytes_per_upload(5);
  assert_eq!(read(&per_file), (1_048_576, 4 * GIB, 5));
}

#[test]
fn ws_origins_resolve_at_use_whatever_the_order() {
  let http_origin = Origin::new("https://http.example").unwrap();
  let ws_origin = Origin::new("https://ws.example").unwrap();

  let cors_list = CorsPolicy::new(
    AllowedOrigins::List {
      origins: vec![http_origin.clone()],
      null: true,
    },
    false,
  )
  .unwrap();

  // Without an explicit WS list, `ws_allowed_origins()` inherits CORS's explicit entries.
  let inherited = Options::new().with_cors(cors_list.clone());
  assert_eq!(inherited.ws_allowed_origins(), &[http_origin]);

  // Under `AllowedOrigins::Any`, an unset WS list still admits no origin.
  let any_cors = CorsPolicy::new(AllowedOrigins::Any, false).unwrap();
  let from_any = Options::new().with_cors(any_cors);
  assert!(from_any.ws_allowed_origins().is_empty());

  // Setting `ws_allowed_origins` before or after `with_cors` yields the same result.
  let cors_first = Options::new()
    .with_cors(cors_list.clone())
    .with_ws_allowed_origins(vec![ws_origin.clone()]);
  let ws_first = Options::new()
    .with_ws_allowed_origins(vec![ws_origin.clone()])
    .with_cors(cors_list);
  assert_eq!(
    cors_first.ws_allowed_origins(),
    core::slice::from_ref(&ws_origin)
  );
  assert_eq!(
    ws_first.ws_allowed_origins(),
    core::slice::from_ref(&ws_origin)
  );
}

#[cfg(feature = "serde")]
mod serde_tests {
  use core::fmt;

  use graphql_proto::json::{self, Elements, Members, Value};
  use serde::de::{
    self, Deserialize, DeserializeSeed, Deserializer, EnumAccess, MapAccess, SeqAccess,
    VariantAccess, Visitor,
  };

  use super::*;

  #[derive(Debug)]
  struct DeError(String);

  impl fmt::Display for DeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
      f.write_str(&self.0)
    }
  }

  impl core::error::Error for DeError {}

  impl de::Error for DeError {
    fn custom<T: fmt::Display>(msg: T) -> Self {
      Self(msg.to_string())
    }
  }

  struct JsonDe<'de>(Value<'de>);

  fn from_json<T: for<'de> Deserialize<'de>>(input: &str) -> Result<T, DeError> {
    let tape = json::read(input, json::DEFAULT_MAX_DEPTH)
      .map_err(|err| DeError(format!("json read error: {err:?}")))?;
    T::deserialize(JsonDe(tape.root()))
  }

  impl<'de> Deserializer<'de> for JsonDe<'de> {
    type Error = DeError;

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Self::Error> {
      match self.0 {
        Value::Null => visitor.visit_unit(),
        Value::Bool(b) => visitor.visit_bool(b),
        Value::Number(n) => {
          let s = n.as_str();
          if let Ok(u) = s.parse::<u64>() {
            visitor.visit_u64(u)
          } else if let Ok(i) = s.parse::<i64>() {
            visitor.visit_i64(i)
          } else if let Ok(f) = s.parse::<f64>() {
            visitor.visit_f64(f)
          } else {
            Err(de::Error::custom(format!("invalid number `{s}`")))
          }
        }
        Value::String(s) => visitor.visit_borrowed_str(s),
        Value::Array(elems) => visitor.visit_seq(JsonSeq(elems)),
        Value::Object(members) => visitor.visit_map(JsonMap {
          members,
          value: None,
        }),
      }
    }

    fn deserialize_option<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Self::Error> {
      match self.0 {
        Value::Null => visitor.visit_none(),
        other => visitor.visit_some(JsonDe(other)),
      }
    }

    fn deserialize_newtype_struct<V: Visitor<'de>>(
      self,
      _name: &'static str,
      visitor: V,
    ) -> Result<V::Value, Self::Error> {
      visitor.visit_newtype_struct(self)
    }

    fn deserialize_enum<V: Visitor<'de>>(
      self,
      _name: &'static str,
      _variants: &'static [&'static str],
      visitor: V,
    ) -> Result<V::Value, Self::Error> {
      match self.0 {
        Value::String(variant) => visitor.visit_enum(UnitEnum(variant)),
        Value::Object(mut members) => {
          let Some((variant, val)) = members.next() else {
            return Err(de::Error::custom("empty object for enum"));
          };
          if members.next().is_some() {
            return Err(de::Error::custom("enum object had more than one variant"));
          }
          visitor.visit_enum(MapEnum { variant, val })
        }
        _ => Err(de::Error::custom("expected string or object for enum")),
      }
    }

    serde::forward_to_deserialize_any! {
      bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
      bytes byte_buf unit unit_struct seq tuple tuple_struct map struct
      identifier ignored_any
    }
  }

  struct JsonSeq<'de>(Elements<'de>);

  impl<'de> SeqAccess<'de> for JsonSeq<'de> {
    type Error = DeError;

    fn next_element_seed<T: DeserializeSeed<'de>>(
      &mut self,
      seed: T,
    ) -> Result<Option<T::Value>, Self::Error> {
      match self.0.next() {
        Some(value) => seed.deserialize(JsonDe(value)).map(Some),
        None => Ok(None),
      }
    }
  }

  struct JsonMap<'de> {
    members: Members<'de>,
    value: Option<Value<'de>>,
  }

  impl<'de> MapAccess<'de> for JsonMap<'de> {
    type Error = DeError;

    fn next_key_seed<K: DeserializeSeed<'de>>(
      &mut self,
      seed: K,
    ) -> Result<Option<K::Value>, Self::Error> {
      match self.members.next() {
        Some((k, v)) => {
          self.value = Some(v);
          seed.deserialize(JsonDe(Value::String(k))).map(Some)
        }
        None => Ok(None),
      }
    }

    fn next_value_seed<V: DeserializeSeed<'de>>(
      &mut self,
      seed: V,
    ) -> Result<V::Value, Self::Error> {
      let value = self
        .value
        .take()
        .ok_or_else(|| de::Error::custom("value requested before key"))?;
      seed.deserialize(JsonDe(value))
    }
  }

  struct UnitEnum<'de>(&'de str);

  impl<'de> EnumAccess<'de> for UnitEnum<'de> {
    type Error = DeError;
    type Variant = Self;

    fn variant_seed<V: DeserializeSeed<'de>>(
      self,
      seed: V,
    ) -> Result<(V::Value, Self::Variant), Self::Error> {
      let val = seed.deserialize(JsonDe(Value::String(self.0)))?;
      Ok((val, self))
    }
  }

  impl<'de> VariantAccess<'de> for UnitEnum<'de> {
    type Error = DeError;

    fn unit_variant(self) -> Result<(), Self::Error> {
      Ok(())
    }

    fn newtype_variant_seed<T: DeserializeSeed<'de>>(
      self,
      _seed: T,
    ) -> Result<T::Value, Self::Error> {
      Err(de::Error::custom("expected unit variant"))
    }

    fn tuple_variant<V: Visitor<'de>>(
      self,
      _len: usize,
      _visitor: V,
    ) -> Result<V::Value, Self::Error> {
      Err(de::Error::custom("expected unit variant"))
    }

    fn struct_variant<V: Visitor<'de>>(
      self,
      _fields: &'static [&'static str],
      _visitor: V,
    ) -> Result<V::Value, Self::Error> {
      Err(de::Error::custom("expected unit variant"))
    }
  }

  struct MapEnum<'de> {
    variant: &'de str,
    val: Value<'de>,
  }

  impl<'de> EnumAccess<'de> for MapEnum<'de> {
    type Error = DeError;
    type Variant = MapVariant<'de>;

    fn variant_seed<V: DeserializeSeed<'de>>(
      self,
      seed: V,
    ) -> Result<(V::Value, Self::Variant), Self::Error> {
      let name = seed.deserialize(JsonDe(Value::String(self.variant)))?;
      Ok((name, MapVariant(self.val)))
    }
  }

  struct MapVariant<'de>(Value<'de>);

  impl<'de> VariantAccess<'de> for MapVariant<'de> {
    type Error = DeError;

    fn unit_variant(self) -> Result<(), Self::Error> {
      Err(de::Error::custom("expected data variant"))
    }

    fn newtype_variant_seed<T: DeserializeSeed<'de>>(
      self,
      seed: T,
    ) -> Result<T::Value, Self::Error> {
      seed.deserialize(JsonDe(self.0))
    }

    fn tuple_variant<V: Visitor<'de>>(
      self,
      _len: usize,
      visitor: V,
    ) -> Result<V::Value, Self::Error> {
      JsonDe(self.0).deserialize_seq(visitor)
    }

    fn struct_variant<V: Visitor<'de>>(
      self,
      _fields: &'static [&'static str],
      visitor: V,
    ) -> Result<V::Value, Self::Error> {
      JsonDe(self.0).deserialize_map(visitor)
    }
  }

  #[test]
  fn serde_empty_object_equals_default() {
    let parsed: Options = from_json("{}").unwrap();
    assert_eq!(parsed, Options::default());
  }

  #[test]
  fn serde_refuses_invalid_route_path_and_unknown_field() {
    assert!(from_json::<Options>(r#"{"graphql_path":"graphql"}"#).is_err());
    assert!(from_json::<Options>(r#"{"grafql_path":"/x"}"#).is_err());
  }

  #[test]
  fn serde_validates_cors_origin_and_header_names() {
    assert!(
      from_json::<Options>(r#"{"cors":{"allowed_origins":"Any","allow_credentials":true}}"#)
        .is_err()
    );
    assert!(
      from_json::<Options>(
        r#"{"cors":{"allowed_origins":{"List":{"null":true}},"allow_credentials":true}}"#
      )
      .is_err()
    );
    let null: Options =
      from_json(r#"{"cors":{"allowed_origins":{"List":{"null":true}}}}"#).unwrap();
    assert_eq!(
      null.cors().allowed_origins(),
      &AllowedOrigins::List {
        origins: Vec::new(),
        null: true,
      }
    );
    assert!(from_json::<Options>(r#"{"ws_allowed_origins":["not-an-origin"]}"#).is_err());
    assert!(from_json::<Options>(r#"{"csrf_headers":["Bad Header"]}"#).is_err());
    assert!(from_json::<Options>(r#"{"cors":{"unknown_field":1}}"#).is_err());

    let parsed: Options = from_json(
      r#"{"graphql_path":"/api/graphql","download_prefix":"/files","ws_keepalive":null,"cors":{"allowed_origins":"Any","allow_credentials":false}}"#,
    )
    .unwrap();
    assert_eq!(parsed.graphql_path().as_str(), "/api/graphql");
    assert_eq!(parsed.download_prefix().unwrap().as_str(), "/files");
    assert_eq!(parsed.ws_keepalive(), None);
    assert_eq!(parsed.cors().allowed_origins(), &AllowedOrigins::Any);
    assert!(!parsed.cors().allow_credentials());
    assert_eq!(parsed.cors().max_age(), Duration::from_secs(600));
  }
}
