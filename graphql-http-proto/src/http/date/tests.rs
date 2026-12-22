use super::{has_imf_fixdate, imf_fixdate};

#[test]
fn imf_fixdate_formats_valid_instants_and_refuses_out_of_range() {
  assert_eq!(
    imf_fixdate(1_700_000_000),
    Some(*b"Tue, 14 Nov 2023 22:13:20 GMT")
  );
  // 1899-12-31T23:59:59Z: refused by `format_imf_fixdate` (`YearBefore1900`).
  assert_eq!(imf_fixdate(-2_208_988_801), None);
  // 1900-01-01T00:00:00Z: earliest representable `IMF-fixdate`.
  assert_eq!(
    imf_fixdate(-2_208_988_800),
    Some(*b"Mon, 01 Jan 1900 00:00:00 GMT")
  );
  // 9999-12-31T23:59:59Z: latest representable `IMF-fixdate`.
  assert_eq!(
    imf_fixdate(253_402_300_799),
    Some(*b"Fri, 31 Dec 9999 23:59:59 GMT")
  );
  // 10000-01-01T00:00:00Z: refused by `HttpDate::from_unix_seconds` (`OutOfRange`).
  assert_eq!(imf_fixdate(253_402_300_800), None);
  assert_eq!(imf_fixdate(i64::MIN), None);
  assert_eq!(imf_fixdate(i64::MAX), None);
}

#[test]
fn the_range_check_agrees_with_the_formatter() {
  for unix in [
    i64::MIN,
    -2_208_988_801,
    -2_208_988_800,
    0,
    253_402_300_799,
    253_402_300_800,
    i64::MAX,
  ] {
    assert_eq!(
      has_imf_fixdate(unix),
      imf_fixdate(unix).is_some(),
      "at {unix}"
    );
  }
}
