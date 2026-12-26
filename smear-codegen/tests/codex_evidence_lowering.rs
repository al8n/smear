//! Evidence tests for the `smear-codegen` findings (`#3`, `#4`, `#5`, `#6`, `#10`).

use std::{path::Path, time::Instant};

use smear_codegen::{
  Base, BaseForm, CodegenOptions, DiagnosticKind, Output, SerdeOptions,
  build::{STACK, Schema, prepare, prepare_graphql},
  diagnostic::Diagnose,
  generate,
  graphqlx::{Layout, Limits, Lowering, Options, Package, SourceFile, Tier},
  syn,
};

/// Builds a single-file root package.
fn root_package(source: &str) -> Package<&str> {
  Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", source)])
}

/// Runs `f` on a thread sized to [`STACK`] matching `build::prepare`.
fn on_codegen_stack<T: Send>(f: impl FnOnce() -> T + Send) -> T {
  std::thread::scope(|scope| {
    std::thread::Builder::new()
      .stack_size(STACK)
      .spawn_scoped(scope, f)
      .expect("spawn codegen thread")
      .join()
      .expect("join codegen thread")
  })
}

/// Finding `#3` (high): reporting `unlowered-value` on a closed nested generic type with shared
/// default type arguments must not take exponential `O(8^k)` time in nesting depth `k`.
#[test]
fn lowering_03_high_exponential_ty_mentions_param_scaling() {
  let make_source = |depth: usize| -> String {
    let mut ty = String::from("Int");
    for _ in 0..depth {
      ty = format!("Fan<{ty}>");
    }
    format!(
      "scalar Fan<T, A = T, B = T, C = T, D = T, E = T, F = T, G = T>\n\
       type Query {{\n\
         probe: {ty} = 0 @repr(lang: \"rust\", type: \"i32\")\n\
       }}\n"
    )
  };

  let mut times_ns: Vec<(usize, u128, bool)> = Vec::new();
  for depth in [5usize, 6, 7, 8] {
    let source = make_source(depth);
    let root = root_package(&source);
    let generator = Base::new(CodegenOptions::new());
    let schema = Schema::new(&generator, &root, &[]);
    let analysis = schema.analyze(&Limits::new(), &Options::new());
    assert!(
      analysis.is_ok(),
      "depth={depth}: {:?}",
      analysis.diagnostics()
    );
    let texts = schema.bind(&analysis);
    let (elapsed_ns, output): (u128, Output) = on_codegen_stack(|| {
      let start = Instant::now();
      let out = generate(&generator, &analysis, &texts);
      (start.elapsed().as_nanos(), out)
    });
    let has_unlowered = output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::UnloweredValue.code());
    times_ns.push((depth, elapsed_ns, has_unlowered));
  }

  let all_unlowered = times_ns.iter().all(|&(_, _, ok)| ok);
  let t5 = times_ns[0].1;
  let t6 = times_ns[1].1;
  let t7 = times_ns[2].1;
  let t8 = times_ns[3].1;
  let ratio_7_6 = t7 as f64 / t6.max(1) as f64;
  let ratio_8_7 = t8 as f64 / t7.max(1) as f64;
  let ratio_8_6 = t8 as f64 / t6.max(1) as f64;

  eprintln!(
    "EVIDENCE lowering#3: all_unlowered={all_unlowered} t5={:.3}ms t6={:.3}ms t7={:.3}ms t8={:.3}ms ratio_7_6={ratio_7_6:.2}x ratio_8_7={ratio_8_7:.2}x ratio_8_6={ratio_8_6:.2}x",
    t5 as f64 / 1e6,
    t6 as f64 / 1e6,
    t7 as f64 / 1e6,
    t8 as f64 / 1e6
  );

  assert!(all_unlowered, "expected unlowered-value at all depths");
  assert!(
    ratio_8_7 < 4.0 && ratio_8_6 < 16.0,
    "exponential scaling detected in generate for unlowered-value: ratio_7_6={ratio_7_6:.2}x, ratio_8_7={ratio_8_7:.2}x, ratio_8_6={ratio_8_6:.2}x"
  );
}

/// Finding `#4` (high): `with_serde` must either refuse wide integers (`u64`) and maps
/// (`BTreeMap`) or emit serde adapters matching the lowered GraphQL wire format (`U64` string and
/// `[{key, value}]` entry list).
#[test]
fn lowering_04_high_serde_disagrees_with_lowered_graphql_wire_format() {
  let source = "\
type Query {
  n: u64!
  counts: BTreeMap<Int, Int!>!
}
";
  let root = root_package(source);
  let options = CodegenOptions::new().with_serde(Some(SerdeOptions::new()));
  let generator = Base::new(options);
  let schema = Schema::new(&generator, &root, &[]);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  let lowered = Lowering::new()
    .lower(&analysis)
    .unwrap_or_else(|reports| panic!("lowering failed: {reports:?}"));
  let sdl = lowered.sdl();
  let sdl_has_u64 = sdl.contains("scalar U64") && sdl.contains("n: U64!");
  let sdl_has_map_entry = sdl.contains("Entry {") && sdl.contains("key: Int!");

  let texts = schema.bind(&analysis);
  let output = on_codegen_stack(|| generate(&generator, &analysis, &texts));
  let codegen_ok = output.file().is_some();
  let file = output.file().unwrap_or("");
  let rust_n_plain_u64 = file.contains("n: u64");
  let rust_counts_plain_map = file.contains("BTreeMap<i32, i32>");
  let rust_has_serde_adapter = file.contains("serialize_with")
    || file.contains("deserialize_with")
    || file.contains("serde(with");

  eprintln!(
    "EVIDENCE lowering#4: codegen_ok={codegen_ok} sdl_has_u64={sdl_has_u64} sdl_has_map_entry={sdl_has_map_entry} rust_n_plain_u64={rust_n_plain_u64} rust_counts_plain_map={rust_counts_plain_map} rust_has_serde_adapter={rust_has_serde_adapter}"
  );
  assert!(sdl_has_u64 && sdl_has_map_entry);
  assert!(
    !codegen_ok || rust_has_serde_adapter,
    "with_serde accepted u64 and BTreeMap without wire-format serde adapters (plain u64={rust_n_plain_u64}, plain BTreeMap={rust_counts_plain_map})"
  );
}

/// Finding `#5` (medium): Rust codegen must refuse duplicate written fields in an input-object
/// default (`{ x: 1, x: 2 }`) rather than silently emitting `Point::new(2i32)`.
#[test]
fn lowering_05_medium_rust_codegen_silently_picks_last_duplicate_input_field() {
  let source = "\
input Point { x: Int! }
input Request { point: Point! = { x: 1, x: 2 } }
type Query { f(request: Request): Int }
";
  let root = root_package(source);
  let generator = Base::new(CodegenOptions::new());
  let schema = Schema::new(&generator, &root, &[]);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  let lowering_ok = Lowering::new().lower(&analysis).is_ok();
  let texts = schema.bind(&analysis);
  let output = on_codegen_stack(|| generate(&generator, &analysis, &texts));
  let codegen_ok = output.file().is_some();
  let error_count = output.diagnostics().error_count();
  let emitted_point_new_2 = output
    .file()
    .is_some_and(|file: &str| file.contains("Point::new(2i32)"));

  eprintln!(
    "EVIDENCE lowering#5: lowering_ok={lowering_ok} codegen_ok={codegen_ok} codegen_errors={error_count} emitted_point_new_2i32={emitted_point_new_2}"
  );
  assert!(
    !lowering_ok,
    "expected GraphQL lowering to refuse duplicate input field"
  );
  assert!(
    !codegen_ok && error_count > 0,
    "Rust codegen accepted duplicate input field {{ x: 1, x: 2 }} (emitted Point::new(2i32)={emitted_point_new_2})"
  );
}

/// Finding `#6` (medium): renaming the serde crate path (`SerdeOptions::with_path(::wire)`) must
/// still emit `#[serde(default, skip_serializing_if = "::vitrina::Presence::is_absent")]` on
/// `@rust(presence: true)` fields.
#[test]
fn lowering_06_medium_renamed_serde_breaks_presence_attributes() {
  let source = "\
input Patch { value: Int @rust(presence: true) }
type Query { update(patch: Patch): Int }
";
  let run_with_serde = |serde: SerdeOptions| -> String {
    let root = root_package(source);
    let options = CodegenOptions::new()
      .with_base_form(BaseForm::File)
      .with_serde(Some(serde));
    let generator = Base::new(options);
    let schema = Schema::new(&generator, &root, &[]);
    let prepared = prepare(
      &schema,
      &Limits::new(),
      &Options::new(),
      Path::new("out.rs"),
    )
    .unwrap_or_else(|failed| panic!("prepare failed: {failed}"));
    String::from(prepared.file())
  };

  let default_file = run_with_serde(SerdeOptions::new());
  let renamed_file = run_with_serde(SerdeOptions::new().with_path(syn::parse_quote!(::wire)));

  let default_has_presence_attr = default_file.contains("Presence::is_absent");
  let renamed_has_wire_derive =
    renamed_file.contains("::wire::Serialize") && renamed_file.contains("::wire::Deserialize");
  let renamed_has_presence_attr = renamed_file.contains("Presence::is_absent");

  eprintln!(
    "EVIDENCE lowering#6: default_has_presence_attr={default_has_presence_attr} renamed_has_wire_derive={renamed_has_wire_derive} renamed_has_presence_attr={renamed_has_presence_attr}"
  );
  assert!(default_has_presence_attr);
  assert!(renamed_has_wire_derive);
  assert!(
    renamed_has_presence_attr,
    "renaming serde path to ::wire omitted Presence::is_absent serde attribute on Patch.value"
  );
}

/// Finding `#10` (low): successful `prepare_graphql` must preserve a truncation notice in its
/// warnings when `Limits::max_diagnostics(0)` drops analysis warnings.
#[test]
fn lowering_10_low_successful_prepare_graphql_loses_truncation_signal() {
  let source = "\
scalar string
type Query { ok: Int }
";
  let root = root_package(source);
  let generator = Base::new(CodegenOptions::new());
  let schema = Schema::new(&generator, &root, &[]);

  let control = prepare_graphql(
    &schema,
    &Limits::new().with_max_diagnostics(10),
    &Options::new(),
    &Lowering::new(),
  )
  .unwrap_or_else(|failed| panic!("control prepare_graphql failed: {failed}"));
  let control_has_warning = !control.warnings().is_empty();

  let zero_result = prepare_graphql(
    &schema,
    &Limits::new().with_max_diagnostics(0),
    &Options::new(),
    &Lowering::new(),
  );
  let zero_ok = zero_result.is_ok();
  let zero_warnings = match &zero_result {
    Ok(prepared) => String::from(prepared.warnings()),
    Err(failed) => failed.to_string(),
  };

  eprintln!(
    "EVIDENCE lowering#10: control_has_warning={control_has_warning} zero_limit_ok={zero_ok} zero_limit_warnings={zero_warnings:?}"
  );
  assert!(
    control_has_warning,
    "control run should surface shadowed-primitive warning"
  );
  assert!(
    zero_ok,
    "expected prepare_graphql to succeed with warning only"
  );
  assert!(
    !zero_warnings.is_empty(),
    "successful prepare_graphql with max_diagnostics(0) returned empty warnings and dropped truncation signal"
  );
}
