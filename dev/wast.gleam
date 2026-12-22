import bigi.{type BigInt}
import exception
import filepath
import gl_wasm/wasm
import gl_wat as w
import gleam/bit_array
import gleam/bytes_tree
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/pair
import gleam/result
import gleam/string
import gleam/time/duration
import gleam/time/timestamp
import nibble
import nibble/lexer
import run
import simplifile
import wat_to_wasm

pub type Literal {
  LiteralI32(Int)
  LiteralI64(BigInt)
  LiteralF32(w.FullFloat)
  LiteralF64(w.FullFloat)
  LiteralNullUnspecified
  LiteralNull(RefType)
  LiteralRef(RefType, Int)
}

pub type RefType {
  RefFunc
  RefExtern
  RefHost
  RefArray
  RefStruct
  RefI31
  RefEq
  RefAny
  RefExn
  RefNone
  RefNoFunc
  RefNoExtern
  RefNoExn
}

const ref_types = [
  #("func", "ref.func", RefFunc),
  #("extern", "ref.extern", RefExtern),
  #("host", "ref.host", RefHost),
  #("array", "ref.array", RefArray),
  #("struct", "ref.struct", RefStruct),
  #("i31", "ref.i31", RefI31),
  #("eq", "ref.eq", RefEq),
  #("any", "ref.any", RefAny),
  #("exn", "ref.exn", RefExn),
  #("none", "ref.none", RefExn),
  #("nofunc", "ref.nofunc", RefExn),
  #("noextern", "ref.noextern", RefExn),
  #("noexn", "ref.noexn", RefExn),
]

type NormalizedModule =
  w.Module(Int, w.TypeUse(Int))

pub type Expectation {
  Literal(Literal)
  TypeExpectation(RefType)
  ExpectF32CanonicalNaN
  ExpectF32ArithmeticNaN
  ExpectF64CanonicalNaN
  ExpectF64ArithmeticNaN
}

pub type Invoke {
  Invoke(module_id: Option(String), name: String, args: List(Literal))
}

pub type MalformedModule {
  MalformedBinary(BitArray)
  MalformedText(String)
}

pub type InvalidModule {
  InvalidBinary(BitArray)
  InvalidText(String)
  InvalidParsed(w.ParsedModule)
}

pub type ModuleContent {
  ModuleText(NormalizedModule)
  ModuleBinary(BitArray)
}

pub type TestCase {
  AssertMalformed(line: Int, module: MalformedModule, reason: String)
  AssertInvalid(line: Int, module: InvalidModule, reason: String)
  Module(line: Int, id: Option(String), module: ModuleContent)
  ModuleDefinition(line: Int, id: Option(String), module: ModuleContent)
  AssertReturn(line: Int, invoke: Invoke, expect: List(Expectation))
  AssertGet(
    line: Int,
    module_id: Option(String),
    global_name: String,
    expect: Expectation,
  )
  AssertException(line: Int, invoke: Invoke)
  AssertTrap(line: Int, invoke: Invoke, reason: String)
  AssertTrapOnInit(line: Int, module: NormalizedModule, reason: String)
  AssertExhaustion(line: Int, invoke: Invoke, reason: String)
  AssertUnlinkable(line: Int, module: NormalizedModule, reason: String)
  Register(line: Int, name: String, id: Option(String))
  ModuleInstance(line: Int, instance_id: String, module_id: String)
}

pub fn wast_parser() {
  use test_cases <- nibble.do(nibble.many(test_case_parser()))
  use _ <- nibble.do(nibble.eof())
  nibble.return(test_cases)
}

fn test_case_parser() {
  nibble.one_of([
    module_parser(),
    invoke_as_assert_parser(),
    assert_return_parser(),
    assert_exception_parser(),
    assert_trap_parser(),
    assert_exhaustion_parser(),
    assert_unlinkable_parser(),
    assert_invalid_parser(),
    assert_malformed_parser(),
    register_parser(),
  ])
}

fn assert_invalid_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_invalid")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  use _ <- nibble.do(nibble.token(w.LKeyword("module")))
  use module <- nibble.do(
    nibble.one_of([
      binary_module_parser() |> nibble.map(InvalidBinary),
      quoted_module_parser() |> nibble.map(InvalidText),
      {
        use module <- nibble.do(w.module_parser())
        nibble.return(InvalidParsed(module))
      },
    ]),
  )
  use _ <- nibble.do(nibble.token(w.RParen))
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertInvalid(line, module, reason))
}

fn assert_malformed_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_malformed")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  use _ <- nibble.do(nibble.token(w.LKeyword("module")))
  use module <- nibble.do(
    nibble.one_of([
      quoted_module_parser() |> nibble.map(MalformedText),
      binary_module_parser() |> nibble.map(MalformedBinary),
    ]),
  )
  use _ <- nibble.do(nibble.token(w.RParen))
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertMalformed(line, module, reason))
}

fn register_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("register")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  use name <- nibble.do(w.string_parser())
  use id <- nibble.do(w.id_parser() |> nibble.optional)
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(Register(line, name, id))
}

fn quoted_module_parser() -> nibble.Parser(String, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.Keyword("quote")))
  use module <- nibble.do(nibble.many1(w.string_parser()))
  let module = string.join(module, "\n")
  nibble.return(module)
}

fn binary_module_parser() {
  use _ <- nibble.do(nibble.token(w.Keyword("binary")))
  use module <- nibble.do(nibble.many1(w.string_bytes_parser()))
  let module = bit_array.concat(module)
  nibble.return(module)
}

fn module_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("module")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  nibble.one_of([
    {
      use _ <- nibble.do(nibble.token(w.Keyword("instance")) |> nibble.optional)
      use instance_id <- nibble.do(w.id_parser())
      use module_id <- nibble.do(w.id_parser())
      use _ <- nibble.do(nibble.token(w.RParen))
      nibble.return(ModuleInstance(line:, instance_id:, module_id:))
    },
    {
      use def <- nibble.do(
        nibble.token(w.Keyword("definition")) |> nibble.optional,
      )
      use id <- nibble.do(w.id_parser() |> nibble.optional())
      let constr = case def {
        Some(_) -> ModuleDefinition(line:, id:, module: _)
        None -> Module(line:, id:, module: _)
      }
      nibble.one_of([
        {
          use bytes <- nibble.do(binary_module_parser())
          use _ <- nibble.do(nibble.token(w.RParen))
          nibble.return(ModuleBinary(bytes))
        },
        {
          use module <- nibble.do(resolved_module_parser())
          use _ <- nibble.do(nibble.token(w.RParen))
          nibble.return(ModuleText(module))
        },
      ])
      |> nibble.map(constr)
    },
  ])
}

type InvokeOrModule {
  IsInvoke(Invoke)
  IsModule(NormalizedModule)
}

fn assert_trap_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_trap")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  use action <- nibble.do(
    nibble.one_of([
      invoke_parser() |> nibble.map(IsInvoke),
      resolved_module_parser()
        |> nibble.map(IsModule),
    ]),
  )
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  case action {
    IsInvoke(invoke) -> AssertTrap(line, invoke:, reason:)
    IsModule(module) -> AssertTrapOnInit(line:, module:, reason:)
  }
  |> nibble.return
}

fn resolved_module_parser() -> nibble.Parser(NormalizedModule, w.Token, a) {
  use mod <- nibble.do(w.module_parser())
  case w.resolve_indices(mod) {
    Ok(mod) -> nibble.return(mod)
    Error(e) -> nibble.fail(e)
  }
}

fn assert_exhaustion_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_exhaustion")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  use invoke <- nibble.do(invoke_parser())
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertExhaustion(line, invoke:, reason:))
}

fn assert_unlinkable_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_unlinkable")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  use module <- nibble.do(resolved_module_parser())
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertUnlinkable(line, module:, reason:))
}

fn assert_return_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_return")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  nibble.one_of([
    {
      use invoke <- nibble.do(invoke_parser())
      use expect <- nibble.do(nibble.many(expectation_parser()))
      use _ <- nibble.do(nibble.token(w.RParen))
      nibble.return(AssertReturn(line, invoke:, expect:))
    },
    {
      use _ <- nibble.do(nibble.token(w.LKeyword("get")))
      use module_id <- nibble.do(w.id_parser() |> nibble.optional)
      use global_name <- nibble.do(w.string_parser())
      use _ <- nibble.do(nibble.token(w.RParen))
      use expect <- nibble.do(expectation_parser())
      use _ <- nibble.do(nibble.token(w.RParen))
      nibble.return(AssertGet(line:, module_id:, global_name:, expect:))
    },
  ])
}

fn assert_exception_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_exception")))
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  use invoke <- nibble.do(invoke_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertException(line, invoke:))
}

fn invoke_as_assert_parser() {
  use invoke <- nibble.do(invoke_parser())
  use lexer.Span(row_start: line, ..) <- nibble.do(nibble.span())
  nibble.return(AssertReturn(line, invoke:, expect: []))
}

fn literal_parser() -> nibble.Parser(Literal, w.Token, a) {
  use exp <- nibble.do(expectation_parser())
  case exp {
    Literal(l) -> nibble.return(l)
    _ -> nibble.fail("Expected a literal value")
  }
}

fn expectation_parser() -> nibble.Parser(Expectation, w.Token, a) {
  nibble.one_of(
    list.map(ref_types, fn(t) {
      let #(_, str, ref) = t

      use _ <- nibble.do(nibble.token(w.LKeyword(str)))
      use idx <- nibble.do(w.int32_parser() |> nibble.optional)
      use _ <- nibble.do(nibble.token(w.RParen))
      nibble.return(case idx {
        Some(idx) -> Literal(LiteralRef(ref, idx))
        None -> TypeExpectation(ref)
      })
    })
    |> list.append([
      {
        use _ <- nibble.do(nibble.token(w.LKeyword("i32.const")))
        use val <- nibble.do(w.int32_parser())
        use _ <- nibble.do(nibble.token(w.RParen))
        nibble.return(Literal(LiteralI32(val)))
      },
      {
        use _ <- nibble.do(nibble.token(w.LKeyword("i64.const")))
        use val <- nibble.do(w.int64_parser())
        use _ <- nibble.do(nibble.token(w.RParen))
        nibble.return(Literal(LiteralI64(val)))
      },
      {
        use _ <- nibble.do(nibble.token(w.LKeyword("f32.const")))
        use val <- nibble.do(
          nibble.one_of([
            nibble.token(w.Float("nan:canonical"))
              |> nibble.replace(ExpectF32CanonicalNaN),
            nibble.token(w.Float("nan:arithmetic"))
              |> nibble.replace(ExpectF32ArithmeticNaN),
            w.float_parser(w.Float32)
              |> nibble.map(LiteralF32)
              |> nibble.map(Literal),
          ]),
        )
        use _ <- nibble.do(nibble.token(w.RParen))
        nibble.return(val)
      },
      {
        use _ <- nibble.do(nibble.token(w.LKeyword("f64.const")))
        use val <- nibble.do(
          nibble.one_of([
            nibble.token(w.Float("nan:canonical"))
              |> nibble.replace(ExpectF64CanonicalNaN),
            nibble.token(w.Float("nan:arithmetic"))
              |> nibble.replace(ExpectF64ArithmeticNaN),
            w.float_parser(w.Float64)
              |> nibble.map(LiteralF64)
              |> nibble.map(Literal),
          ]),
        )
        use _ <- nibble.do(nibble.token(w.RParen))
        nibble.return(val)
      },
      {
        use _ <- nibble.do(nibble.token(w.LKeyword("ref.null")))
        use lit <- nibble.do(
          nibble.one_of(
            list.map(ref_types, fn(t) {
              let #(str, _, ref) = t
              nibble.token(w.Keyword(str)) |> nibble.replace(LiteralNull(ref))
            }),
          )
          |> nibble.optional,
        )
        use _ <- nibble.do(nibble.token(w.RParen))
        case lit {
          Some(lit) -> lit
          None -> LiteralNullUnspecified
        }
        |> Literal
        |> nibble.return
      },
      ..list.map(ref_types, fn(t) {
        let #(_, str, ref) = t
        use _ <- nibble.do(nibble.token(w.LKeyword(str)))
        use idx <- nibble.do(w.int32_parser())
        use _ <- nibble.do(nibble.token(w.RParen))
        nibble.return(Literal(LiteralRef(ref, idx)))
      })
    ]),
  )
}

fn invoke_parser() -> nibble.Parser(Invoke, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("invoke")))
  use module_id <- nibble.do(w.id_parser() |> nibble.optional)
  use name <- nibble.do(w.string_parser())
  use args <- nibble.do(nibble.many(literal_parser()))
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(Invoke(module_id:, name:, args:))
}

type TestResult {
  Boom(line: Int, error: String)
  Fail(line: Int, expect: String, actual: String)
  Skip(line: Int, reason: String)
  Pass(line: Int)
}

type TestContext {
  TestContext(
    modules: List(run.Module),
    instances: List(run.Instance),
    modules_by_id: Dict(String, run.Module),
    instances_by_id: Dict(String, run.Instance),
    module: Option(run.Module),
    instance: Option(run.Instance),
    imports: run.Imports,
    num_pass: Int,
    num_skip: Int,
    num_fail: Int,
    num_boom: Int,
    results: List(TestResult),
    duration_lex: duration.Duration,
    duration_parse: duration.Duration,
    duration_run: duration.Duration,
  )
}

type TestFileError(a) {
  LexerError(lexer.Error)
  ParseError(List(nibble.DeadEnd(w.Token, a)))
  IgnoredError(String)
}

fn new_test_context() {
  let assert Ok(spectest) =
    {
      "(module\n"
      <> "(func (export \"print\"))\n"
      <> "(func (export \"print_i32\") (param i32))\n"
      <> "(func (export \"print_i64\") (param i64))\n"
      <> "(func (export \"print_f32\") (param f32))\n"
      <> "(func (export \"print_f64\") (param f64))\n"
      <> "(func (export \"print_i32_f32\") (param i32 f32))\n"
      <> "(func (export \"print_f64_f64\") (param f64 f64))\n"
      <> "(memory (export \"memory\") 1 2)\n"
      <> "(global (export \"global_i32\") i32 (i32.const 666))\n"
      <> "(global (export \"global_i64\") i64 (i64.const 666))\n"
      <> "(global (export \"global_f32\") f32 (f32.const 666.6))\n"
      <> "(global (export \"global_f64\") f64 (f64.const 666.6))\n"
      <> "(table (export \"table\") 10 20 funcref)\n"
      <> ")"
    }
    |> try_parse
    |> result.try(try_compile)
  let assert Ok(spectest) = run.instantiate(spectest, dict.new())
  let assert Ok(imports) = run.exports_as_imports(spectest, "spectest")
  TestContext(
    [],
    [],
    dict.new(),
    dict.new(),
    None,
    None,
    imports,
    0,
    0,
    0,
    0,
    [],
    duration.seconds(0),
    duration.seconds(0),
    duration.seconds(0),
  )
}

pub const testsuite_dir = "spec/test/core/"

const branch_name = "wasm-3.0"

const reports_dir = "reports/"

pub fn main() {
  run.set_max_module_loads_per_second(5000)
  let assert Ok(_) = simplifile.clear_directory(reports_dir)
  let assert Ok(files) = simplifile.get_files(testsuite_dir)
  let files =
    files
    |> list.filter(string.ends_with(_, ".wast"))
    |> list.map(fn(name) {
      name
      |> string.remove_prefix(testsuite_dir)
      |> string.remove_suffix(".wast")
    })

  let ignored =
    list.filter_map(files, fn(name) {
      case
        string.starts_with(name, "simd/")
        || string.starts_with(name, "relaxed-simd/")
      {
        True -> Ok(#(name, "SIMD not supported"))
        False -> Error(Nil)
      }
    })
    |> dict.from_list

  let results =
    files
    |> list.sort(string.compare)
    |> list.map(fn(name) {
      case dict.get(ignored, name) {
        Ok(reason) -> {
          #(name, Error(IgnoredError(reason)))
        }
        Error(_) -> {
          let res = run_wast_file(name)
          case res {
            Ok(_) -> Nil
            Error(e) -> io.println(describe_error(e))
          }
          #(name, res)
        }
      }
    })

  let report =
    results
    |> list.map(fn(outcome) {
      let #(name, outcome) = outcome
      case outcome {
        Ok(res) ->
          "<tr><td><a href='"
          <> name
          <> ".html'>"
          <> name
          <> "</a></td>"
          <> summary(res)
          <> "</td>"
        Error(IgnoredError(reason)) ->
          "<tr><td> "
          <> name
          <> "</td><td colspan='7'>🙈 "
          <> reason
          <> "</td></tr>"
        Error(e) ->
          "<tr><td> "
          <> name
          <> "</td><td colspan='7'>💥 "
          <> describe_error(e)
          <> "</td></tr>"
      }
    })
    |> string.join("\n")

  let #(passed, fail) = result.partition(list.map(results, pair.second))
  let #(fail, skip) =
    list.partition(fail, fn(res) {
      case res {
        IgnoredError(_) -> False
        _ -> True
      }
    })
  let pass = list.length(passed)
  let fail = list.length(fail)
  let skip = list.length(skip)

  let total =
    list.fold(passed, new_test_context(), fn(ctx, res) {
      TestContext(
        ..ctx,
        num_pass: ctx.num_pass + res.num_pass,
        num_skip: ctx.num_skip + res.num_skip,
        num_fail: ctx.num_fail + res.num_fail,
        num_boom: ctx.num_boom + res.num_boom,
        duration_lex: duration.add(ctx.duration_lex, res.duration_lex),
        duration_parse: duration.add(ctx.duration_parse, res.duration_parse),
        duration_run: duration.add(ctx.duration_run, res.duration_run),
      )
    })

  let assert Ok(_) =
    simplifile.write(
      reports_dir <> "index.html",
      "<html>"
        <> html_head
        <> "<p>Parsed: "
        <> int.to_string(pass)
        <> "; Error: "
        <> int.to_string(fail)
        <> "; Skipped: "
        <> int.to_string(skip)
        <> "</p><table><tr><th>Total</th>"
        <> summary(total)
        <> "</tr>"
        <> report
        <> "</table></html>",
    )
  Nil
}

fn describe_error(e: TestFileError(a)) -> String {
  case e {
    IgnoredError(reason) -> "Ignored: " <> reason
    LexerError(lexer.NoMatchFound(row:, col:, lexeme:)) ->
      "Lexer@"
      <> int.to_string(row)
      <> ":"
      <> int.to_string(col)
      <> ": "
      <> string.inspect(ellipsize(lexeme, 20))
    ParseError(e) ->
      string.inspect(
        list.chunk(e, fn(e) { e.pos })
        |> list.map(fn(es) {
          case es {
            [] -> panic
            [e, ..] -> #(e.pos, list.map(es, fn(e) { e.problem }))
          }
        }),
      )
  }
}

fn ellipsize(lexeme: String, max_len: Int) -> String {
  let short = string.slice(lexeme, 0, max_len)
  case short != lexeme {
    True -> short <> "…"
    False -> short
  }
}

const html_head =
  "<head>"
  <> "<style>.pass { display: none; } th, td { border: 1px solid gray; } .num { text-align: right; }</style></head>"

fn run_wast_file(test_name) -> Result(TestContext, TestFileError(a)) {
  io.println("")
  io.println(string.repeat("=", 80))
  io.println("")
  io.println(test_name)
  io.println("")
  let t0 = timestamp.system_time()
  let assert Ok(src) = simplifile.read(testsuite_dir <> test_name <> ".wast")
  use tokens <- result.try(
    lexer.run_advanced(src, w.Normal, w.lexer()) |> result.map_error(LexerError),
  )
  let t1 = timestamp.system_time()
  use test_cases <- result.try(
    nibble.run(tokens, wast_parser()) |> result.map_error(ParseError),
  )
  let t2 = timestamp.system_time()
  let res = run_tests(test_cases)
  let t3 = timestamp.system_time()
  io.println("")
  io.println(
    "Pass: "
    <> int.to_string(res.num_pass)
    <> " Fail: "
    <> int.to_string(res.num_fail)
    <> " Skip: "
    <> int.to_string(res.num_skip)
    <> " Boom: "
    <> int.to_string(res.num_boom),
  )

  let res =
    TestContext(
      ..res,
      duration_lex: timestamp.difference(t0, t1),
      duration_parse: timestamp.difference(t1, t2),
      duration_run: timestamp.difference(t2, t3),
    )
  let timings = format_timings(res)

  let report =
    list.reverse(res.results)
    |> list.map(fn(res) {
      "<tr class='"
      <> result_name(res)
      <> "'><td><a href='https://www.github.com/WebAssembly/spec/blob/"
      <> branch_name
      <> "/test/core/"
      <> test_name
      <> ".wast#L"
      <> int.to_string(res.line)
      <> "'>"
      <> int.to_string(res.line)
      <> "</a></td>"
      <> case res {
        // TODO: HTML escape
        Boom(line: _, error:) -> {
          "<td colspan=2>💥 " <> error <> "</td></tr>"
        }
        Fail(line: _, expect:, actual:) -> {
          "<td>👎 " <> expect <> "</td><td>" <> actual <> "</td>"
        }
        Skip(line: _, reason:) -> {
          "<td colspan=2>🙈 " <> reason <> "</td>"
        }
        Pass(line: _) -> {
          "<td colspan=2>✅</td>"
        }
      }
    })
  // If we can't write the report, crash
  let assert Ok(_) =
    simplifile.create_directory_all(
      "reports/" <> filepath.directory_name(test_name),
    )
  let assert Ok(_) =
    simplifile.write(
      "reports/" <> test_name <> ".html",
      "<html>"
        <> html_head
        <> "<body><table>"
        <> summary(res)
        <> "</table><p>"
        <> timings
        <> "</p><table>"
        <> "<tr><th></th><th>Expected</th><th>Actual</th></tr>"
        <> string.join(report, "\n")
        <> "</table></body></html>",
    )
  Ok(res)
}

fn format_timings(res: TestContext) -> String {
  [
    #("lex", res.duration_lex),
    #("parse", res.duration_parse),
    #("run", res.duration_run),
  ]
  |> list.map(fn(ival) {
    let #(lbl, diff) = ival
    lbl <> ": " <> int.to_string(duration.to_milliseconds(diff)) <> "ms"
  })
  |> string.join("; ")
}

fn summary(res: TestContext) -> String {
  "<td class='num'>"
  <> int.to_string(res.num_pass)
  <> " ✅</td><td class='num'>"
  <> int.to_string(res.num_skip)
  <> " 🙈</td><td class='num'>"
  <> int.to_string(res.num_fail)
  <> " 👎</td><td class='num'>"
  <> int.to_string(res.num_boom)
  <> " 💥</td><td class='num'>"
  <> int.to_string(duration.to_milliseconds(res.duration_lex))
  <> "ms</td><td class='num'>"
  <> int.to_string(duration.to_milliseconds(res.duration_parse))
  <> "ms</td><td class='num'>"
  <> int.to_string(duration.to_milliseconds(res.duration_run))
  <> "ms</td>"
}

fn result_name(res: TestResult) -> String {
  case res {
    Boom(..) -> "boom"
    Fail(..) -> "fail"
    Skip(..) -> "skip"
    Pass(..) -> "pass"
  }
}

fn run_tests(test_cases) {
  let ctx =
    list.fold(test_cases, new_test_context(), fn(ctx, test_case) {
      case run_test_case(ctx, test_case) {
        Ok(ctx) -> ctx
        Error(ex) -> done(ctx, Boom(test_case.line, string.inspect(ex)))
      }
    })
  list.each(ctx.instances, run.destroy)
  list.each(ctx.modules, run.unload)
  TestContext(
    ..ctx,
    imports: dict.new(),
    instances: [],
    modules: [],
    instance: None,
    module: None,
  )
}

fn run_test_case(ctx, test_case) {
  use <- exception.rescue()
  case test_case {
    AssertMalformed(line:, module: MalformedText(module), reason:) -> {
      case try_parse(module) {
        Ok(_) -> done(ctx, Fail(line, "malformed: " <> reason, "valid"))
        Error(_) -> done(ctx, Pass(line))
      }
    }
    AssertMalformed(line:, module: MalformedBinary(bytes), reason:) ->
      case run.load_wasm(bytes) {
        Ok(mod) -> {
          run.unload(mod)
          done(ctx, Fail(line, "invalid: " <> reason, "valid"))
        }
        Error(_) -> done(ctx, Pass(line))
      }
    AssertInvalid(line:, module: InvalidBinary(bytes), reason:) ->
      case run.load_wasm(bytes) {
        Ok(mod) -> {
          run.unload(mod)
          done(ctx, Fail(line, "invalid: " <> reason, "valid"))
        }
        Error(_) -> done(ctx, Pass(line))
      }
    AssertInvalid(line:, module: InvalidText(_), reason: _) ->
      done(ctx, Skip(line, reason: "invalid quoted module not supported"))
    AssertInvalid(line:, module: InvalidParsed(module), reason:) -> {
      // TODO: ideally don't ignore the expected reason
      case w.resolve_indices(module) |> result.try(try_compile) {
        Ok(_) -> done(ctx, Fail(line, "invalid: " <> reason, "valid"))
        Error(_) -> done(ctx, Pass(line))
      }
    }
    Module(line:, id:, module: ModuleText(module)) -> {
      try_compile(module)
      |> handle_compilation_result(ctx, line, id)
    }
    Module(line:, id:, module: ModuleBinary(bytes)) -> {
      // TODO: make try_compile take ModuleContent?
      run.load_wasm(bytes)
      |> result.map_error(string.inspect)
      |> handle_compilation_result(ctx, line, id)
    }
    ModuleDefinition(line:, id:, module: ModuleText(module)) -> {
      case try_compile(module) {
        Ok(module) ->
          add_module(ctx, id, module)
          |> done(Pass(line))
        Error(msg) ->
          TestContext(
            ..done(ctx, Fail(line, "module", msg)),
            module: None,
            instance: None,
          )
      }
    }
    ModuleDefinition(line:, id:, module: ModuleBinary(module)) -> {
      todo
    }
    ModuleInstance(line:, instance_id:, module_id:) -> {
      use module <- module_by_id(ctx, line, module_id)
      instantiate(ctx, line, module, Some(instance_id))
    }
    Register(line:, name:, id:) -> {
      use instance <- instance_by_id(line, id, ctx)
      case register_instance(ctx, name, instance) {
        Ok(ctx) -> done(ctx, Pass(line))
        Error(error) -> done(ctx, Boom(line, error))
      }
    }
    AssertReturn(line:, invoke:, expect:) -> {
      use instance <- instance_by_id(line, invoke.module_id, ctx)
      case call_function(instance, invoke) {
        Ok(actual) -> verify_expectations(ctx, line, expect, actual)
        Error(e) -> done(ctx, Boom(line, describe_call_error(e)))
      }
    }
    AssertGet(line:, module_id:, global_name:, expect:) -> {
      use instance <- instance_by_id(line, module_id, ctx)
      case run.get_global(instance, global_name) {
        Ok(values) -> verify_expectations(ctx, line, [expect], values)
        Error(e) -> done(ctx, Boom(line, run.describe_error(e)))
      }
    }
    AssertException(line:, invoke:) -> {
      assert_exception(ctx, line, invoke)
    }
    AssertTrap(line:, invoke:, reason: _) -> {
      assert_trap(ctx, line, invoke)
    }
    AssertTrapOnInit(line:, module:, reason:) -> {
      case try_compile(module) {
        Ok(module) ->
          case run.instantiate(module, ctx.imports) {
            Ok(inst) -> {
              run.destroy(inst)
              run.unload(module)
              done(ctx, Fail(line, "trap on init", "instantiated"))
            }
            Error(run.Trap(..)) -> done(ctx, Pass(line))
            Error(e) ->
              done(ctx, Fail(line, "trap on init", run.describe_error(e)))
          }
        Error(e) -> done(ctx, Boom(line, e))
      }
    }
    AssertExhaustion(line:, invoke:, reason:) -> {
      assert_exhaustion(ctx, line, invoke)
    }
    AssertUnlinkable(line:, module:, reason:) -> {
      case try_compile(module) {
        Ok(module) ->
          case run.instantiate(module, ctx.imports) {
            Ok(inst) -> {
              run.destroy(inst)
              run.unload(module)
              done(ctx, Fail(line, "unlinkable", "instantiated"))
            }
            Error(run.Link(..)) -> done(ctx, Pass(line))
            Error(e) ->
              done(ctx, Fail(line, "unlinkable", run.describe_error(e)))
          }
        Error(e) -> done(ctx, Boom(line, e))
      }
    }
  }
  |> fn(ctx) {
    let _ = list.first(ctx.results) |> result.map(print_result)
    ctx
  }
}

fn module_by_id(
  ctx: TestContext,
  line: Int,
  module_id: String,
  callback: fn(run.Module) -> TestContext,
) -> TestContext {
  case dict.get(ctx.modules_by_id, module_id) {
    Ok(instance) -> callback(instance)
    Error(_) -> {
      done(ctx, Boom(line:, error: "No module for ID: " <> module_id))
    }
  }
}

fn verify_expectations(ctx, line, expect, actual) {
  let res =
    list.zip(actual, expect)
    |> list.try_fold(Nil, fn(_, p) {
      let #(actual, expect) = p
      let error = fn() {
        Error(#(string.inspect(expect), string.inspect(actual)))
      }
      case expect, actual {
        Literal(LiteralF32(expect)), run.Float(actual) -> {
          case
            wasm.f32_to_bit_array(wat_to_wasm.convert_float(expect))
            == wasm.f32_to_bit_array(wat_to_wasm.convert_float(actual))
          {
            True -> Ok(Nil)
            False -> error()
          }
        }
        Literal(LiteralF64(expect)), run.Float(actual) -> {
          case
            wasm.f64_to_bit_array(wat_to_wasm.convert_float(expect))
            == wasm.f64_to_bit_array(wat_to_wasm.convert_float(actual))
          {
            True -> Ok(Nil)
            False -> error()
          }
        }
        Literal(expect), _ -> {
          let assert Ok(expect) = literal_to_wasm_value(expect)
          case actual == expect {
            True -> Ok(Nil)
            False -> Error(#(string.inspect(expect), string.inspect(actual)))
          }
        }
        TypeExpectation(_), run.Null -> Ok(Nil)
        TypeExpectation(RefFunc), run.FuncRef(_, _) -> Ok(Nil)
        TypeExpectation(RefFunc), _ -> error()
        TypeExpectation(RefArray), run.Heap(run.Agg(_)) -> Ok(Nil)
        TypeExpectation(RefArray), run.Extern(run.Agg(_)) -> Ok(Nil)
        TypeExpectation(RefArray), _ -> error()
        TypeExpectation(RefStruct), run.Heap(run.Agg(_)) -> Ok(Nil)
        TypeExpectation(RefStruct), run.Extern(run.Agg(_)) -> Ok(Nil)
        TypeExpectation(RefStruct), _ -> error()
        TypeExpectation(RefI31), run.Heap(run.I31(_)) -> Ok(Nil)
        TypeExpectation(RefI31), _ -> error()
        TypeExpectation(RefEq), run.Heap(run.Agg(_)) -> Ok(Nil)
        TypeExpectation(RefEq), run.Heap(run.I31(_)) -> Ok(Nil)
        TypeExpectation(RefEq), _ -> error()
        // TODO: RefAny also covers internalized extern values
        TypeExpectation(RefAny), run.Heap(_) -> Ok(Nil)
        TypeExpectation(RefAny), _ -> error()
        TypeExpectation(RefExn), _ -> todo
        TypeExpectation(RefNone), _ -> todo
        TypeExpectation(RefNoFunc), _ -> todo
        TypeExpectation(RefNoExtern), _ -> todo
        TypeExpectation(RefNoExn), _ -> todo
        TypeExpectation(RefExtern), run.ExternRef(_) -> Ok(Nil)
        TypeExpectation(RefExtern), run.Extern(_) -> Ok(Nil)
        TypeExpectation(RefExtern), _ -> error()
        TypeExpectation(RefHost), run.Extern(run.Host(_)) -> Ok(Nil)
        TypeExpectation(RefHost), _ -> error()
        ExpectF32CanonicalNaN, _ -> expect_nan(actual, w.f32_canon_n, True)
        ExpectF32ArithmeticNaN, _ -> expect_nan(actual, w.f32_canon_n, False)
        ExpectF64CanonicalNaN, _ -> expect_nan(actual, w.f64_canon_n, True)
        ExpectF64ArithmeticNaN, _ -> expect_nan(actual, w.f64_canon_n, False)
      }
    })
  case res {
    Ok(_) -> done(ctx, Pass(line))
    Error(#(expect, actual)) -> done(ctx, Fail(line, expect, actual))
  }
}

fn expect_nan(
  actual: run.Value,
  canon_n: Int,
  is_canon: Bool,
) -> Result(Nil, #(String, String)) {
  let match = case actual {
    run.Float(w.NaN(sign: _, payload:)) -> {
      case is_canon {
        True ->
          // canonical nan
          payload == canon_n
        False ->
          // arithmetic nan
          payload >= canon_n && payload < 2 * canon_n
      }
    }
    _ -> False
  }
  case match {
    True -> Ok(Nil)
    False ->
      #(
        "NaN(_, "
          <> case is_canon {
          True -> "== "
          False -> ">= "
        }
          <> int.to_string(canon_n)
          <> ")",
        string.inspect(actual),
      )
      |> Error
  }
}

fn describe_call_error(e: CallError) -> String {
  string.inspect(e)
}

fn add_module(
  ctx: TestContext,
  id: Option(String),
  module: run.Module,
) -> TestContext {
  TestContext(
    ..ctx,
    module: Some(module),
    modules: [module, ..ctx.modules],
    modules_by_id: case id {
      Some(id) -> dict.insert(ctx.modules_by_id, id, module)
      None -> ctx.modules_by_id
    },
  )
}

fn add_instance(ctx: TestContext, id: Option(String), instance: run.Instance) {
  TestContext(
    ..ctx,
    instance: Some(instance),
    instances: [instance, ..ctx.instances],
    instances_by_id: case id {
      Some(id) -> dict.insert(ctx.instances_by_id, id, instance)
      None -> ctx.instances_by_id
    },
  )
}

/// Register an instance for linking to other instances
fn register_instance(
  ctx: TestContext,
  name: String,
  instance: run.Instance,
) -> Result(TestContext, String) {
  use imports <- result.map(
    run.exports_as_imports(instance, name)
    |> result.map_error(run.describe_error),
  )
  TestContext(..ctx, imports: dict.merge(ctx.imports, imports))
}

fn handle_compilation_result(
  res: Result(run.Module, String),
  ctx: TestContext,
  line,
  id,
) -> TestContext {
  case res {
    Ok(module) -> {
      let ctx = add_module(ctx, id, module)
      case run.instantiate(module, ctx.imports) {
        Ok(instance) -> {
          add_instance(ctx, id, instance)
          |> done(Pass(line))
        }
        Error(msg) ->
          TestContext(
            ..done(
              ctx,
              Fail(line, "module", "instantiate: " <> run.describe_error(msg)),
            ),
            module: None,
            instance: None,
          )
      }
    }
    Error(msg) ->
      TestContext(
        ..done(ctx, Fail(line, "module", msg)),
        module: None,
        instance: None,
      )
  }
}

fn instantiate(ctx: TestContext, line, module: run.Module, id) -> TestContext {
  case run.instantiate(module, ctx.imports) {
    Ok(instance) -> {
      TestContext(
        ..done(ctx, Pass(line)),
        instance: Some(instance),
        instances: [instance, ..ctx.instances],
        instances_by_id: case id {
          Some(id) -> dict.insert(ctx.instances_by_id, id, instance)
          None -> ctx.instances_by_id
        },
      )
    }
    Error(msg) ->
      TestContext(
        ..done(
          ctx,
          Fail(
            line,
            "instantiated module",
            "instantiate: " <> run.describe_error(msg),
          ),
        ),
        module: None,
        instance: None,
      )
  }
}

fn assert_exception(ctx, line, invoke: Invoke) {
  use instance <- instance_by_id(line, invoke.module_id, ctx)
  case call_function(instance, invoke) {
    Ok(actual) ->
      done(ctx, Fail(line, expect: "exception", actual: string.inspect(actual)))
    Error(WasmError(run.Trap(run.UncaughtException, _))) ->
      done(ctx, Pass(line))
    Error(e) -> done(ctx, Boom(line, describe_call_error(e)))
  }
}

fn assert_trap(ctx, line, invoke: Invoke) {
  use instance <- instance_by_id(line, invoke.module_id, ctx)
  case call_function(instance, invoke) {
    Ok(actual) ->
      done(ctx, Fail(line, expect: "trap", actual: string.inspect(actual)))
    Error(e) ->
      case e {
        WasmError(run.Trap(..)) -> done(ctx, Pass(line))
        _ -> done(ctx, Boom(line, describe_call_error(e)))
      }
  }
}

fn assert_exhaustion(ctx, line, invoke: Invoke) {
  use instance <- instance_by_id(line, invoke.module_id, ctx)
  case call_function(instance, invoke) {
    Ok(actual) ->
      done(
        ctx,
        Fail(line, expect: "exhaustion", actual: string.inspect(actual)),
      )
    Error(e) ->
      case e {
        WasmError(run.Exhaustion(..)) -> done(ctx, Pass(line))
        _ -> done(ctx, Boom(line, describe_call_error(e)))
      }
  }
}

fn instance_by_id(
  line: Int,
  id: Option(String),
  ctx: TestContext,
  callback: fn(run.Instance) -> TestContext,
) -> TestContext {
  let instance = case id {
    Some(id) -> dict.get(ctx.instances_by_id, id)
    None -> option.to_result(ctx.instance, Nil)
  }
  case instance {
    Ok(instance) -> callback(instance)
    Error(_) -> {
      done(
        ctx,
        Boom(line:, error: case id {
          Some(id) -> "No instance for ID: " <> id
          None -> "No current instance"
        }),
      )
    }
  }
}

fn try_parse(src: String) -> Result(NormalizedModule, String) {
  use tokens <- result.try(
    lexer.run_advanced(src, w.Normal, w.lexer())
    |> result.map_error(string.inspect),
  )
  use parsed <- result.try(
    nibble.run(tokens, w.module_parser()) |> result.map_error(string.inspect),
  )
  w.resolve_indices(parsed)
}

type CallError {
  WasmError(run.WasmError)
  OtherError(String)
}

fn call_function(instance: run.Instance, invoke: Invoke) {
  use args <- result.try(
    list.try_map(invoke.args, literal_to_wasm_value)
    |> result.map_error(OtherError),
  )

  run.call(instance, invoke.name, args) |> result.map_error(WasmError)
}

fn literal_to_wasm_value(arg: Literal) -> Result(run.Value, String) {
  case arg {
    LiteralI32(val) ->
      Ok(
        run.Int(case val > wasm.int32_s_max {
          False -> val
          True -> val - wasm.int32_u_max - 1
        }),
      )
    LiteralI64(val) -> {
      // safe on erlang
      let assert Ok(val) = bigi.to_int(val)
      Ok(
        run.Int(case val > wasm.int64_s_max {
          False -> val
          True -> val - wasm.int64_u_max - 1
        }),
      )
    }
    LiteralF32(val) -> Ok(run.Float(val))
    LiteralF64(val) -> Ok(run.Float(val))
    LiteralNullUnspecified -> Ok(run.Null)
    LiteralNull(_) -> Ok(run.Null)
    LiteralRef(RefExtern, i) -> Ok(run.ExternRef(i))
    LiteralRef(RefHost, i) -> Ok(run.Heap(run.Host(i)))
    LiteralRef(_, _) -> Error("Unable to convert: " <> string.inspect(arg))
  }
}

fn done(ctx: TestContext, result: TestResult) -> TestContext {
  let ctx = case result {
    Boom(..) -> {
      TestContext(..ctx, num_boom: ctx.num_boom + 1)
    }
    Fail(..) -> {
      TestContext(..ctx, num_fail: ctx.num_fail + 1)
    }
    Skip(..) -> {
      TestContext(..ctx, num_skip: ctx.num_skip + 1)
    }
    Pass(..) -> {
      TestContext(..ctx, num_pass: ctx.num_pass + 1)
    }
  }
  TestContext(..ctx, results: [result, ..ctx.results])
}

fn print_result(result: TestResult) {
  case result {
    Boom(..) -> {
      io.print("💥")
    }
    Fail(..) -> {
      io.print("👎")
    }
    Skip(..) -> {
      io.print("🙈")
    }
    Pass(..) -> {
      io.print("✅")
    }
  }
}

fn try_compile(module: NormalizedModule) {
  wat_to_wasm.compile_module(module)
  |> result.map_error(string.append("Compile module: ", _))
  |> result.try(fn(module) {
    wasm.emit_module(module, wat_to_wasm.memory_output_stream())
    |> result.map_error(string.inspect)
  })
  |> result.map(bytes_tree.to_bit_array)
  |> result.try(fn(bytes) {
    run.load_wasm(bytes) |> result.map_error(string.inspect)
  })
}
