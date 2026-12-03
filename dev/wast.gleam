import gl_wasm/wasm
import gl_wat as w
import gleam/bytes_tree
import gleam/dict
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import nibble
import nibble/lexer
import simplifile
import wasmex
import wat_to_wasm

pub type Invoke {
  Invoke(name: String, args: List(w.ExprReturn))
}

pub type TestCase {
  AssertMalformed(module: String, reason: String)
  AssertInvalid(module: w.ParsedModule, reason: String)
  Module(module: w.ParsedModule)
  AssertReturn(invoke: Invoke, expect: w.ExprReturn)
  AssertTrap(invoke: Invoke, reason: String)
}

pub fn wast_parser() {
  nibble.many(test_case_parser())
}

fn test_case_parser() {
  use tc <- nibble.do(
    nibble.one_of([
      module_parser(),
      assert_return_parser(),
      assert_trap_parser(),
      assert_invalid_parser(),
      assert_malformed_parser(),
    ]),
  )
  nibble.return(tc)
}

fn assert_malformed_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_invalid")))
  use module <- nibble.do(w.module_parser())
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertInvalid(module, reason))
}

fn assert_invalid_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_malformed")))
  use module <- nibble.do(quoted_module_parser())
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertMalformed(module, reason))
}

fn quoted_module_parser() -> nibble.Parser(String, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("module")))
  use _ <- nibble.do(nibble.token(w.Keyword("quote")))
  use module <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(module)
}

fn module_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("module")))
  use mod <- nibble.do(w.module_parser() |> nibble.map(Module))
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(mod)
}

fn assert_trap_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_trap")))
  use invoke <- nibble.do(invoke_parser())
  use reason <- nibble.do(w.string_parser())
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertTrap(invoke:, reason:))
}

fn assert_return_parser() -> nibble.Parser(TestCase, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("assert_return")))
  use invoke <- nibble.do(invoke_parser())
  use expect <- nibble.do(w.folded_instr_parser(w.empty_parse_context()))
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(AssertReturn(invoke:, expect:))
}

fn invoke_parser() -> nibble.Parser(Invoke, w.Token, a) {
  use _ <- nibble.do(nibble.token(w.LKeyword("invoke")))
  use name <- nibble.do(w.string_parser())
  use args <- nibble.do(
    nibble.many(w.folded_instr_parser(w.empty_parse_context())),
  )
  use _ <- nibble.do(nibble.token(w.RParen))
  nibble.return(Invoke(name:, args:))
}

type TestContext {
  TestContext(
    module: Option(BitArray),
    num_pass: Int,
    num_skip: Int,
    num_fail: Int,
    num_boom: Int,
  )
}

pub fn main() {
  let assert Ok(src) = simplifile.read("i32.wast")
  let assert Ok(tokens) = lexer.run(src, w.lexer())
  let tokens = w.simplify(tokens)
  let assert Ok(test_cases) = nibble.run(tokens, wast_parser())
  let res =
    list.fold(test_cases, TestContext(None, 0, 0, 0, 0), fn(ctx, test_case) {
      case test_case {
        AssertMalformed(module:, reason:) -> {
          case try_parse(module) {
            Ok(_) -> fail(ctx)
            Error(_) -> pass(ctx)
          }
        }
        AssertInvalid(module:, reason: _) -> {
          // TODO: ideally don't ignore the expected reason
          case try_compile(module) {
            Ok(_) -> fail(ctx)
            Error(_) -> pass(ctx)
          }
        }
        Module(module:) -> {
          case try_compile(module) {
            Ok(module) -> TestContext(..pass(ctx), module: Some(module))
            Error(_) -> fail(ctx)
          }
        }
        AssertReturn(invoke:, expect:) -> {
          case
            call_function_for_num(ctx.module, invoke),
            expr_to_wasmex_num(expect)
          {
            Ok(actual), Ok(expect) -> {
              case expect == actual {
                True -> pass(ctx)
                False -> fail(ctx)
              }
            }
            Error(_e), _ | _, Error(_e) -> boom(ctx)
          }
        }
        AssertTrap(invoke:, reason: _) -> {
          case call_function(ctx.module, invoke) {
            Ok(_) -> fail(ctx)
            Error(e) ->
              case string.contains(e, "(wasm trap:") {
                True -> pass(ctx)
                False -> boom(ctx)
              }
          }
        }
      }
    })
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
  Nil
}

fn try_parse(src: String) -> Result(w.ParsedModule, String) {
  use tokens <- result.try(
    lexer.run(src, w.lexer()) |> result.map_error(string.inspect),
  )
  let tokens = w.simplify(tokens)
  nibble.run(tokens, w.module_parser()) |> result.map_error(string.inspect)
}

fn call_function_for_num(
  module: Option(BitArray),
  invoke: Invoke,
) -> Result(wasmex.Number, String) {
  use return <- result.try(call_function(module, invoke))
  case return {
    [] -> Error("Not enough return values")
    [num] -> Ok(num)
    [_, ..] -> Error("Too many return values")
  }
}

fn call_function(module: Option(BitArray), invoke: Invoke) {
  use module <- result.try(option.to_result(
    module,
    "invoke without a current module",
  ))

  use instance <- result.try(wasmex.start_link_simple(module, dict.new()))

  use args <- result.try(list.try_map(invoke.args, expr_to_wasmex_num))

  wasmex.call_function(instance, invoke.name, args, 5)
}

fn expr_to_wasmex_num(arg: w.ExprReturn) -> Result(wasmex.Number, String) {
  let w.ExprReturn(instr:, ..) = arg
  case instr {
    [w.I32Const(val)] -> Ok(wasmex.NumInt(val))
    _ -> Error("Unable to convert to number: " <> string.inspect(instr))
  }
}

fn pass(ctx: TestContext) {
  io.print("✅")
  TestContext(..ctx, num_pass: ctx.num_pass + 1)
}

fn fail(ctx: TestContext) {
  io.print("👎")
  TestContext(..ctx, num_fail: ctx.num_fail + 1)
}

fn skip(ctx: TestContext) {
  io.print("-")
  TestContext(..ctx, num_skip: ctx.num_skip + 1)
}

fn boom(ctx: TestContext) {
  io.print("💥")
  TestContext(..ctx, num_boom: ctx.num_boom + 1)
}

fn try_compile(module: w.ParsedModule) {
  let w.ParsedModule(module:, id_context:) = module
  w.resolve_indices(module, id_context)
  |> result.try(wat_to_wasm.compile_module)
  |> result.try(fn(module) {
    wasm.emit_module(module, wat_to_wasm.memory_output_stream())
    |> result.map_error(string.inspect)
  })
  |> result.map(bytes_tree.to_bit_array)
}
