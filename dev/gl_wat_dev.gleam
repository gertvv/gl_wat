import argv
import gl_wasm/wasm
import gl_wat as w
import gleam/bytes_tree
import gleam/io
import gleam/result
import nibble
import nibble/lexer
import simplifile
import wast
import wat_to_wasm

pub fn main() {
  case argv.load().arguments {
    [] -> compile()
    ["wast"] -> wast.main()
    _ -> io.println("Unknown command passed to gl_wat_dev")
  }
}

fn compile() {
  let src =
    "(func (export \"add\") (param i32 i32) (result i32) "
    <> "(i32.add (local.get 0) (local.get 1)))"
  // produce tokens for the parser
  let assert Ok(tokens) =
    lexer.run_advanced(src, w.Normal, w.lexer()) |> result.map(w.simplify)
  // run the parser itself
  let assert Ok(w.ParsedModule(mod, ctx)) =
    nibble.run(tokens, w.module_parser())
  // resolve any cross-references to their respective indices
  let assert Ok(mod) = w.resolve_indices(mod, ctx)
  // compile to binary
  let assert Ok(mb) = wat_to_wasm.compile_module(mod)
  let assert Ok(bytes) =
    wasm.emit_module(mb, wat_to_wasm.memory_output_stream())
  let assert Ok(_) =
    simplifile.write_bits("test.wasm", bytes_tree.to_bit_array(bytes))
  Nil
}
