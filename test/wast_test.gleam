import gl_wat
import nibble
import nibble/lexer
import wast

pub fn parse_invalid_module_binary_test() {
  let str =
    "(assert_invalid (module binary \"\\00asm\" \"\\01\\00\\00\\00\") \"reason\")"
  let assert Ok(tokens) = lexer.run_advanced(str, gl_wat.Normal, gl_wat.lexer())
  let tokens = gl_wat.simplify(tokens)
  let assert Ok([
    wast.AssertInvalid(
      1,
      wast.InvalidBinary(<<0, "asm", 1, 0, 0, 0>>),
      "reason",
    ),
  ]) = nibble.run(tokens, wast.wast_parser())
}
