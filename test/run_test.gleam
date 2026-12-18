import gl_wat
import gleam/dict
import run

pub fn run_pass_i32_test() {
  let assert Ok(mod) =
    run.load_wat(
      "(func (export \"id\") (param i32) (result i32) (local.get 0))",
    )
  let assert Ok(inst) = run.instantiate(mod, dict.new())
  assert Ok([run.Int(-1)]) == run.call(inst, "id", [run.Int(-1)])
}

pub fn run_pass_f32_test() {
  let assert Ok(mod) =
    run.load_wat(
      "(func (export \"id\") (param f32) (result f32) (local.get 0))",
    )
  let assert Ok(inst) = run.instantiate(mod, dict.new())
  assert Ok([run.Float(gl_wat.Finite(3.4))])
    == run.call(inst, "id", [run.Float(gl_wat.Finite(3.4))])
  assert Ok([run.Float(gl_wat.NaN(gl_wat.Negative, 123))])
    == run.call(inst, "id", [run.Float(gl_wat.NaN(gl_wat.Negative, 123))])
}

pub fn run_gc_test() {
  let assert Ok(mod) =
    run.load_wat(
      "(type $a (array (mut i8))) (func (export \"a\") (result (ref $a)) (i32.const 32) (array.new_default $a))",
    )
  let assert Ok(inst) = run.instantiate(mod, dict.new())
  let assert Ok([run.Heap(run.Agg(_))]) = run.call(inst, "a", [])
}
