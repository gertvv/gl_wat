import gl_wat
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/erlang/atom
import gleam/list
import gleam/result
import gleam/string

pub type Module

pub type Instance

pub type LoadError

pub type TrapKind {
  Unreachable
  IntegerDivideByZero
  IntegerOverflow
  InvalidConversionToInteger
  OutOfBoundsMemoryAccess
  OutOfBoundsTableAccess
  UndefinedElement
  UninitializedElement
  IndirectCallTypeMismatch
  RuntimeStopped
  IntraComponentCopy
  UncaughtException
  // TODO: HostError
}

pub type WasmError {
  Malformed(kind: Dynamic, message: String)
  Invalid(kind: Dynamic, message: String)
  Trap(kind: TrapKind, message: String)
  Exhaustion(kind: Dynamic, message: String)
  Link(kind: Dynamic, message: String)
}

pub type Extern

type Wat {
  Wat
}

pub type Imports =
  Dict(#(String, String), Extern)

@external(erlang, "wasm", "load")
fn load_wat_internal(src: #(Wat, String)) -> Result(Module, LoadError)

pub fn load_wat(src: String) -> Result(Module, LoadError) {
  load_wat_internal(#(Wat, src))
}

@external(erlang, "wasm", "load")
pub fn load_wasm(data: BitArray) -> Result(Module, LoadError)

@external(erlang, "run_ffi", "instantiate")
pub fn instantiate(
  module: Module,
  imports: Imports,
) -> Result(Instance, WasmError)

pub type InstanceId

/// Values on the GC heap.
pub type Ref {
  /// An I31 value.
  I31(Int)
  /// A reference to an aggregate type value.
  Agg(Int)
  /// A reference to an extern converted to any.
  Host(Int)
}

pub type Value {
  Int(Int)
  Float(gl_wat.FullFloat)
  FuncRef(InstanceId, Int)
  /// An extern, a handle to something held by the host, opaque to WASM
  ExternRef(Int)
  /// A reference to something on the GC heap
  Heap(Ref)
  /// A reference to something on the GC heap, converted to extern
  Extern(Ref)
  Null
  Other(Dynamic)
}

@external(erlang, "run_ffi", "call")
pub fn call(
  instance: Instance,
  name: String,
  args: List(Value),
) -> Result(List(Value), WasmError)

@external(erlang, "run_ffi", "get_global")
pub fn get_global(
  instance: Instance,
  name: String,
) -> Result(List(Value), WasmError)

@external(erlang, "wasm", "exports")
pub fn exports(instance: Instance) -> Dict(String, Dynamic)

@external(erlang, "run_ffi", "extern")
pub fn extern(instance: Instance, name: String) -> Result(Extern, WasmError)

@external(erlang, "wasm", "destroy")
pub fn destroy(instance: Instance) -> Nil

@external(erlang, "wasm", "unload")
pub fn unload(module: Module) -> Nil

@external(erlang, "application", "set_env")
fn set_env(application: atom.Atom, key: atom.Atom, value: Dynamic) -> Nil

pub fn set_max_module_loads_per_second(value: Int) -> Nil {
  echo set_env(
    atom.create("wasm"),
    atom.create("max_module_loads_per_second"),
    dynamic.int(value),
  )
  Nil
}

pub fn describe_error(error: WasmError) -> String {
  string.inspect(error)
}

pub fn exports_as_imports(
  instance: Instance,
  name: String,
) -> Result(Imports, WasmError) {
  exports(instance)
  |> dict.keys
  |> list.try_map(fn(export_name) {
    use ext <- result.map(extern(instance, export_name))
    #(#(name, export_name), ext)
  })
  |> result.map(dict.from_list)
}

pub fn main() {
  let assert Ok(mod_a) =
    load_wat(
      "
      (module
        (func (export \"add\") (param i32 i32) (result i32)
          local.get 0 local.get 1 i32.add))
      ",
    )
  let assert Ok(mod_s) =
    load_wat(
      "
      (module
        (func (import \"mod\" \"add\") (param i32 i32) (result i32))
        (func (export \"sub\") (param i32 i32) (result i32)
          local.get 0 local.get 1 i32.const -1 i32.mul (call 0)
        )
      )
    ",
    )
  let assert Ok(ins_a) = instantiate(mod_a, dict.new())
  assert Ok([Int(7)]) == call(ins_a, "add", [Int(3), Int(4)])
  let assert Ok(imports) = exports_as_imports(ins_a, "mod")
  let assert Ok(ins_s) = instantiate(mod_s, imports)
  assert Ok([Int(-1)]) == call(ins_s, "sub", [Int(3), Int(4)])
  echo "OK!"
  Nil
}
