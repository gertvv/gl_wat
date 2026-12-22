import bigi
import gl_wasm/wasm as w
import gl_wat as t
import gleam/bytes_tree
import gleam/list
import gleam/option.{type Option, None}
import gleam/pair
import gleam/result
import gleam/string

pub fn memory_output_stream() {
  w.OutputStream(
    stream: bytes_tree.new(),
    write_bytes: fn(bytes_tree, bytes) {
      Ok(bytes_tree.append(to: bytes_tree, suffix: bytes))
    },
    close: fn(s) { Ok(s) },
  )
}

pub fn compile_module(
  mod: t.Module(Int, t.TypeUse(Int)),
) -> Result(w.ModuleBuilder, String) {
  let mb = w.create_module_builder(mod.id)
  // register types
  use mb <- result.try(
    list.map(mod.types, map_rec_type)
    |> list.try_fold(mb, fn(mb, group) {
      w.add_sub_type_group(mb, group) |> result.map(pair.first)
    }),
  )
  // register imports
  use mb <- result.try(
    list.try_fold(mod.imports, mb, fn(mb, import_) {
      let source = w.ImportSource(import_.module_name, import_.import_name)
      case import_ {
        t.ImportTag(type_use: t.TypeUse(type_:, ..), ..) ->
          w.import_tag(mb, type_, source)
        t.ImportGlobal(mutability:, value_type:, ..) ->
          w.import_global(
            mb,
            None,
            map_mutability(mutability),
            map_value_type(value_type),
            source,
          )
        t.ImportMemory(address_type:, limits:, ..) ->
          w.import_memory(
            mb,
            map_address_type(address_type),
            map_limits(limits),
            source,
          )
        t.ImportTable(address_type:, limits:, ref_type:, ..) ->
          w.import_table(
            mb,
            map_address_type(address_type),
            map_limits(limits),
            map_ref_type(ref_type),
            source,
          )
        t.ImportFunction(type_use: t.TypeUse(type_:, ..), ..) ->
          w.import_function(mb, type_, None, source)
      }
    }),
  )
  // add tags
  use mb <- result.try(
    list.try_fold(mod.tags, mb, fn(mb, tag) {
      w.add_tag(mb, tag.type_use.type_)
    }),
  )
  // add globals
  use #(mb, global_builders) <- result.try(
    list.try_fold(mod.globals, #(mb, []), fn(acc, global) {
      let #(mb, builders) = acc
      use #(mb, gb) <- result.map(w.create_global_builder(
        mb,
        None,
        map_mutability(global.mutability),
        map_value_type(global.value_type),
      ))
      #(mb, [gb, ..builders])
    }),
  )
  let global_builders = list.zip(mod.globals, list.reverse(global_builders))
  // add memories
  use mb <- result.try(
    list.try_fold(mod.memories, mb, fn(mb, memory) {
      w.add_memory(
        mb,
        map_address_type(memory.address_type),
        map_limits(memory.limits),
      )
    }),
  )
  // declare functions
  let sigs = list.map(mod.functions, map_function_signature)
  use #(mb, function_builders) <- result.try(w.create_function_builders(
    mb,
    sigs,
  ))
  let function_builders = list.zip(mod.functions, function_builders)
  // add tables
  use mb <- result.try(list.try_fold(mod.tables, mb, add_table))
  // add datas
  use mb <- result.try(list.try_fold(mod.datas, mb, add_data))
  // add elements
  use mb <- result.try(list.try_fold(mod.elements, mb, add_element))
  // add start
  use mb <- result.try(case mod.start {
    option.Some(t.Start(fidx)) -> w.set_start_function(mb, fidx)
    None -> Ok(mb)
  })
  // add exports
  use mb <- result.try(
    list.map(mod.exports, map_export)
    |> list.try_fold(mb, fn(mb, export) { w.add_export(mb, export) }),
  )
  // compile global initializers
  use mb <- result.try(
    list.try_fold(global_builders, mb, fn(mb, global) {
      let #(global, gb) = global
      use gb <- result.try(w.update_code_builder(gb, mb))
      use gb <- result.try(
        list.map(global.expr, map_instruction) |> list.try_fold(gb, add_instr),
      )
      use gb <- result.try(w.add_instruction(gb, w.End))
      w.finalize_global(mb, gb)
    }),
  )
  // compile functions
  use mb <- result.try(
    list.try_fold(function_builders, mb, fn(mb, builder) {
      compile_function(mb, builder)
      |> result.map_error(fn(msg) { msg <> " " <> string.inspect(builder.0) })
    }),
  )
  Ok(mb)
}

fn map_address_type(address_type: t.AddressType) -> w.AddressType {
  case address_type {
    t.Address32 -> w.Address32
    t.Address64 -> w.Address64
  }
}

fn add_data(
  mb: w.ModuleBuilder,
  data: t.Data(Int, t.TypeUse(Int)),
) -> Result(w.ModuleBuilder, String) {
  case data {
    t.PassiveData(id: _, data:) -> w.add_passive_data(mb, data)
    t.ActiveData(id: _, data:, memory_index:, offset:) -> {
      use db <- result.try(w.create_active_data_builder(mb, data, memory_index))
      use db <- result.try(
        list.map(offset, map_instruction) |> list.try_fold(db, add_instr),
      )
      use db <- result.try(add_instr(db, w.End))
      w.finalize_active_data(mb, db)
    }
  }
}

fn add_table(
  mb: w.ModuleBuilder,
  table: t.Table(Int, t.TypeUse(Int)),
) -> Result(w.ModuleBuilder, String) {
  case table.ref_type, table.expr {
    t.Nullable(ht), [] ->
      w.add_table_default(
        mb,
        map_address_type(table.address_type),
        map_limits(table.limits),
        map_heap_type(ht),
      )
    t.NonNull(_), [] -> Error("Non-null reference type without initializer")
    rt, expr -> {
      use tb <- result.try(w.create_table_builder(
        mb,
        map_address_type(table.address_type),
        map_limits(table.limits),
        map_ref_type(rt),
      ))
      use tb <- result.try(
        list.map(expr, map_instruction) |> list.try_fold(tb, add_instr),
      )
      use tb <- result.try(add_instr(tb, w.End))
      w.finalize_table(mb, tb)
    }
  }
}

fn add_element(
  mb: w.ModuleBuilder,
  elem: t.Element(Int, t.TypeUse(Int)),
) -> Result(w.ModuleBuilder, String) {
  let ref_type = map_ref_type(elem.ref_type)

  {
    use eb <- result.try(case elem {
      t.PassiveElement(..) ->
        w.create_passive_element_builder(mb, ref_type) |> Ok
      t.ActiveElement(table_index:, offset:, ..) -> {
        use ob <- result.try(
          w.create_active_element_offset_builder_for_element_builder(
            mb,
            ref_type,
            table_index,
          ),
        )
        use ob <- result.try(
          list.map(offset, map_instruction) |> list.try_fold(ob, add_instr),
        )
        use ob <- result.try(add_instr(ob, w.End))
        w.finalize_active_element_offset_for_element_builder(ob)
      }
      t.DeclarativeElement(..) ->
        w.create_declarative_element_builder(mb, ref_type) |> Ok
    })

    use eb <- result.try(
      list.try_fold(elem.elems, eb, fn(eb, elem) {
        use ib <- result.try(w.create_element_initializer_builder(eb))
        use ib <- result.try(
          list.map(elem, map_instruction) |> list.try_fold(ib, add_instr),
        )
        use ib <- result.try(add_instr(ib, w.End))
        w.finalize_element_initializer(eb, ib)
      }),
    )

    w.finalize_element(mb, eb)
  }
  |> result.map_error(fn(err) { err <> " " <> string.inspect(elem) })
}

fn add_instr(
  cb: w.CodeBuilder,
  instr: w.Instruction,
) -> Result(w.CodeBuilder, String) {
  w.add_instruction(cb, instr)
  |> result.map_error(fn(error) {
    w.instruction_to_string(instr) <> " -> " <> error
  })
}

fn map_limits(limits: t.Limits) -> w.Limits {
  w.Limits(limits.min, limits.max)
}

fn map_export(export: t.Export(Int)) -> w.Export {
  case export {
    t.ExportTag(name:, tag_index:) -> w.ExportTag(name:, tag_index:)
    t.ExportGlobal(name:, global_index:) -> w.ExportGlobal(name:, global_index:)
    t.ExportMemory(name:, memory_index:) -> w.ExportMemory(name:, memory_index:)
    t.ExportTable(name:, table_index:) -> w.ExportTable(name:, table_index:)
    t.ExportFunction(name:, function_index:) ->
      w.ExportFunction(name:, function_index:)
  }
}

fn compile_function(
  mb: w.ModuleBuilder,
  func: #(t.Function(Int, t.TypeUse(Int)), w.CodeBuilder),
) -> Result(w.ModuleBuilder, String) {
  let #(func, fb) = func
  use fb <- result.try(w.update_code_builder(fb, mb))
  use fb <- result.try(
    list.try_fold(func.locals, fb, fn(fb, local) {
      w.add_local(fb, map_param(local), local.id) |> result.map(pair.first)
    }),
  )
  use fb <- result.try(
    list.try_fold(func.expr, fb, fn(fb, instr) {
      add_instr(fb, map_instruction(instr))
    }),
  )
  use fb <- result.try(add_instr(fb, w.End))
  w.finalize_function(mb, fb)
}

fn map_instruction(instr: t.Instruction(Int, t.TypeUse(Int))) -> w.Instruction {
  case instr {
    t.Unreachable -> w.Unreachable
    t.Nop -> w.Nop
    t.Block(label: _, block_type: bt) -> w.Block(map_block_type(bt))
    t.Loop(label: _, block_type: bt) -> w.Loop(map_block_type(bt))
    t.If(label: _, block_type: bt) -> w.If(map_block_type(bt))
    t.Else(label: _) -> w.Else
    t.End(label: _) -> w.End
    t.TryTable(label: _, block_type: bt, catch:) ->
      w.TryTable(
        block_type: map_block_type(bt),
        catch: list.map(catch, map_catch),
      )
    t.Branch(label_index:) -> w.Branch(label_index:)
    t.BranchIf(label_index:) -> w.BranchIf(label_index:)
    t.BranchTable(label_indices:, default_label_index:) ->
      w.BranchTable(label_indices:, default_label_index:)
    t.Return -> w.Return
    t.Call(function_index:) -> w.Call(function_index:)
    t.CallIndirect(table_index:, type_use:) ->
      w.CallIndirect(table_index:, type_index: type_use.type_)
    t.ReturnCall(function_index:) -> w.ReturnCall(function_index:)
    t.ReturnCallIndirect(table_index:, type_use:) ->
      w.ReturnCallIndirect(table_index:, type_index: type_use.type_)
    t.CallRef(type_index:) -> w.CallRef(type_index:)
    t.ReturnCallRef(type_index:) -> w.ReturnCallRef(type_index:)
    t.Throw(tag_index:) -> w.Throw(tag_index:)
    t.ThrowRef -> w.ThrowRef
    t.BranchOnNull(label_index:) -> w.BranchOnNull(label_index:)
    t.BranchOnNonNull(label_index:) -> w.BranchOnNonNull(label_index:)
    t.BranchOnCast(label_index:, from_ref_type:, to_ref_type:) ->
      w.BranchOnCast(
        label_index:,
        from_ref_type: map_ref_type(from_ref_type),
        to_ref_type: map_ref_type(to_ref_type),
      )
    t.BranchOnCastFail(label_index:, from_ref_type:, to_ref_type:) ->
      w.BranchOnCastFail(
        label_index:,
        from_ref_type: map_ref_type(from_ref_type),
        to_ref_type: map_ref_type(to_ref_type),
      )
    t.RefNull(heap_type: ht) -> w.RefNull(map_heap_type(ht))
    t.RefFunc(function_index:) -> w.RefFunc(function_index:)
    t.RefIsNull -> w.RefIsNull
    t.RefAsNonNull -> w.RefAsNonNull
    t.RefEq -> w.RefEq
    t.RefTest(ref_type: rt) -> w.RefTest(map_ref_type(rt))
    t.RefCast(ref_type: rt) -> w.RefCast(map_ref_type(rt))
    t.RefI31 -> w.RefI31
    t.I31GetS -> w.I31GetS
    t.I31GetU -> w.I31GetU
    t.StructNew(type_index:) -> w.StructNew(type_index:)
    t.StructNewDefault(type_index:) -> w.StructNewDefault(type_index:)
    t.StructGet(type_index:, field_index:) ->
      w.StructGet(type_index:, field_index:)
    t.StructGetS(type_index:, field_index:) ->
      w.StructGetS(type_index:, field_index:)
    t.StructGetU(type_index:, field_index:) ->
      w.StructGetU(type_index:, field_index:)
    t.StructSet(type_index:, field_index:) ->
      w.StructSet(type_index:, field_index:)
    t.ArrayNew(type_index:) -> w.ArrayNew(type_index:)
    t.ArrayNewDefault(type_index:) -> w.ArrayNewDefault(type_index:)
    t.ArrayNewFixed(type_index:, size:) -> w.ArrayNewFixed(type_index:, size:)
    t.ArrayNewData(type_index:, data_index:) ->
      w.ArrayNewData(type_index:, data_index:)
    t.ArrayNewElem(type_index:, element_index:) ->
      w.ArrayNewElem(type_index:, element_index:)
    t.ArrayGet(type_index:) -> w.ArrayGet(type_index:)
    t.ArrayGetS(type_index:) -> w.ArrayGetS(type_index:)
    t.ArrayGetU(type_index:) -> w.ArrayGetU(type_index:)
    t.ArraySet(type_index:) -> w.ArraySet(type_index:)
    t.ArrayLen -> w.ArrayLen
    t.ArrayFill(type_index:) -> w.ArrayFill(type_index:)
    t.ArrayCopy(type_index:, source_type_index:) ->
      w.ArrayCopy(type_index:, source_type_index:)
    t.ArrayInitData(type_index:, data_index:) ->
      w.ArrayInitData(type_index:, data_index:)
    t.ArrayInitElem(type_index:, element_index:) ->
      w.ArrayInitElem(type_index:, element_index:)
    t.AnyConvertExtern -> w.AnyConvertExtern
    t.ExternConvertAny -> w.ExternConvertAny
    t.Drop -> w.Drop
    t.Select(value_types) -> w.Select(list.map(value_types, map_value_type))
    t.LocalGet(local_index:) -> w.LocalGet(local_index)
    t.LocalSet(local_index:) -> w.LocalSet(local_index:)
    t.LocalTee(local_index:) -> w.LocalTee(local_index:)
    t.GlobalGet(global_index:) -> w.GlobalGet(global_index:)
    t.GlobalSet(global_index:) -> w.GlobalSet(global_index:)
    t.TableGet(table_index:) -> w.TableGet(table_index:)
    t.TableSet(table_index:) -> w.TableSet(table_index:)
    t.TableSize(table_index:) -> w.TableSize(table_index:)
    t.TableGrow(table_index:) -> w.TableGrow(table_index:)
    t.TableFill(table_index:) -> w.TableFill(table_index:)
    t.TableCopy(table_index:, source_table_index:) ->
      w.TableCopy(table_index:, source_table_index:)
    t.TableInit(table_index:, element_index:) ->
      w.TableInit(table_index:, element_index:)
    t.ElemDrop(element_index:) -> w.ElemDrop(element_index:)
    t.I32Load(memory_index:, offset:, align:) ->
      w.I32Load(memory_index:, offset:, align:)
    t.I64Load(memory_index:, offset:, align:) ->
      w.I64Load(memory_index:, offset:, align:)
    t.F32Load(memory_index:, offset:, align:) ->
      w.F32Load(memory_index:, offset:, align:)
    t.F64Load(memory_index:, offset:, align:) ->
      w.F64Load(memory_index:, offset:, align:)
    t.I32Load8S(memory_index:, offset:, align:) ->
      w.I32Load8S(memory_index:, offset:, align:)
    t.I32Load8U(memory_index:, offset:, align:) ->
      w.I32Load8U(memory_index:, offset:, align:)
    t.I32Load16S(memory_index:, offset:, align:) ->
      w.I32Load16S(memory_index:, offset:, align:)
    t.I32Load16U(memory_index:, offset:, align:) ->
      w.I32Load16U(memory_index:, offset:, align:)
    t.I64Load8S(memory_index:, offset:, align:) ->
      w.I64Load8S(memory_index:, offset:, align:)
    t.I64Load8U(memory_index:, offset:, align:) ->
      w.I64Load8U(memory_index:, offset:, align:)
    t.I64Load16S(memory_index:, offset:, align:) ->
      w.I64Load16S(memory_index:, offset:, align:)
    t.I64Load16U(memory_index:, offset:, align:) ->
      w.I64Load16U(memory_index:, offset:, align:)
    t.I64Load32S(memory_index:, offset:, align:) ->
      w.I64Load32S(memory_index:, offset:, align:)
    t.I64Load32U(memory_index:, offset:, align:) ->
      w.I64Load32U(memory_index:, offset:, align:)
    t.I32Store(memory_index:, offset:, align:) ->
      w.I32Store(memory_index:, offset:, align:)
    t.I64Store(memory_index:, offset:, align:) ->
      w.I64Store(memory_index:, offset:, align:)
    t.F32Store(memory_index:, offset:, align:) ->
      w.F32Store(memory_index:, offset:, align:)
    t.F64Store(memory_index:, offset:, align:) ->
      w.F64Store(memory_index:, offset:, align:)
    t.I32Store8(memory_index:, offset:, align:) ->
      w.I32Store8(memory_index:, offset:, align:)
    t.I32Store16(memory_index:, offset:, align:) ->
      w.I32Store16(memory_index:, offset:, align:)
    t.I64Store8(memory_index:, offset:, align:) ->
      w.I64Store8(memory_index:, offset:, align:)
    t.I64Store16(memory_index:, offset:, align:) ->
      w.I64Store16(memory_index:, offset:, align:)
    t.I64Store32(memory_index:, offset:, align:) ->
      w.I64Store32(memory_index:, offset:, align:)
    t.MemorySize(memory_index:) -> w.MemorySize(memory_index:)
    t.MemoryGrow(memory_index:) -> w.MemoryGrow(memory_index:)
    t.MemoryFill(memory_index:) -> w.MemoryFill(memory_index:)
    t.MemoryCopy(memory_index:, source_memory_index:) ->
      w.MemoryCopy(memory_index:, source_memory_index:)
    t.MemoryInit(memory_index:, data_index:) ->
      w.MemoryInit(memory_index:, data_index:)
    t.DataDrop(data_index:) -> w.DataDrop(data_index:)
    t.I32Const(value:) -> {
      // TODO: check bounds in parser
      let assert Ok(value) = case value < 0 {
        True -> w.int32_signed(value)
        False -> w.int32_unsigned(value)
      }
      w.I32Const(value:)
    }
    t.I64Const(value:) -> {
      // TODO: fix!
      let assert Ok(value) = bigi.to_int(value)
      let assert Ok(value) = case value < 0 {
        True -> w.int64_signed(value)
        False -> w.int64_unsigned(value)
      }
      w.I64Const(value:)
    }
    t.F32Const(value:) -> w.F32Const(convert_float(value))
    t.F64Const(value:) -> w.F64Const(convert_float(value))
    t.I32EqZ -> w.I32EqZ
    t.I32Eq -> w.I32Eq
    t.I32NE -> w.I32NE
    t.I32LtS -> w.I32LtS
    t.I32LtU -> w.I32LtU
    t.I32GtS -> w.I32GtS
    t.I32GtU -> w.I32GtU
    t.I32LeS -> w.I32LeS
    t.I32LeU -> w.I32LeU
    t.I32GeS -> w.I32GeS
    t.I32GeU -> w.I32GeU
    t.I64EqZ -> w.I64EqZ
    t.I64Eq -> w.I64Eq
    t.I64NE -> w.I64NE
    t.I64LtS -> w.I64LtS
    t.I64LtU -> w.I64LtU
    t.I64GtS -> w.I64GtS
    t.I64GtU -> w.I64GtU
    t.I64LeS -> w.I64LeS
    t.I64LeU -> w.I64LeU
    t.I64GeS -> w.I64GeS
    t.I64GeU -> w.I64GeU
    t.F32Eq -> w.F32Eq
    t.F32NE -> w.F32NE
    t.F32Lt -> w.F32Lt
    t.F32Gt -> w.F32Gt
    t.F32Le -> w.F32Le
    t.F32Ge -> w.F32Ge
    t.F64Eq -> w.F64Eq
    t.F64NE -> w.F64NE
    t.F64Lt -> w.F64Lt
    t.F64Gt -> w.F64Gt
    t.F64Le -> w.F64Le
    t.F64Ge -> w.F64Ge
    t.I32CntLZ -> w.I32CntLZ
    t.I32CntTZ -> w.I32CntTZ
    t.I32PopCnt -> w.I32PopCnt
    t.I32Extend8S -> w.I32Extend8S
    t.I32Extend16S -> w.I32Extend16S
    t.I32Add -> w.I32Add
    t.I32Sub -> w.I32Sub
    t.I32Mul -> w.I32Mul
    t.I32DivS -> w.I32DivS
    t.I32DivU -> w.I32DivU
    t.I32RemS -> w.I32RemS
    t.I32RemU -> w.I32RemU
    t.I32And -> w.I32And
    t.I32Or -> w.I32Or
    t.I32Xor -> w.I32Xor
    t.I32ShL -> w.I32ShL
    t.I32ShRS -> w.I32ShRS
    t.I32ShRU -> w.I32ShRU
    t.I32RotL -> w.I32RotL
    t.I32RotR -> w.I32RotR
    t.I64CntLZ -> w.I64CntLZ
    t.I64CntTZ -> w.I64CntTZ
    t.I64PopCnt -> w.I64PopCnt
    t.I64Extend8S -> w.I64Extend8S
    t.I64Extend16S -> w.I64Extend16S
    t.I64Extend32S -> w.I64Extend32S
    t.I64Add -> w.I64Add
    t.I64Sub -> w.I64Sub
    t.I64Mul -> w.I64Mul
    t.I64DivS -> w.I64DivS
    t.I64DivU -> w.I64DivU
    t.I64RemS -> w.I64RemS
    t.I64RemU -> w.I64RemU
    t.I64And -> w.I64And
    t.I64Or -> w.I64Or
    t.I64Xor -> w.I64Xor
    t.I64ShL -> w.I64ShL
    t.I64ShRS -> w.I64ShRS
    t.I64ShRU -> w.I64ShRU
    t.I64RotL -> w.I64RotL
    t.I64RotR -> w.I64RotR
    t.F32Abs -> w.F32Abs
    t.F32Neg -> w.F32Neg
    t.F32Ceil -> w.F32Ceil
    t.F32Floor -> w.F32Floor
    t.F32Trunc -> w.F32Trunc
    t.F32Nearest -> w.F32Nearest
    t.F32Sqrt -> w.F32Sqrt
    t.F32Add -> w.F32Add
    t.F32Sub -> w.F32Sub
    t.F32Mul -> w.F32Mul
    t.F32Div -> w.F32Div
    t.F32Min -> w.F32Min
    t.F32Max -> w.F32Max
    t.F32CopySign -> w.F32CopySign
    t.F64Abs -> w.F64Abs
    t.F64Neg -> w.F64Neg
    t.F64Ceil -> w.F64Ceil
    t.F64Floor -> w.F64Floor
    t.F64Trunc -> w.F64Trunc
    t.F64Nearest -> w.F64Nearest
    t.F64Sqrt -> w.F64Sqrt
    t.F64Add -> w.F64Add
    t.F64Sub -> w.F64Sub
    t.F64Mul -> w.F64Mul
    t.F64Div -> w.F64Div
    t.F64Min -> w.F64Min
    t.F64Max -> w.F64Max
    t.F64CopySign -> w.F64CopySign
    t.I32WrapI64 -> w.I32WrapI64
    t.I32TruncF32S -> w.I32TruncF32S
    t.I32TruncF32U -> w.I32TruncF32U
    t.I32TruncF64S -> w.I32TruncF64S
    t.I32TruncF64U -> w.I32TruncF64U
    t.I32TruncSatF32S -> w.I32TruncSatF32S
    t.I32TruncSatF32U -> w.I32TruncSatF32U
    t.I32TruncSatF64S -> w.I32TruncSatF64S
    t.I32TruncSatF64U -> w.I32TruncSatF64U
    t.I64ExtendI32S -> w.I64ExtendI32S
    t.I64ExtendI32U -> w.I64ExtendI32U
    t.I64TruncF32S -> w.I64TruncF32S
    t.I64TruncF32U -> w.I64TruncF32U
    t.I64TruncF64S -> w.I64TruncF64S
    t.I64TruncF64U -> w.I64TruncF64U
    t.I64TruncSatF32S -> w.I64TruncSatF32S
    t.I64TruncSatF32U -> w.I64TruncSatF32U
    t.I64TruncSatF64S -> w.I64TruncSatF64S
    t.I64TruncSatF64U -> w.I64TruncSatF64U
    t.F32DemoteF64 -> w.F32DemoteF64
    t.F32ConvertI32S -> w.F32ConvertI32S
    t.F32ConvertI32U -> w.F32ConvertI32U
    t.F32ConvertI64S -> w.F32ConvertI64S
    t.F32ConvertI64U -> w.F32ConvertI64U
    t.F64PromoteF32 -> w.F64PromoteF32
    t.F64ConvertI32S -> w.F64ConvertI32S
    t.F64ConvertI32U -> w.F64ConvertI32U
    t.F64ConvertI64S -> w.F64ConvertI64S
    t.F64ConvertI64U -> w.F64ConvertI64U
    t.I32ReinterpretF32 -> w.I32ReinterpretF32
    t.I64ReinterpretF64 -> w.I64ReinterpretF64
    t.F32ReinterpretI32 -> w.F32ReinterpretI32
    t.F64ReinterpretI64 -> w.F64ReinterpretI64
  }
}

fn map_catch(catch: t.Catch(Int)) -> w.Catch {
  case catch {
    t.Catch(tag_index:, label_index:) -> w.Catch(tag_index:, label_index:)
    t.CatchRef(tag_index:, label_index:) -> w.CatchRef(tag_index:, label_index:)
    t.CatchAll(label_index:) -> w.CatchAll(label_index:)
    t.CatchAllRef(label_index:) -> w.CatchAllRef(label_index:)
  }
}

pub fn convert_float(value: t.FullFloat) -> w.WasmFloat {
  case value {
    t.Finite(value:) -> w.Finite(value)
    t.Infinite(sign: t.Positive) -> w.Infinity(w.Positive)
    t.Infinite(sign: t.Negative) -> w.Infinity(w.Negative)
    t.NaN(sign: t.Positive, payload:) -> w.NaN(w.Positive, payload)
    t.NaN(sign: t.Negative, payload:) -> w.NaN(w.Negative, payload)
  }
}

fn map_block_type(bt: t.BlockType(Int, t.TypeUse(Int))) -> w.BlockType {
  case bt {
    t.BlockTypeUse(type_use) -> w.BlockTypeUse(type_use.type_)
    t.BlockResult(vt) -> w.BlockValue(map_value_type(vt))
    t.BlockEmpty -> w.BlockEmpty
  }
}

fn map_function_signature(
  f: t.Function(Int, t.TypeUse(Int)),
) -> w.FunctionSignature {
  w.FunctionSignature(
    type_index: f.type_use.type_,
    name: f.id,
    param_names: None,
  )
}

fn map_rec_type(rec_type: t.RecType(Int)) -> List(w.SubType) {
  list.map(rec_type.defs, map_sub_type)
}

fn map_sub_type(def: t.TypeDef(Int)) -> w.SubType {
  case def.sub {
    t.Open -> w.SubOpen(def.super, map_composite_type(def.def, def.id))
    t.Final -> w.SubFinal(def.super, map_composite_type(def.def, def.id))
  }
}

fn map_composite_type(
  def: t.CompType(Int),
  id: Option(String),
) -> w.CompositeType {
  case def {
    t.Struct(fields:) -> w.Struct(id, list.map(fields, map_field))
    t.Array(item_type:) -> w.Array(id, map_field_type(None, item_type))
    t.Func(params:, results:) ->
      w.Func(id, list.map(params, map_param), list.map(results, map_value_type))
  }
}

fn map_field(field: t.Field(Int)) -> w.FieldType {
  map_field_type(field.id, field.field_type)
}

fn map_field_type(
  id: Option(String),
  field_type: t.FieldType(Int),
) -> w.FieldType {
  case field_type {
    t.ValueField(mutability:, value_type:) ->
      w.ValueType(id, map_mutability(mutability), map_value_type(value_type))
    t.PackedField(mutability:, packed_type:) ->
      w.PackedType(id, map_mutability(mutability), map_packed_type(packed_type))
  }
}

fn map_packed_type(packed_type: t.PackedType) -> w.PackedType {
  case packed_type {
    t.I8 -> w.I8
    t.I16 -> w.I16
  }
}

fn map_mutability(mutability: t.Mutability) -> w.Mutability {
  case mutability {
    t.Mutable -> w.Mutable
    t.Immutable -> w.Immutable
  }
}

fn map_param(p: t.Param(Int)) -> w.ValueType {
  map_value_type(p.typ)
}

fn map_value_type(vt: t.ValueType(Int)) -> w.ValueType {
  case vt {
    t.I32 -> w.I32
    t.I64 -> w.I64
    t.F32 -> w.F32
    t.F64 -> w.F64
    t.Ref(rt) -> w.Ref(map_ref_type(rt))
  }
}

fn map_ref_type(rt: t.RefType(Int)) -> w.RefType {
  case rt {
    t.NonNull(ht) -> w.NonNull(map_heap_type(ht))
    t.Nullable(ht) -> w.Nullable(map_heap_type(ht))
  }
}

fn map_heap_type(ht: t.HeapType(Int)) -> w.HeapType {
  case ht {
    t.HeapAny -> w.HeapAny
    t.HeapEq -> w.HeapEq
    t.HeapI31 -> w.HeapI31
    t.HeapStruct -> w.HeapStruct
    t.HeapArray -> w.HeapArray
    t.HeapNone -> w.HeapNone
    t.HeapFunc -> w.HeapFunc
    t.HeapNoFunc -> w.HeapNoFunc
    t.HeapExn -> w.HeapExn
    t.HeapNoExn -> w.HeapNoExn
    t.HeapExtern -> w.HeapExtern
    t.HeapNoExtern -> w.HeapNoExtern
    t.HeapIndex(i) -> w.HeapType(i)
  }
}
