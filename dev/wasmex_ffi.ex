defmodule WasmexFFI do
  def new_engine_config() do
    %Wasmex.EngineConfig{}
  end

  def new_store_memory64() do
    config = %Wasmex.EngineConfig{} |> Wasmex.EngineConfig.memory64(true)
    {:ok, engine} = Wasmex.Engine.new(config)
    Wasmex.Store.new(nil, engine)
  end
end
