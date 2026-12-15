-module(run_ffi).
-export([call/3, instantiate/2, extern/2]).

instantiate(Module, Imports) ->
  case wasm:instantiate(Module, Imports) of
    {ok, Results} -> {ok, Results};
    {error, Error} -> {error, map_error(Error)}
  end.

call(Instance, Name, Args) ->
  case wasm:call(Instance, Name, Args) of
    {ok, Results} -> {ok, Results};
    {error, Error} -> {error, map_error(Error)}
  end.

extern(Instance, Name) ->
  case wasm:extern(Instance, Name) of
    {ok, Results} -> {ok, Results};
    {error, Error} -> {error, map_error(Error)}
  end.

map_error(Error) ->
  #{class := Class, kind := Kind, msg := Msg} = Error,
  {Class, Kind, Msg}.
