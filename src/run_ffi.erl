-module(run_ffi).
-export([call/3, get_global/2, instantiate/2, extern/2]).

instantiate(Module, Imports) ->
  case wasm:instantiate(Module, Imports) of
    {ok, Results} -> {ok, Results};
    {error, Error} -> {error, map_error(Error)}
  end.

call(Instance, Name, Args) ->
  case wasm:call(Instance, Name, lists:map(fun to_wasm/1, Args)) of
    {ok, Results} -> {ok, lists:map(fun from_wasm/1, Results)};
    {error, Error} -> {error, map_error(Error)}
  end.

get_global(Instance, Name) ->
  case wasm:get_global(Instance, Name) of
    {ok, Results} -> {ok, lists:map(fun from_wasm/1, Results)};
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

to_wasm(Val) ->
  case Val of
    {int, X} -> X;
    {float, {finite, X}} -> X;
    {float, {infinite, positive}} -> infinity;
    {float, {infinite, negative}} -> neg_infinity;
    {float, {na_n, positive, Payload}} -> {nan, 0, Payload};
    {float, {na_n, negative, Payload}} -> {nan, 1, Payload};
    {func_ref, Id, Idx} -> {funcref, Id, Idx};
    {extern_ref, Idx} -> {externref, Idx};
    {heap, {host, Idx}} -> {internal, {externref, Idx}};
    {heap, {agg, Idx}} -> {objref, Idx};
    {heap, {i31, N}} -> {i31, N};
    %% TODO: not great that there's two ways to represent this
    {extern, {host, Idx}} -> {externref, Idx};
    {extern, {agg, Idx}} -> {extern, {objref, Idx}};
    {extern, {i31, N}} -> {extern, {i31, N}};
    null -> null;
    {other, X} -> X
  end.

from_wasm(Val) ->
  case is_integer(Val) of
    true -> {int, Val};
    false -> case is_float(Val) of
      true -> {float, {finite, Val}};
      false -> case Val of
        infinity -> {float, {infinite, positive}};
        neg_infinity -> {float, {infinite, negative}};
        {nan, 0, Payload} -> {float, {na_n, positive, Payload}};
        {nan, 1, Payload} -> {float, {na_n, negative, Payload}};
        {funcref, Id, Idx} -> {func_ref, Id, Idx};
        {externref, Idx} -> {extern_ref, Idx};
        {internal, {externref, Idx}} -> {heap, {host, Idx}};
        {objref, Idx} -> {heap, {agg, Idx}};
        {i31, N} -> {heap, {i31, N}};
        {extern, {objref, Idx}} -> {extern, {agg, Idx}};
        {extern, {i31, N}} -> {extern, {i31, N}};
        null -> null;
        X -> {other, X}
      end
    end
  end.
