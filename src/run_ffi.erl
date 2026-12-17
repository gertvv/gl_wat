-module(run_ffi).
-export([call/3, instantiate/2, extern/2]).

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
        X -> {other, X}
      end
    end
  end.
