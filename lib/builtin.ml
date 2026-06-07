let clock =
  Value.Builtin
    { arity = 0; fn = (fun _ -> Value.Number (Unix.gettimeofday ())) }
