let clock =
  Value.Builtin
    { arity = 0; fn = (fun _ -> Ok (Value.Number (Unix.gettimeofday ()))) }
