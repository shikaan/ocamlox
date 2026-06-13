let clock =
  Value.Function
    { arity = 0; fn = (fun _ -> Control.Return (Value.Number (Unix.gettimeofday ()))) }
