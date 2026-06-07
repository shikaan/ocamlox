let clock =
  Value.Function
    { arity = 0; fn = (fun _ -> Ok (Value.Number (Unix.gettimeofday ()))) }
