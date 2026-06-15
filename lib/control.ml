type ('ok, 'err, 'ret) t = Normal of 'ok | Throw of 'err | Return of 'ret

let ( >>= ) x f =
  match x with Normal v -> f v | Throw e -> Throw e | Return v -> Return v

let of_result = function Ok v -> Normal v | Error e -> Throw e
let to_result = function Normal v | Return v -> Ok v | Throw e -> Error e
let handle_return = function Return v -> Normal v | other -> other

let rec traverse f = function
  | [] -> Normal []
  | x :: xs ->
      f x >>= fun v ->
      traverse f xs >>= fun vs -> Normal (v :: vs)

let rec iter_last init f xs =
  let rec loop last = function
    | [] -> Normal last
    | x :: xs' -> f x >>= fun v -> loop v xs'
  in
  loop init xs
