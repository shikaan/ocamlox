type ('ok, 'err, 'ret) t = Ok of 'ok | Error of 'err | Return of 'ret

let ( >>= ) x f =
  match x with Ok v -> f v | Error e -> Error e | Return v -> Return v

let of_result = function Result.Ok v -> Ok v | Result.Error e -> Error e
let to_result = function
  | Ok v | Return v -> Result.Ok v
  | Error e -> Result.Error e

let handle_return = function Return v -> Ok v | other -> other

let rec traverse f = function
  | [] -> Ok []
  | x :: xs ->
      f x >>= fun v ->
      traverse f xs >>= fun vs -> Ok (v :: vs)

let rec iter_last init f xs =
  let rec loop last = function
    | [] -> Ok last
    | x :: xs' -> f x >>= fun v -> loop v xs'
  in
  loop init xs
