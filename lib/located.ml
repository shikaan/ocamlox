open Base

type 'a t = { node : 'a; line : int; id : int }

let id = ref 0

let create node line =
  id := !id + 1;
  { node; line; id = !id }
