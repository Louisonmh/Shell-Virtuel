open Repl

let () =
  (* Initialise le filesystem *)
  let fs = Filesystem.init () in
  (* Lance le REPL *)
  loop fs