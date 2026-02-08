type name = Name of string
type path = name list

(* Ajout des métadonnées id et date *)
type file = { name: name; content: string; id: int; date: float }

type directory = { name: name; children: node list; id: int; date: float }
and node = File of file | Dir of directory

type filesystem = { root: directory; current_path: path }

let path_to_string path =
  let names = List.map (fun (Name s) -> s) path 
in String.concat "/" names

(* Générateur d'ID unique *)
let id_counter = ref 0
let get_next_id () =
  let id = !id_counter 
in incr id_counter; id

(* Initialisation avec ID et Date *)
let init () =
  let root_dir = { name = Name "/"; children = []; id = get_next_id (); date = Unix.time () } 
  in { root = root_dir; current_path = [] }