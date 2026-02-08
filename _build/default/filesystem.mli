type name = Name of string
type path = name list

type file = { name: name; content: string; id: int; date: float }

type directory = { name: name; children: node list; id: int; date: float }
and node = File of file | Dir of directory

type filesystem = { root: directory; current_path: path }

val path_to_string : path -> string
val init : unit -> filesystem
val get_next_id : unit -> int 