open Filesystem
open Commands

let split_ws (s : string) : string list =
  let str_l = String.split_on_char ' ' s in
  List.filter (fun t -> t <> "") str_l

let rec loop (fs : Filesystem.filesystem) : unit =
  (* Affichage du prompt simple comme demandé dans le sujet (ex: /docs> ) *)
  Printf.printf "%s> %!" (Filesystem.path_to_string fs.current_path);
  
  match read_line () with
  | exception End_of_file -> print_newline ()
  | line ->
    let tokens = split_ws line in
    begin
        try
            match tokens with
            | "quit" :: _ | "exit" :: _ ->
                print_endline "Exit"

            | [] ->
                loop fs

            (* MKDIR *)
            | [ "mkdir" ; name ] ->
                let fs' = Commands.mkdir fs name in
                loop fs'
            | "mkdir" :: _ ->
                raise (CommandError "Syntaxe : mkdir <chemin>")

            (* LS *)
            | ["ls"] ->
                Commands.ls fs ".";
                loop fs
            (* LS avec chemin *)
            | ["ls"; p] when String.length p > 0 && p.[0] <> '-' ->
                Commands.ls fs p;
                loop fs
            
            (* LS-1*)
            | ["ls-1"] -> 
                Commands.ls_1 fs ".";
                loop fs

            (* LS  avec chemin *)
            | ["ls-1"; p] ->
                Commands.ls_1 fs p;
                loop fs

            | "ls" :: _ ->
                raise (CommandError "Syntaxe : ls [chemin]")

            (* TOUCH *)
            | [ "touch" ; name] ->
                let fs' = Commands.touch fs name in
                loop fs'

            | "touch" :: _ ->
                raise (CommandError "Syntaxe : touch <chemin>")                            

            (* WRITE *)
            | "write" :: name :: content_tokens ->
                if content_tokens = [] then
                    raise (CommandError "Syntaxe : write <chemin> <contenu>")
                else
                    let content = String.concat " " content_tokens in
                    let fs' = Commands.write fs name content in
                    loop fs'   

            (* CAT *)
            | [ "cat" ; name ] ->
                Commands.cat fs name;
                loop fs
            | "cat" :: _ ->
                raise (CommandError "Syntaxe : cat <chemin>")

            (* PWD *)
            | ["pwd"] ->
                Commands.pwd fs;
                loop fs
            | "pwd" :: _ ->
                raise (CommandError "Syntaxe : pwd")

            (* CD *)
            | "cd" :: [] ->
                let fs' = Commands.cd fs "/" in
                loop fs'
            | "cd" :: name :: _ ->
                let fs' = Commands.cd fs name in
                loop fs'

            (* RM *)
            | ["rm" ; name] ->
                let fs' = Commands.rm fs name in
                loop fs'
            | "rm" :: _ ->
                raise (CommandError "Syntaxe : rm <chemin>")

            (* FIND *)
            | ["find"; name] ->
                Commands.find fs name;
                loop fs
            | "find" :: _ ->
                raise (CommandError "Syntaxe : find <nom>")

            (* MV *)
            | ["mv"; name; dest] ->
                let fs' = Commands.mv fs name dest in
                loop fs'
            | "mv" :: _ ->
                raise (CommandError "Syntaxe : mv <source> <destination>")

            (* CP *)
            | ["cp"; name; dest] ->
                let fs' = Commands.cp fs name dest in
                loop fs'
            | "cp" :: _ ->
                raise (CommandError "Syntaxe : cp <source> <destination>")

            (* Commande inconnue *)
            | _ ->
                raise (CommandError "Commande non trouvée")
        with
        | CommandError msg ->
            Printf.printf "Erreur : %s\n" msg;
            loop fs
        | Failure msg ->
            Printf.printf "Erreur système : %s\n" msg;
            loop fs
      end