open Filesystem

(* Exception pour gérer les erreurs de commande proprement *)
exception CommandError of string

(*****************************************************************)
(* UTILITAIRES : DATES & ID                                      *)
(*****************************************************************)

(* Formate un timestamp Unix en chaîne lisible (JJ/MM/AAAA HH:MM:SS) https://ocaml.org/cookbook/get-todays-date/stdlib *)
let formater_date (timestamp : float) : string =
  let tm = Unix.localtime timestamp in
  Printf.sprintf "%02d/%02d/%04d %02d:%02d:%02d" 
    tm.Unix.tm_mday (tm.Unix.tm_mon + 1) (tm.Unix.tm_year + 1900)
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

(* Crée une copie complète d'un noeud avec de nouveaux IDs et une nouvelle date *)
(* Indispensable pour la commande 'cp' afin de respecter l'unicité des IDs *)
let rec dupliquer_noeud (noeud : node) : node =
    let nouvel_id = Filesystem.get_next_id () in
    let nouvelle_date = Unix.time () in
    match noeud with
    | File info_fichier -> 
        File { info_fichier with id = nouvel_id; date = nouvelle_date }
    | Dir info_dossier -> 
        let nouveaux_enfants = List.map dupliquer_noeud info_dossier.children in
        Dir { info_dossier with children = nouveaux_enfants; id = nouvel_id; date = nouvelle_date }

(*****************************************************************)
(* FONCTIONS DE NAVIGATION ET RECHERCHE (Lecture)                *)
(*****************************************************************)

(* Trouve un enfant (Fichier ou Dossier) par son nom dans une liste d'enfants *)
let rec trouver_enfant (nom_cible : string) (liste_enfants : node list) : node option =
    match liste_enfants with
    | [] -> None                                    
    | enfant :: reste ->                                    
        match enfant with
        | File { name = Name n; _ } -> 
            if n = nom_cible then Some enfant else trouver_enfant nom_cible reste
        | Dir { name = Name n; _ } -> 
            if n = nom_cible then Some enfant else trouver_enfant nom_cible reste

(* Navigue dans l'arborescence jusqu'au dossier ciblé par le chemin *)
let rec recuperer_dossier (chemin_cible : path) (dossier_courant : directory) : directory =
    match chemin_cible with
    | [] -> dossier_courant                                                     
    | Name nom :: reste_chemin ->
        match trouver_enfant nom dossier_courant.children with
        | Some (Dir d) -> recuperer_dossier reste_chemin d
        | Some (File _) -> raise (CommandError ("Le chemin est invalide : '" ^ nom ^ "' est un fichier, pas un dossier"))
        | None -> raise (CommandError ("Chemin introuvable : le dossier '" ^ nom ^ "' n'existe pas"))

(*****************************************************************)
(* FONCTIONS DE MODIFICATION (Écriture)                          *)
(*****************************************************************)

(* Remplace un enfant existant par une nouvelle version dans une liste *)
(* Utilisé pour mettre à jour l'arborescence après une modification *)
let rec remplacer_enfant_dans_liste (nom_cible : string) (nouveau_noeud : node) (liste_enfants : node list) : node list =
    match liste_enfants with
    | [] -> []                                         
    | enfant :: reste ->
        match enfant with
        | File { name = Name n; _ } ->
            if n = nom_cible then nouveau_noeud :: reste
            else enfant :: remplacer_enfant_dans_liste nom_cible nouveau_noeud reste
        | Dir { name = Name n; _ } ->
            if n = nom_cible then nouveau_noeud :: reste
            else enfant :: remplacer_enfant_dans_liste nom_cible nouveau_noeud reste

(* Cœur du système : Navigue jusqu'au parent et applique une fonction de modification *)
(* Cette fonction reconstruit l'arbre en remontant (principe d'immutabilité) *)
let rec naviguer_et_modifier (chemin_vers_cible : path) (noeud_courant : node) (fonction_modif : directory -> directory) : node =
  match chemin_vers_cible with
  | [] -> (* On est arrivé à destination : on applique la modification sur le dossier *)
      (match noeud_courant with
       | Dir d -> Dir (fonction_modif d)
       | File _ -> raise (CommandError "Erreur interne : tentative de modification sur un fichier au lieu d'un dossier"))
       
  | Name nom :: reste_chemin -> (* On doit descendre plus bas dans l'arbre *)
      (match noeud_courant with
       | File _ -> raise (CommandError "Impossible de traverser un fichier pour atteindre la destination")
       | Dir d ->
           match trouver_enfant nom d.children with
           | None -> raise (CommandError ("Chemin introuvable : '" ^ nom ^ "' n'existe pas"))
           | Some noeud_enfant ->
               (* Récursion : on récupère la version modifiée de l'enfant *)
               let enfant_modifie = naviguer_et_modifier reste_chemin noeud_enfant fonction_modif in
               (* On remet cet enfant modifié dans la liste des enfants actuels *)
               let nouvelle_liste_enfants = remplacer_enfant_dans_liste nom enfant_modifie d.children in
               Dir { d with children = nouvelle_liste_enfants })

(*****************************************************************)
(* GESTION DES CHEMINS (Parsing et Normalisation)                *)
(*****************************************************************)

(* Découpe une chaîne et détermine si le chemin est absolu (commence par /) *)
let analyser_chemin_brut (chemin_brut : string) : string list * bool =
  match String.split_on_char '/' chemin_brut with
  | [""] -> ([], false) (* Chaîne vide ou juste "." *)
  | "" :: reste -> (List.filter (fun s -> s <> "") reste, true) (* Chemin absolu *)
  | segments -> (List.filter (fun s -> s <> "") segments, false) (* Chemin relatif *)

(* Transforme une chaîne comme "a/../b" en chemin canonique propre [Name "b"] *)
let normaliser_chemin (chemin_texte : string) (chemin_courant : path) : path =
  let (segments, est_absolu) = analyser_chemin_brut chemin_texte in
  
  (* Si absolu, on part de la racine ([]). Sinon, on part du chemin courant inversé (pour faciliter le traitement) *)
  let chemin_depart_inverse = if est_absolu then [] else List.rev chemin_courant in

  let rec traiter_segments acc segments_restants =
    match segments_restants with
    | [] -> acc
    | "." :: reste -> traiter_segments acc reste (* '.' = on ne bouge pas *)
    | ".." :: reste -> 
        (match acc with
         | [] -> traiter_segments [] reste (* Déjà à la racine, on ne peut pas remonter plus *)
         | _ :: precedent -> traiter_segments precedent reste) (* On remonte d'un cran *)
    | nom :: reste -> 
        traiter_segments (Name nom :: acc) reste (* On descend dans 'nom' *)
  in
  
  let chemin_final_inverse = traiter_segments chemin_depart_inverse segments in
  List.rev chemin_final_inverse (* On remet dans l'ordre normal *)

(* Sépare un chemin complet en deux : (Chemin du Parent, Nom de l'élément final) *)
let separer_parent_et_nom (chemin_complet : path) : path * string =
    match List.rev chemin_complet with
    | [] -> raise (CommandError "Opération impossible sur la racine elle-même")
    | Name n :: reste -> (List.rev reste, n)

(* Découpe simplement une chaîne par '/' (utile pour mv/cp) *)
let decouper_chaine_simple (s : string) : string list =
    List.filter (fun x -> x <> "") (String.split_on_char '/' s)

(* Simule le calcul d'un chemin théorique sans vérifier l'existence (pour cp/mv vers une destination) *)
let rec calculer_chemin_theorique (courant : path) (tokens : string list) : path =
    let rec retirer_dernier = function [] | [_] -> [] | h :: t -> h :: retirer_dernier t in
    match tokens with
    | [] -> courant
    | "." :: reste -> calculer_chemin_theorique courant reste
    | ".." :: reste -> calculer_chemin_theorique (retirer_dernier courant) reste
    | nom :: reste -> calculer_chemin_theorique (courant @ [Name nom]) reste

(*****************************************************************)
(* COMMANDES (Implémentation)                                    *)
(*****************************************************************)

(* 4. MKDIR : Créer un dossier *)
let mkdir (fs : filesystem) (chemin_texte : string) : filesystem =
    let chemin_complet = normaliser_chemin chemin_texte fs.current_path in
    if chemin_complet = [] then raise (CommandError "Impossible de créer la racine");
    
    let (chemin_parent, nom_nouveau_dossier) = separer_parent_et_nom chemin_complet in
    
    let action_creation (dossier_parent : directory) : directory =
        match trouver_enfant nom_nouveau_dossier dossier_parent.children with
        | Some _ -> raise (CommandError ("L'élément '" ^ nom_nouveau_dossier ^ "' existe déjà"))
        | None -> 
            let nouveau_dossier = Dir { 
                name = Name nom_nouveau_dossier; 
                children = []; 
                id = Filesystem.get_next_id (); 
                date = Unix.time () 
            } in 
            { dossier_parent with children = nouveau_dossier :: dossier_parent.children }
    in
    
    match naviguer_et_modifier chemin_parent (Dir fs.root) action_creation with
    | Dir nouvelle_racine -> { fs with root = nouvelle_racine }
    | _ -> raise (CommandError "Erreur interne mkdir")

(* 5. LS : Lister le contenu *)
let ls (fs : filesystem) (chemin_texte : string) : unit =
    let chemin_complet = normaliser_chemin chemin_texte fs.current_path in
    let dossier_cible = recuperer_dossier chemin_complet fs.root in
    
    match dossier_cible.children with
    | [] -> ()
    | enfants ->
        let afficher_noeud noeud =
            match noeud with
            | Dir { name = Name n; _ } -> Printf.printf "%s/\n" n
            | File { name = Name n; _ } -> Printf.printf "%s\n" n
        in
        List.iter afficher_noeud enfants

(* 5.1 ls-1 : Lister avec métadonnées (ID, Date) *)
let ls_1 (fs : filesystem) (chemin_texte : string) : unit =
    let chemin_complet = normaliser_chemin chemin_texte fs.current_path in
    let dossier_cible = recuperer_dossier chemin_complet fs.root in
    
    Printf.printf "%-5s %-20s %s\n" "ID" "Date" "Nom";
    Printf.printf "----------------------------------------\n";
    
    let afficher_infos noeud =
        match noeud with
        (* Le motif '; _' permet d'ignorer les autres champs comme children ou content *)
        | Dir { name = Name n; id; date; _ } -> 
            Printf.printf "%-5d %s %s/\n" id (formater_date date) n
        | File { name = Name n; id; date; _ } -> 
            Printf.printf "%-5d %s %s\n" id (formater_date date) n
    in
    List.iter afficher_infos dossier_cible.children

(* 6. TOUCH : Créer un fichier vide *)
let touch (fs : filesystem) (chemin_texte : string) : filesystem =
    let chemin_complet = normaliser_chemin chemin_texte fs.current_path in
    if chemin_complet = [] then raise (CommandError "Impossible de créer la racine");
    
    let (chemin_parent, nom_nouveau_fichier) = separer_parent_et_nom chemin_complet in
    
    let action_creation (dossier_parent : directory) : directory =
        match trouver_enfant nom_nouveau_fichier dossier_parent.children with
        | Some _ -> raise (CommandError ("L'élément '" ^ nom_nouveau_fichier ^ "' existe déjà"))
        | None -> 
            let nouveau_fichier = File { 
                name = Name nom_nouveau_fichier; 
                content = ""; 
                id = Filesystem.get_next_id (); 
                date = Unix.time () 
            } in
            { dossier_parent with children = nouveau_fichier :: dossier_parent.children }
    in
    
    match naviguer_et_modifier chemin_parent (Dir fs.root) action_creation with
    | Dir nouvelle_racine -> { fs with root = nouvelle_racine }
    | _ -> raise (CommandError "Erreur interne touch")

(* 7. WRITE : Écrire dans un fichier (remplace le contenu) *)
let write (fs : filesystem) (chemin_texte : string) (texte : string) : filesystem =
    let chemin_complet = normaliser_chemin chemin_texte fs.current_path in
    if chemin_complet = [] then raise (CommandError "Impossible d'écrire sur la racine");
    
    let (chemin_parent, nom_fichier) = separer_parent_et_nom chemin_complet in
    
    let action_ecriture (dossier_parent : directory) : directory =
        match trouver_enfant nom_fichier dossier_parent.children with
        | None -> raise (CommandError ("Fichier '" ^ nom_fichier ^ "' introuvable"))
        | Some (Dir _) -> raise (CommandError ("Impossible d'écrire : '" ^ nom_fichier ^ "' est un dossier"))
        | Some (File f) ->
            (* On met à jour le contenu mais on garde l'ID et la date de création *)
            let fichier_modifie = File { f with content = texte } in 
            let enfants_mis_a_jour = remplacer_enfant_dans_liste nom_fichier fichier_modifie dossier_parent.children in
            { dossier_parent with children = enfants_mis_a_jour }
    in
    
    match naviguer_et_modifier chemin_parent (Dir fs.root) action_ecriture with
    | Dir nouvelle_racine -> { fs with root = nouvelle_racine }
    | _ -> raise (CommandError "Erreur interne write")

(* 8. CAT : Afficher le contenu d'un fichier *)
let cat (fs : filesystem) (chemin_texte : string) =
    let chemin_complet = normaliser_chemin chemin_texte fs.current_path in
    if chemin_complet = [] then raise (CommandError "Impossible d'afficher la racine");
    
    let (chemin_parent, nom_fichier) = separer_parent_et_nom chemin_complet in
    let dossier_parent = recuperer_dossier chemin_parent fs.root in
    
    match trouver_enfant nom_fichier dossier_parent.children with
    | Some (File f) -> print_endline f.content
    | Some (Dir _) -> raise (CommandError ("'" ^ nom_fichier ^ "' est un dossier, impossible de l'afficher"))
    | None -> raise (CommandError ("Fichier '" ^ nom_fichier ^ "' introuvable"))

(* 9. PWD : Afficher le chemin courant absolu *)
let pwd (fs : filesystem) =
  let chemin_str = Filesystem.path_to_string fs.current_path in
  if chemin_str = "" then print_endline "/"
  else print_endline ("/" ^ chemin_str)

(* 10. RM : Supprimer un fichier ou un dossier *)
let rm (fs : filesystem) (chemin_texte : string) : filesystem =
    let chemin_complet = normaliser_chemin chemin_texte fs.current_path in
    if chemin_complet = [] then raise (CommandError "Impossible de supprimer la racine");
    
    let (chemin_parent, nom_element) = separer_parent_et_nom chemin_complet in
    
    let action_suppression (dossier_parent : directory) : directory =
        match trouver_enfant nom_element dossier_parent.children with
        | None -> raise (CommandError ("Élément '" ^ nom_element ^ "' introuvable"))
        | Some _ ->
            (* On filtre la liste pour ne garder que ce qui n'est PAS l'élément à supprimer *)
            let enfants_restants = List.filter (fun noeud -> 
                match noeud with
                | File { name = Name n; _ } -> n <> nom_element
                | Dir { name = Name n; _ } -> n <> nom_element
            ) dossier_parent.children in
            { dossier_parent with children = enfants_restants }
    in
    
    match naviguer_et_modifier chemin_parent (Dir fs.root) action_suppression with
    | Dir nouvelle_racine -> { fs with root = nouvelle_racine }
    | _ -> raise (CommandError "Erreur interne rm")

(* 11. CD : Changer de répertoire courant *)
let cd (fs : filesystem) (chemin_texte : string) : filesystem =
    let chemin_cible = normaliser_chemin chemin_texte fs.current_path in  
    (* On vérifie juste que le dossier existe avant de changer le path *)
    let _ = recuperer_dossier chemin_cible fs.root in 
    { fs with current_path = chemin_cible }

(* 12. FIND : Rechercher un fichier récursivement dans la sous-arborescence *)
let find (fs : filesystem) (nom_fichier_cherche : string) : unit =
    let dossier_depart = recuperer_dossier fs.current_path fs.root in
    
    let rec parcourir_arborescence (noeud : node) (chemin_absolu_courant : path) =
        match noeud with
        | File { name = Name nom; _ } ->
            if nom = nom_fichier_cherche then
                Printf.printf "/%s\n" (Filesystem.path_to_string chemin_absolu_courant)
        | Dir { name = Name _; children; _ } -> 
            (* On parcourt récursivement tous les enfants *)
            List.iter (fun enfant ->
                let nom_enfant = match enfant with
                    | File { name = Name n; _ } -> Name n
                    | Dir { name = Name n; _ } -> Name n
                in
                parcourir_arborescence enfant (chemin_absolu_courant @ [nom_enfant])
            ) children
    in
    
    (* Lancement de la recherche depuis les enfants du dossier courant *)
    List.iter (fun enfant ->
        let nom_enfant = match enfant with 
            | File {name=Name n; _} -> Name n 
            | Dir {name=Name n; _} -> Name n 
        in
        parcourir_arborescence enfant (fs.current_path @ [nom_enfant])
    ) dossier_depart.children

(* 13. MV : Déplacer un élément (couper-coller) *)
let mv (fs : filesystem) (nom_source : string) (dest_texte : string) : filesystem =
    (* 1. Récupération de l'élément à déplacer dans le dossier courant *)
    let dossier_courant = recuperer_dossier fs.current_path fs.root in
    let noeud_a_deplacer = match trouver_enfant nom_source dossier_courant.children with
        | None -> raise (CommandError ("L'élément '" ^ nom_source ^ "' n'existe pas"))
        | Some n -> n
    in

    (* 2. Suppression de l'élément de sa position d'origine (rm) *)
    let systeme_sans_element = rm fs nom_source in

    (* 3. Calcul du chemin de destination *)
    let segments_dest = decouper_chaine_simple dest_texte in
    let chemin_dest = calculer_chemin_theorique fs.current_path segments_dest in

    (* 4. Action d'insertion dans le dossier de destination *)
    let action_insertion (dossier_dest : directory) : directory =
        match trouver_enfant nom_source dossier_dest.children with
        | Some _ -> raise (CommandError "Un élément porte déjà ce nom à la destination")
        | None -> { dossier_dest with children = noeud_a_deplacer :: dossier_dest.children }
    in
    
    match naviguer_et_modifier chemin_dest (Dir systeme_sans_element.root) action_insertion with
    | Dir nouvelle_racine -> { systeme_sans_element with root = nouvelle_racine }
    | _ -> raise (CommandError "Erreur interne mv")

(* 14. CP : Copier un élément (Deep Copy avec nouveaux IDs) *)
let cp (fs : filesystem) (chemin_source_texte : string) (dest_texte : string) : filesystem =
    (* 1. Récupération de la source (supporte les chemins relatifs) *)
    let chemin_complet_source = normaliser_chemin chemin_source_texte fs.current_path in
    let (chemin_parent_source, nom_source) = separer_parent_et_nom chemin_complet_source in
    let dossier_parent_source = recuperer_dossier chemin_parent_source fs.root in
    
    let noeud_source = match trouver_enfant nom_source dossier_parent_source.children with
        | None -> raise (CommandError ("Source '" ^ nom_source ^ "' introuvable"))
        | Some n -> n
    in

    (* 2. Duplication du nœud avec génération de nouveaux IDs (Important !) *)
    let copie_du_noeud = dupliquer_noeud noeud_source in

    (* 3. Calcul du chemin de destination *)
    let chemin_complet_dest = normaliser_chemin dest_texte fs.current_path in
    let (chemin_parent_dest, nom_dest) = separer_parent_et_nom chemin_complet_dest in

    (* 4. Insertion de la copie *)
    let action_coller (dossier_dest : directory) : directory =
        match trouver_enfant nom_dest dossier_dest.children with
        | Some _ -> raise (CommandError ("La destination '" ^ nom_dest ^ "' existe déjà"))
        | None -> 
            (* On renomme la racine de la copie avec le nom de destination *)
            let noeud_renomme = match copie_du_noeud with
                | File f -> File { f with name = Name nom_dest }
                | Dir d -> Dir { d with name = Name nom_dest }
            in
            { dossier_dest with children = noeud_renomme :: dossier_dest.children }
    in

    match naviguer_et_modifier chemin_parent_dest (Dir fs.root) action_coller with
    | Dir nouvelle_racine -> { fs with root = nouvelle_racine }
    | _ -> raise (CommandError "Erreur interne cp")