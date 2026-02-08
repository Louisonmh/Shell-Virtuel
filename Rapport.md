# Rapport 
*Louison MAHE et Gabriel Legal*

- **pwd** -> Appelle la fonction "*path_to_string*", si la fonction renvoie "" on affiche "/" sinon on affiche ce que la fonction retourne

- **mkdir** -> On définit "*action*" qui vérifie si le nom existe, si non, elle crée le nouveau dossier et l'ajoute à la liste. On applique "*action*" à la fonction update_chemin.

- **touch** -> On définit "*action*" qui vérifie si le nom existe, si non, elle crée le nouveau fichier et l'ajoute à la liste. On applique "*action*" à la fonction update_chemin.

- **ls** -> On parcourt le chemin jusqu'à trouver le dossier courant, puis on appelle récursivement "*print_nodes*" qui affiche tous les éléments du dossier.

- **cd** -> Calcule selon ce qu'on veut faire un chemin absolu propre (selon .. ou ./ ou doss/), puis on cherche ce dossier selon le chemin calculé. Si le dossier existe on remplace "*current_path*" par le nouveau chemin (chemin calculé + nom).

- **find** -> Récupère le dossier courant et appelle récursivement la fonction "*parcourir*" depuis ce dossier qui va regarder si c'est le fichier recherché ou alors rappelle la fonction "*parcourir*", si c'est un dossier. À chaque appel de "*parcourir*", on met à jour le chemin.

- **rm** -> On définit "*action*" qui vérifie si le fichier existe, si oui, elle le supprime de la liste des fichiers. On applique "*action*" à la fonction update_chemin.

- **mv** -> On vérifie que l'élément existe bien, si oui on le stocke dans une variable. On supprime l'élément grâce à rm puis on parcourt le chemin pour ajouter l'élément stocké dans la variable dans la liste du bon dossier.

- **cp** -> On vérifie que l'élément existe bien, si oui on le stocke dans une variable. Puis on parcourt le chemin pour ajouter l'élément stocké dans la variable dans la liste du bon dossier.

- **write** -> On définit "*action*" qui vérifie si le fichier existe, si oui, elle crée un nouveau fichier avec le contenu et l'ajoute à la liste de fichiers tout en supprimant l'ancien fichier. On applique "*action*" à la fonction update_chemin.

- **cat** -> On parcourt le chemin jusqu'à trouver le dossier courant, puis si le fichier existe, on affiche le contenu.