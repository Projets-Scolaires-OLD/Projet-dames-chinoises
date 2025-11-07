(*-----------------------------Rendu_du_projet-------------------------*)

type dimension = int;; (*restreint aux entiers strictement positifs*)

type case = int * int * int;; (*restreint au triplet tels (i,j,k) tels que i+j+k=0*)
type vecteur = int * int * int;; (*restreint au triplet tels (i,j,k) tels que i+j+k=0*)

type couleur = Vert | Jaune | Rouge | Noir | Bleu | Marron (*Les couleurs des joueurs*)
             | Libre 
             | Code of string (*une chaine restreinte a 3 caracteres*);;


type case_coloree = case * couleur;;

type configuration = case_coloree list * couleur list * dimension;; (*sans case libre*)
          
type coup = Du of case * case | Sm of case list;;

let indice_valide (x:int) (dim:dimension) : bool =
  x >= -2*dim && x<= 2*dim;;

let est_case ((i,j,k):case):bool=
  (i+j+k=0);;

let rec associe (a:'a) (l:('a*'b) list) (defaut:'b):'b = 
  match l with
  |[] -> defaut
  |(e1,e2)::s -> if a=e1 then e2 else associe a s defaut;;

(*A MODIFIER en Q2*)
let est_dans_losange ((i,j,k):case) (dim:dimension) : bool =
  if ((-dim <= j) && (j <= dim) && (-dim <= k) && (k <= dim)) 
  then true
  else false;;        

(*A MODIFIER en Q3*)
let est_dans_etoile ((i,j,k):case) (dim:dimension) :bool =
  if ((-dim <= i) && (-dim <= j) && (-dim <= k)) then true
  else if ((i <= dim) && (j <= dim) && (k <= dim)) then true
  else false;;

(*AFFICHAGE (fonctionne si les fonctions au dessus sont remplies)*)
(*transfo transforme des coordonnees cartesiennes (x,y) en coordonnees de case (i,j,k)*)
let transfo x y = (y, (x-y)/2,(-x-y)/2);;

let couleur2string (coul:couleur):string =
  match coul with
  | Libre -> " . "
  | Code s -> s  
  | Vert -> " V "
  | Jaune -> " J "
  | Rouge -> " R "
  | Noir -> " N "
  | Bleu -> " B "
  | Marron -> " M ";;

let rec affiche_ligne (n:int) (m:int) (config:configuration) : string =
  let (lcc,_,dim)=config in
  if m = (4 * dim) + 1 then " " (*fin de ligne*)
  else
    let c = transfo m n in
    if not ((n+m) mod 2 = 0) || not (est_dans_etoile c dim) then (*ceci est une inter-case (case inutile d'un damier) ou hors de l'etoile*)
      "   "^ affiche_ligne n (m + 1) config
    else (*ceci est une case ou bien en dehors du plateau*)
      (couleur2string (associe c lcc Libre)) ^ affiche_ligne n (m + 1) config;;


let affiche (config:configuration):unit =
  let (_,_,dim)=config in
  let rec affiche_aux n =
    if n = - 2 * dim - 1 then ()
    else
      begin
        print_endline (affiche_ligne n (-4*dim-1) config);
        print_endline "\n";
        affiche_aux (n - 1)
      end
  in
  affiche_aux (2*dim+1);;

let conf_1=([((0,0,0),Jaune)],[Jaune],2);;
affiche conf_1;;
let conf_reggae=([((0,-1,1),Vert);((0,0,0),Jaune);((0,1,-1),Rouge)],[Vert;Jaune;Rouge],1);;
affiche conf_reggae;;
let conf_vide=([],[],2);;
affiche conf_vide;;


(*A essayer apres avoir fait remplir_init
affiche (remplir_init [Code "Ali";Code "Bob";Code "Jim"] 3);;
*)


(*-+-+-+-+-+-+-+-+-+-+-+-+-+-Projet_INF201-+-+-+-+-+-+-+-+-+-+-*)


(*------------------------------Question_1---------------------*)
(* Q1.

1. i < − dim :
   Les cases qui se trouvent à la partie du camp sud du plateau.

2. i > dim :
   Les cases qui se trouvent à la partie du camp nord du plateau.

3. j < − dim :
   Les cases  qui se trouvent dans la branche en haut à gauche de l'étoile.

4. (i,j,k) = (2dim,−dim,−dim) :
   Cette condition désigne la case le plus au nord de l'étoile.

5. (i,j,k) = (−dim −1,1,dim) :
   Cette condition désigne la case en haut à gauche du camp sud.

6. i ≥ −dim ∧ j ≥ − dim ∧ k ≥ −dim
  Le triangle équilatéral pointant vers le nord. *)


(*------------------------------Question_2---------------------*)
(* Q2: L'expression booléene est: -dim ≤ j ≤ dim ∧ -dim ≤ k ≤ dim *)

let est_dans_losange ((i,j,k):case) (dim:dimension) : bool =
  if ((-dim <= j) && (j <= dim) && (-dim <= k) && (k <= dim)) 
  then true
  else false;;

(*------------------------------Question_3---------------------*)

let est_dans_etoile ((i,j,k):case) (dim:dimension) :bool =
  if ((-dim <= i) && (-dim <= j) && (-dim <= k)) then true
  else if ((i <= dim) && (j <= dim) && (k <= dim)) then true
  else false;;

(*------------------------------Question_4---------------------*)
let rec tourner_case (m:int) ((i,j,k):case) :case =
  if m = 1 then (-k,-i,-j)
  else tourner_case (m-1) (-k,-i,-j);;


let exemple = (-3, -1, 4) (* Exemple de case *)
let resultat = tourner_case 1 exemple (* Rotation d'un sixième de tour *)

(*------------------------------Question_5---------------------*)
let translate ((i,j,k):case) ((v1,v2,v3):vecteur) :case = (i+v1,j+v2,k+v3);;


translate (-4, 1, 3) (1, 0, -1) ;;
(*------------------------------Question_6---------------------*)

let diff_case ((i1,j1,k1):case) ((i2,j2,k2):case) :vecteur = (i1-i2,j1-j2,k1-k2);;
  
diff_case (0,0,0) (0,-2,2) ;;

(*------------------------------Question_7---------------------*)
let  sont_cases_voisines ((i1,j1,k1):case) ((i2,j2,k2):case) :bool =
  let di=abs (i1-i2) and dj=abs (j1-j2) and dk=abs (k1-k2) in
  (di=1 && dj=1 && dk=0) || (di=1 && dj=0 && dk=1) || (di=0 && dj=1 && dk=1);;

sont_cases_voisines  (2, 0, -1)  (0, 0, -1);;

(*------------------------------Question_8---------------------*)

let calcul_pivot ((i1,j1,k1) : case) ((i2,j2,k2) : case) : case option =
  (* Vérifier si les cases sont alignées *)
  let sont_alignees c1 c2  =
    i1 = i2 || j1 = j2 || k1 = k2
  in
  if not (sont_alignees (i1,j1,k1) (i2,j2,k2)) then
    None (* Les cases ne sont pas alignées *)
  else
  if ((i1+i2) mod 2 = 0) && ((j1+j2) mod 2 = 0) && ((k1+k2) mod 2 = 0)
  then
    (* Calculer la case à mi-chemin entre les deux cases alignées *)
    let milieu_case cc1 cc2 : case =
      ((i1 + i2) / 2, (j1 + j2) / 2, (k1 + k2) / 2)
    in
    Some (milieu_case (i1,j1,k1) (i2,j2,k2)) 
  else
    None
;;
calcul_pivot (-6, 3, 3) (-3, 3, 0) ;;

(*------------------------------Question_9---------------------*)
let vec_et_dist  ((i1,j1,k1):case) ((i2,j2,k2):case) :vecteur*int=
  let di=i2-i1 and dj=j2-j1 and dk=k2-k1 in 
  let i=if di>0 then 1 else if di = 0 then 0 else -1
  and j=if dj>0 then 1 else if dj = 0 then 0 else -1
  and k=if dk>0 then 1 else if dk = 0 then 0 else -1 in
  if di=0
  then
    ((i,j,k),abs dj)
  else
    ((i,j,k),abs di);;

vec_et_dist  (0, 2, -2) (0,0,0) ;;


(*###############################################SUITE##########################################*)
(*------------------------------Q10:---------------------*)
let tourner_liste (l :'a list) :'a list=
  match l with
  | [] -> []
  | hd::tl -> tl@[hd];;

let rec der_liste (l :'a list) :'a=
  match l with
  | [] -> failwith "liste vide"
  | [x] -> x
  | _ :: tl -> der_liste tl;;

(*------------------------------Q11:---------------------*)
(* si m = 0,remplir_segment m(i,j,k) = []
   si m > 0: remplir_segment m(i,j,k)=(i,j,k)::remplir_segment (m−1)(i,j+1,k−1). *)   
let rec remplir_segment(m:int) ((i,j,k):case) :case list =
  if m = 0 then []
  else
    (i, j, k) :: remplir_segment (m-1) (i, j+1, k-1);;

(*------------------------------Q12:---------------------*)
(* si m = 0,remplir_segment m (i,j,k) = []
   si m > 0: remplir_triangle_bas m (i,j,k)=remplir_segment m(i,j,k)@remplir_triangle_bas (m−1)(i−1,j+1,k) *)
let rec remplir_triangle_bas (m:int) ((i,j,k):case) :case list=
  if m = 0 then []
  else
    remplir_segment m (i, j, k)@remplir_triangle_bas (m-1) (i-1, j+1, k);;

(*------------------------------Q13:---------------------*)
(* si m = 0,remplir_segment m (i,j,k) = []
   si m > 0: remplir_triangle_haut m (i,j,k)=remplir_segment m (i,j,k)@remplir_triangle_haut (m−1) (i+1,j,k−1) *)
let rec remplir_triangle_haut (m:int) ((i,j,k):case) :case list=
  if m = 0 then []
  else
    remplir_segment m (i, j, k)@remplir_triangle_haut (m-1) (i+1, j, k-1);;

(*------------------------------Q14:---------------------*)

let colorie_liste (col:couleur) (l:case list) :case_coloree list=
  let colorie_case c = (c,col) in List.map colorie_case l;;

(*------------------------------Q15:---------------------*)

let tourner_config ((cc_li,cl_li,m):configuration) :configuration =
  let new_cl_li = tourner_liste cl_li in
  let n = 6/(List.length cl_li) in
  let tmp n (case,col) = ((tourner_case n case),col) in
  let new_cc_li = (List.map (tmp n) cc_li) in
  (new_cc_li, new_cl_li, m);;


let tmp_conf = ([((-2, 1, 1), Vert); ((1, -2, 1), Jaune); ((1, 1, -2), Rouge)],
                [Jaune; Rouge; Vert], 1) ;;
affiche tmp_conf ;;
affiche (tourner_config tmp_conf) ;;

(*------------------------------Q16:---------------------*)
(*séparé en 3 fonctions pour plus de lisibilité*)

let colorie_sud col dim = colorie_liste col (remplir_triangle_bas dim (-dim-1,1,dim));;

let rec boucle_couleur (n:int) ((cc_li, cl_li, dim):configuration) =
  let col = List.hd cl_li in
  match n with
  |1 -> tourner_config ((colorie_sud col dim)@cc_li, cl_li, dim)
  |_ -> boucle_couleur (n-1) (tourner_config ((colorie_sud col dim)@cc_li, cl_li, dim));;

let remplir_init (cl_li:couleur list) (dim:int) :configuration =
  boucle_couleur (List.length cl_li) ([],cl_li,dim);;

affiche (remplir_init [Code "Ali";Code "Bob";Code "Jim"] 3);;

(*------------------------------Q17:---------------------*)
let quelle_couleur (c:case) ((cc_li,_,_):configuration) :couleur = associe c cc_li Libre;;

(*------------------------------Q18:---------------------*)

let rec supprime_liste l elm =
  match l with
  |[] -> []
  |e::s -> if e=elm then s else e::(supprime_liste s elm);;

let supprime ((cc_li,cl_li,m):configuration) (c:case_coloree) :configuration =
  ((supprime_liste cc_li c),cl_li,m);;

(*------------------------------Q19:---------------------*)
let est_coup_valide ((cc_li,cl_li,m):configuration) (mv:coup) :bool =
  match mv with
  |Sm(_) -> failwith "Saut multiples non implementes"
  |Du(c1,c2) -> let j1= List.hd cl_li in
      (sont_cases_voisines c1 c2)&&(quelle_couleur c1 (cc_li,cl_li,m) = j1)&&(quelle_couleur c2 (cc_li,cl_li,m) = Libre)&&(est_dans_losange c2 m);;

(*------------------------------Q20:---------------------*)
let appliquer_coup ((cc_li,cl_li,m):configuration) (mv:coup) :configuration =
  match mv with
  |Sm(_) -> failwith "Saut multiples non implementes"
  |Du(c1,c2) -> let j1= List.hd cl_li in supprime (cc_li@[(c2,j1)],cl_li,m) (c1,j1);;

(*------------------------------Q21:---------------------*)
let mettre_a_jour_configuration (conf:configuration) (mv:coup) :configuration =
  if (est_coup_valide conf mv) then (appliquer_coup conf mv) else failwith "coup invalide, le joueur doit rejouer";;

(*------------------------------Q22:---------------------*)
let rec est_libre_seg (i1,j1,k1) (i2,j2,k2) conf =
(*let vi= if i2-i1=0 then 0 else (i2-i1)/abs(i2-i1) and vj= if j2-j1=0 then 0 else (j2-j1)/abs(j2-j1) and vk= if k2-k1=0 then 0 else (k2-k1)/abs(k2-k1) in*)
  let ((vi,vj,vk),_) = vec_et_dist (i1,j1,k1) (i2,j2,k2) in
  if (sont_cases_voisines (i1,j1,k1) (i2,j2,k2)) 
  then true
  else (quelle_couleur (i1+vi,j1+vj,k1+vk) conf = Libre)&&(est_libre_seg (i1+vi,j1+vj,k1+vk) (i2,j2,k2) conf);;

(*------------------------------Q23:---------------------*)
let est_saut (c1:case) (c2:case) (config:configuration) =
  let p = calcul_pivot c1 c2 in
  match p with
  |None -> false
  |Some(c) -> (quelle_couleur c2 config = Libre)&&(est_libre_seg c1 c config)&&(est_libre_seg c c2 config);;

(*#########################################plus testé à partir d'ici#############################################################*)
(*------------------------------Q24:---------------------*)
let rec est_saut_multiple (cl:case list) (config:configuration) :bool =
  match cl with
  |[] -> false
  |c1::[] -> false
  |c1::c2::[] -> est_saut c1 c2 config
  |c1::c2::s -> (est_saut c1 c2 config)&&(est_saut_multiple (c2::s) config);;

(*------------------------------Q25:---------------------*)

let est_coup_valide ((cc_li,cl_li,m):configuration) (mv:coup) :bool =
  let j1= List.hd cl_li in
  match mv with
  |Sm(cl) -> (est_saut_multiple cl (cc_li,cl_li,m))&&(quelle_couleur (List.hd cl) (cc_li,cl_li,m) = j1)&&(quelle_couleur (der_liste cl) (cc_li,cl_li,m) = Libre)&&(est_dans_losange (der_liste cl) m)
  |Du(c1,c2) -> (sont_cases_voisines c1 c2)&&(quelle_couleur c1 (cc_li,cl_li,m) = j1)&&(quelle_couleur c2 (cc_li,cl_li,m) = Libre)&&(est_dans_losange c2 m);;

let appliquer_coup ((cc_li,cl_li,m):configuration) (mv:coup) :configuration =
  let j1= List.hd cl_li in
  match mv with
  |Sm(cl) -> supprime (cc_li@[((der_liste cl),j1)],cl_li,m) ((List.hd cl),j1)
  |Du(c1,c2) -> supprime (cc_li@[(c2,j1)],cl_li,m) (c1,j1);;

let mettre_a_jour_configuration (conf:configuration) (mv:coup) :configuration =
  if (est_coup_valide conf mv) then (appliquer_coup conf mv) else failwith "coup invalide, le joueur doit rejouer";;

(*------------------------------Q26:---------------------*)
let score ((cc_li,cl_li,m):configuration) :int =
  let p = List.hd cl_li in
  let f (j1:couleur) (((i,j,k),col):case_coloree) :int = if col = j1 then i else 0 in
  List.fold_left (+) 0 (List.map (f p) cc_li);;

let score_gagnant dim =
  let expression i = (dim-i)*(dim+i+1) in
  List.fold_left (+) 0 (List.init dim expression)
(*somme de i allant de 0 à dim-1 de (  (dim-i)*(dim+1+i)  )   *)

(*------------------------------Q27:---------------------*)
let gagne ((cc_li,cl_li,m):configuration) :bool =
  score (cc_li,cl_li,m) = score_gagnant m;;

(*------------------------------Q28:---------------------*)
let rec est_partie ((cc_li,cl_li,m):configuration) (mv_li:coup list) :couleur =
  (*
  1: y a-t-il encore un coup ? si non: Libre; si oui: 2
  2: est-il valide ? si non: failwith; si oui: applique puis 3;
  3: est-il gagnant ? si oui: cl_li.hd; si non: tourne puis recomence;
  *)
  match mv_li with
  |[] -> Libre
  |mv::s -> if not(est_coup_valide (cc_li,cl_li,m) mv) then failwith "Error: coup invalide dans la sequence"
      else let new_config = appliquer_coup (cc_li,cl_li,m) mv in
        if gagne new_config then List.hd cl_li
        else est_partie (tourner_config new_config) s;;

(*cas à tester:
   partie gagnante simple
   partie gagnante avec coup après la victoire
   partie avec coup invalide
   partie sans gagnant
*)

(*------------------------------Q29:---------------------*)
let coup_unitaire_possibles (config:configuration) ((i,j,k):case) :coup list =
  let rec tmp mv_list c_list =
    match c_list with
    |[] -> mv_list
    |c::s -> let new_mv_li = if est_coup_valide config (Du ((i,j,k),c)) then mv_list@[Du ((i,j,k),c)] else mv_list in tmp new_mv_li s
  in
  let liste_voisins=[(i-1,j+1,k);(i-1,j,k+1);(i+1,j-1,k);(i+1,j,k-1);(i,j-1,k+1);(i,j+1,k-1)] in
  tmp [] liste_voisins;;
let saut_multiple_possibles (config:configuration) (c:case) :coup list = [];;(*à faire (non exhaustive)*)
let coup_possibles (config:configuration) (c:case) :coup list = (coup_unitaire_possibles config c)@(saut_multiple_possibles config c);;

(*------------------------------Q30:---------------------*)
let max_list (li: 'a list) :'a =
  match li with
  |hd::s -> List.fold_left max hd s
  |[] -> failwith "maximum d'une liste vide";;

let list_case_joueur ((cc_li,cl_li,m):configuration) :case list =
  let rec tmp cc_list coul rep =
    match cc_list with
    |[] -> rep
    |(c,col)::s -> let new_rep = if col=coul then rep@[c] else rep in tmp s coul new_rep
  in
  tmp cc_li (List.hd cl_li) [];;

let strategie_gloutonne (config:configuration) :coup =
  let mv_li = List.concat (List.map (coup_possibles config) (list_case_joueur config)) in
  let tmp config mv = (score (appliquer_coup config mv),mv) in
  let _,rep = max_list (List.map (tmp config) mv_li) in rep;;

(*---------------------------test final------------------*)
let rec sleep t =
  if t=0. then sleep (Sys.time()) else
  if (Sys.time()) < t+.1. then sleep t else ();;

let rec generer_partie (config:configuration) (mv_li:coup list) =
  let new_mv = strategie_gloutonne config in
  let new_config = appliquer_coup config new_mv and new_mv_li = mv_li@[new_mv] in
  if gagne new_config then new_mv_li else generer_partie (tourner_config new_config) new_mv_li;; (*gagne s'arrête trop tôt*)

let rec affiche_partie ((cc_li,cl_li,m):configuration) (mv_li:coup list) :unit=
  match mv_li with
  |[] -> ()
  |mv::s -> let _=print_endline "Nouveau tour" in
      let _=affiche (cc_li,cl_li,m) and _=affiche (appliquer_coup (cc_li,cl_li,m) mv) in
      let _=sleep 0. in
      affiche_partie (tourner_config (appliquer_coup (cc_li,cl_li,m) mv)) s;;

let test_final (n:int) :unit=
  let config = remplir_init [Code " A ";Code " B "] n in
  let mv_li = generer_partie config [] in
  affiche_partie config mv_li;;