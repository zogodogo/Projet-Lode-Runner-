module Environnement where

import Data.Map
import qualified Data.Map as Map
import Deplacement
import Ecran
import Data.Maybe(fromJust)
import qualified Data.Set as Set

data Objet = Perso Personnage | Tresor deriving Eq
newtype ObjetID = OID Integer deriving(Eq,Ord,Show)

data Environnement = Env {
                    ecran::Ecran,
                    objets:: Map ObjetID Objet,
                    emplacements::Map Coord ObjetID 
                    }

instance Eq Environnement where
  (Env e1 o1 m1) == (Env e2 o2 m2) =e1 == e2 &&o1 == o2 && m1 == m2

--pré-condition de la fonction initEnv
prop_pre_initEnv::Integer->Integer->Bool
prop_pre_initEnv h l = h>0&&l>0

-- Vérifie si une coordonnée est dans les bornes de l'écran h*l
coordValide :: Integer -> Integer -> Coord -> Bool
coordValide h l (C x y) = x >= 0 && x < h && y >= 0 && y < l

--pré-condition de initEnv2
prop_pre_initEnv2 :: Integer -> Integer -> Coord -> [Coord] -> [Coord] -> Map Coord Case -> Bool
prop_pre_initEnv2 h l c1 c2 c3 m =
  all (coordValide h l) (c1 : c2 ++ c3) &&  -- vérifie que toutes les coordonnées sont valides
  case initEcran2 h l m of
    Just e  -> prop_inv_final_ecran4 e
    Nothing -> False

--pré-condition de initEnv3
prop_pre_initEnv3 :: Integer -> Integer -> Coord -> [Coord] -> [Coord] -> Map Coord Case -> Bool
prop_pre_initEnv3 h l c1 c2 c3 m =
  all (coordValide h l) (c1 : c2 ++ c3) &&  -- vérifie que toutes les coordonnées sont valides
  case initEcran2 h l m of
    Just e  -> prop_inv_final_ecran4 e
    Nothing -> False

--initialise un environnement avec un écran de longueur et de largeur données 
initEnv::Integer->Integer->Maybe Environnement
initEnv h l |prop_pre_initEnv h l = Just(Env (fromJust (initEcran h l)) Map.empty Map.empty)
            |otherwise = Nothing

-- Initialise un environnement
initEnv2 :: Integer -> Integer -> Coord -> [Coord] -> [Coord] -> (Map Coord Case) -> Maybe Environnement
initEnv2 h l coordPerso listeGarde listeTresor carte =
    let reponse
            | prop_pre_initEnv h l =Just(
                Env (fromJust (initEcran2 h l carte))
                    (insert (OID 1) (Perso (Personnage J coordPerso)) --Ajout du joueur
                        (Map.union
                            (coordToGarde listeGarde 2)
                            (coordToTresor listeTresor (toInteger (length listeGarde) + 2))
                        )
                    )
                    (insert coordPerso (OID 1)
                        (Map.union
                            (coordToEmp listeGarde 2)
                            (coordToEmp listeTresor (toInteger (length listeGarde) + 2))
                        )
                    ))
            | otherwise = Nothing
    in case (reponse) of
        Just(rep)->if prop_inv_final_env7 rep then reponse else Nothing
        Nothing->Nothing


-- Initialise un environnement dans le cas où il y a 2 joueurs
initEnv3 :: Integer -> Integer -> Coord -> [Coord] -> [Coord] -> (Map Coord Case) -> Maybe Environnement
initEnv3 h l coordPerso@(C abs ord) listeGarde listeTresor carte =
    let reponse
            | prop_pre_initEnv h l =Just(
                Env (fromJust (initEcran2 h l carte))
                    (insert (OID 2) (Perso (Personnage J (C (abs+1) ord)))
                    (insert (OID 1) (Perso (Personnage J coordPerso)) --Ajout des 2 joueurs
                        (Map.union
                            (coordToGarde listeGarde 3)
                            (coordToTresor listeTresor (toInteger (length listeGarde) + 3))
                        )
                    ))
                    (insert (C (abs+1) ord) (OID 2) (insert coordPerso (OID 1)
                        (Map.union
                            (coordToEmp listeGarde 3)
                            (coordToEmp listeTresor (toInteger (length listeGarde) + 3))
                        )
                    )))
            | otherwise = Nothing
    in case (reponse) of
        Just(rep)->if prop_inv_final_env7 rep then reponse else Nothing
        Nothing->Nothing

--post-condition de la fonction initEnv
prop_post_initEnv :: Integer -> Integer-> Bool
prop_post_initEnv h l =
    case initEnv h l of
        Just env ->
            prop_inv_final_env7 env &&
            prop_inv_final_ecran4 (ecran env)
        Nothing -> True

--post-condition de la fonction initEnv2
prop_post_initEnv2 :: Integer -> Integer -> Coord -> [Coord] -> [Coord] -> Map Coord Case -> Bool
prop_post_initEnv2 h l coordPerso listeGarde listeTresor carte =
    case initEnv2 h l coordPerso listeGarde listeTresor carte of
        Just env ->
            prop_inv_final_env7 env &&
            prop_inv_final_ecran4 (ecran env)
        Nothing -> True

--post-condition de la fonction initEnv3
prop_post_initEnv3 :: Integer -> Integer -> Coord -> [Coord] -> [Coord] -> Map Coord Case -> Bool
prop_post_initEnv3 h l coordPerso listeGarde listeTresor carte =
    case initEnv2 h l coordPerso listeGarde listeTresor carte of
        Just env ->
            prop_inv_final_env7 env &&
            prop_inv_final_ecran4 (ecran env)
        Nothing -> True


--fonction auxiliaire qui transforme une liste de coordonnées en objets dans environnement
coordToGarde:: [Coord]-> Integer ->(Map ObjetID Objet)
coordToGarde [] _ = Map.empty
coordToGarde (c:cs) x = Map.insert (OID x) (Perso (Personnage (G 0) c)) (coordToGarde cs (x+1))

--fonction auxiliaire qui transforme une liste de coordonnées en objets dans environnement
coordToTresor:: [Coord]-> Integer ->(Map ObjetID Objet)
coordToTresor [] _ = Map.empty
coordToTresor (c:cs) x = Map.insert (OID x) Tresor (coordToTresor cs (x+1))

--fonction auxiliaire qui transforme une liste de coordonnées en emplacements dans environnement
coordToEmp :: [Coord]->Integer->(Map Coord ObjetID)
coordToEmp [] _ = Map.empty
coordToEmp (c:cs) x = Map.insert c (OID x) (coordToEmp cs (x+1))

--renvoit l'objet dans la case donnée
objet_dans_case::Coord->Environnement->Maybe Objet
objet_dans_case coord env = (Map.lookup coord (emplacements env))>>=(\oid->Map.lookup oid (objets env))

--retourne l'OID d'un objet
objetID :: Maybe Objet -> Environnement -> Maybe ObjetID
objetID Nothing _ = Nothing
objetID (Just obj) (Env _ objets _) =
    Map.foldrWithKey
        (\oid o acc -> if o == obj then Just oid else acc)
        Nothing
        objets

--renvoit le dictionnaire des personnages, avec en clé l'ID et en valeur le personnage.
listePersonnage::Environnement->Map ObjetID Objet
listePersonnage (Env _ obj _) = Map.filter aux obj
                                            where aux objet = case objet of
                                                            Tresor->False
                                                            Perso _ -> True

--renvoit true si l'OID donné est bien celui d'un personnage
boolPersonnage::ObjetID->Environnement->Bool
boolPersonnage oid env = case (Map.lookup oid (listePersonnage env)) of
                        Just(_)->True
                        Nothing->False

--Vérifie si l'écran de l'environnement est valide
prop_inv_env1::Environnement->Bool
prop_inv_env1 e = (prop_inv_final_ecran4 (ecran e))

--invariant de env
prop_inv_env2 :: Environnement -> Bool
prop_inv_env2 e = 
  let idsInObjets = Set.fromList (Map.keys (objets e))
      idsInEmplacements = Set.fromList (Map.elems (emplacements e))
  in idsInObjets == idsInEmplacements

--Vérifie qu'une case non-libre ne contient rien.
prop_inv_env3::Environnement->Bool
prop_inv_env3 e = Map.foldrWithKey step True (emplacements e)
                    where step key _ True = case (Map.lookup key (cases (ecran e))) of
                                                Nothing -> False
                                                Just(x) -> if(x==Plateforme||x==Metal) then False else True 
                          step _ _ False = False

--vérifie si toutes les coordonnées de emplacements sont valides par rapport à l'écran.
prop_inv_env4::Environnement->Bool
prop_inv_env4 (Env e _ emp) = Map.foldrWithKey step True (emp) where
                                step (C abs ord) _ True = (abs>=0) && (abs<(hauteur e))&&(ord>=0)&&(ord<(largeur e))
                                step _ _ False = False 

--vérifie qu'une case contenant un trésor est au dessus d'une case non-libre
prop_inv_env5::Environnement->Bool
prop_inv_env5 e = Map.foldrWithKey step True (emplacements e)
                    where step c@(C abs ord) _ True = case (objet_dans_case c e) of
                                                      Just(Tresor)->case (Map.lookup (C (abs) (ord-1)) (cases (ecran e))) of
                                                                        Just(x)-> if (x==Metal||x==Plateforme) then True else False
                                                      _->True
                          step _ _ False = False

--vérifie que les coordonnées des personnages dans objets correspondent bien à celles dans emplacements
prop_inv_env6::Environnement->Bool
prop_inv_env6 env = Map.foldrWithKey aux True (listePersonnage env)
                        where aux oid (Perso (Personnage _ coord)) True = case (Map.lookup coord (emplacements env)) of
                                                                    Just(oid2)->oid==oid2
                                                                    Nothing->False
                              aux _ _ False = False

--Invariant final pour les environnements
prop_inv_final_env7::Environnement->Bool
prop_inv_final_env7 e = prop_inv_env1 e && prop_inv_env2 e && prop_inv_env3 e && prop_inv_env4 e && prop_inv_env5 e && prop_inv_env6 e

--vérifie que la case modifiée est bien dans l'écran de l'environnement
prop_pre_modifierCaseEnv::Coord->Environnement->Bool
prop_pre_modifierCaseEnv (C abs ord) env = abs>0&&abs<(hauteur (ecran env))&&ord>0&&ord<(largeur(ecran env))

-- fonction modifiant la case donnée en y ajoutant l'objet donné
modifierCaseEnv :: Coord -> Maybe Objet -> Environnement -> Environnement
modifierCaseEnv coord obj env@(Env ecran objets empl)
    | prop_pre_modifierCaseEnv coord env =
        case objet_dans_case coord env of
            Just _ -> case obj of
                Just o  ->
                    let suppr = fromJust (Map.lookup coord empl)
                    in Env ecran 
                           (Map.delete suppr (Map.insert (fromJust(objetID obj env)) o objets))
                           (Map.insert coord (fromJust(objetID obj env)) empl)
                Nothing ->
                    case Map.lookup coord empl of
                        Just oid -> Env ecran 
                                        (Map.delete oid objets)
                                        (Map.delete coord empl)
                        Nothing  -> env
            Nothing -> case obj of
                Just o  -> Env ecran
                                (Map.insert (fromJust(objetID obj env)) o objets)
                                (Map.insert coord (fromJust(objetID obj env)) empl)
                Nothing -> env
    | otherwise = env

--vérifie que l'invariant des environnements est bien respecté après la méthode modifierCaseEnv
prop_post_modifierCaseEnv :: Coord -> Maybe Objet -> Environnement -> Bool
prop_post_modifierCaseEnv coord obj env =  
    let envModif = modifierCaseEnv coord obj env in prop_inv_final_env7 envModif &&
        if not (prop_pre_modifierCaseEnv coord env)
        then envModif == env  
        else True

--vérifie que la case auquelle on veut ajouter un objet est bien dans l'écran de l'environnement
prop_pre_ajouterObjet1::Coord->Objet->Environnement->Bool
prop_pre_ajouterObjet1 (C abs ord) _ env = abs>0&&abs<(hauteur (ecran env))&&ord>0&&ord<(largeur(ecran env))

--vérifie que la case donnée en entrée est bien vide
prop_pre_ajouterObjet2::Coord->Objet->Environnement->Bool
prop_pre_ajouterObjet2 c _ e = case (objet_dans_case c e) of
                                Just(_) -> False
                                Nothing -> True

--fonction qui ajoute un objet donné dans la case choisie
ajouterObjet::Coord->Objet->Environnement->Environnement
ajouterObjet coord obj env |prop_pre_ajouterObjet2 coord obj env&&prop_pre_ajouterObjet1 coord obj env = modifierCaseEnv coord (Just obj) env
                           |otherwise = env

--vérifie que l'invariant des environnements est bien respecté après la méthode ajouterObjet
prop_post_ajouterObjet::Coord->Objet->Environnement->Bool
prop_post_ajouterObjet c o e = prop_inv_final_env7 (ajouterObjet c o e)

--vérifie que la case qu'on veut supprimer est bien dans l'écran de l'environnement
prop_pre_supprimerObjet1::Coord->Environnement->Bool
prop_pre_supprimerObjet1 (C abs ord) env = abs>0&&abs<(hauteur (ecran env))&&ord>0&&ord<(largeur(ecran env))

--vérifie que la case qu'on veut supprimer n'est pas vide
prop_pre_supprimerObjet2::Coord->Environnement->Bool
prop_pre_supprimerObjet2 c env = case (objet_dans_case c env) of 
                                Just(_) -> True
                                Nothing -> False

--vérifie que l'objet à supprimer n'est pas un personnage.
prop_pre_supprimerObjet3::Coord->Environnement->Bool
prop_pre_supprimerObjet3 c env = case (objet_dans_case c env) of
                                Just(Perso(_))->False
                                _->True

--fonction supprimant l'objet contenu dans la case donnée en argument excepté les personnages
supprimerObjet::Coord->Environnement->Environnement
supprimerObjet c env |prop_pre_supprimerObjet1 c env&&prop_pre_supprimerObjet2 c env && prop_pre_supprimerObjet3 c env= modifierCaseEnv c Nothing env
                     |otherwise = env

--vérifie que l'invariant des environnements est bien respecté après la méthode supprimerObjet
prop_post_supprimerObjet::Coord->Environnement->Bool
prop_post_supprimerObjet c e = prop_inv_final_env7 (supprimerObjet c e)

--Vérifie que l'objetID donné est bien celui d'un personnage
prop_pre_deplEnv::Move->ObjetID->Environnement->Bool
prop_pre_deplEnv _ oid env = boolPersonnage oid env

--déplace le personnage correspondant à l'objetID donné, avec le mouvement donné, si possible. Utilisé seulement pour le joueur.
deplEnv::Move->ObjetID->Environnement->Environnement
deplEnv m@(Move fct) oid env@(Env ecran objets _) |prop_pre_deplEnv m oid env =
                                            let Perso(perso) = fromJust(Map.lookup oid objets) 
                                                Personnage _ ancCoord = perso 
                                                nvperso = fct perso ecran 
                                                Personnage _ nvCoord = nvperso in
                                                if (ancCoord==nvCoord) then env 
                                                else let (Env ecran2 objets2 empl2) = (supprimerObjet nvCoord env) 
                                                in (Env ecran2 (Map.insert oid (Perso(nvperso)) objets2) empl2)

--post-condition de deplEnv
prop_post_deplEnv :: Move -> ObjetID -> Environnement -> Bool
prop_post_deplEnv m oid env =
  let envModif = deplEnv m oid env
  in if not (prop_pre_deplEnv m oid env)
        then envModif == env
        else
          let Perso persoInit = fromJust (Map.lookup oid (objets env))
              Personnage _ coordInit = persoInit
              Perso persoModif = fromJust (Map.lookup oid (objets envModif))
              Personnage _ coordModif = persoModif
          in if coordInit == coordModif
                then envModif == env 
                else
                  objet_dans_case coordModif envModif == Just (Perso persoModif)
                  && objet_dans_case coordInit envModif == Nothing

--fonction comptant le nombre de trésors encore en jeu
countTresor::Environnement->Integer
countTresor env = Map.foldrWithKey step 0 (objets env)
                    where step _ Tresor acc = acc + 1
                          step _ _ acc = acc

--vérifie si l'environnement donné est valide
prop_pre_gardeMangeJoueur::Environnement->Bool
prop_pre_gardeMangeJoueur e = prop_inv_final_env7 e

--vrai si un des gardes est dans la même case qu'un joueur
gardeMangeJoueur::Environnement->Bool
gardeMangeJoueur env =  Map.foldrWithKey aux False (listePersonnage env) 
                        where aux oid  (Perso (Personnage _ coord)) False = let Just(Perso (Personnage _ coordJoueur)) = (Map.lookup (OID 1) (objets env)) in if (oid/=(OID 1)&&(coord==coordJoueur)) then True else False
                              aux _ _ False = False
                              aux _ _ True = True  

--vrai si un des gardes est dans la même case que le joueur 2
gardeMangeJoueur2::Environnement->Bool
gardeMangeJoueur2 env =  Map.foldrWithKey aux False (listePersonnage env) 
                        where aux oid  (Perso (Personnage _ coord)) False = let Just(Perso (Personnage _ coordJoueur)) = (Map.lookup (OID 2) (objets env)) in if (oid/=(OID 2)&&(coord==coordJoueur)) then True else False
                              aux _ _ False = False
                              aux _ _ True = True  

-- Supprime le joueur donné s'il est présent (Just oid), sinon ne change rien
supprimeJoueur :: Maybe ObjetID -> Environnement -> Environnement
supprimeJoueur Nothing env = env
supprimeJoueur (Just oid) (Env ecran objets emplacements) =
  let
    objets'       = Map.delete oid objets
    emplacements' = Map.filter (/= oid) emplacements
  in
    Env ecran objets' emplacements'
