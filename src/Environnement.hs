module Environnement where

import Data.Map
import qualified Data.Map as Map
import Deplacement
import Ecran
import Data.Maybe(fromJust)

data Objet = Perso Personnage | Tresor 

newtype ObjetID = OID Integer deriving(Eq,Ord)

data Environnement = Env {
                    ecran::Ecran,
                    nbObjets::Integer,
                    objets:: Map ObjetID Objet,
                    emplacements::Map Coord ObjetID 
                    }

--Renvoit l'objet dans la case donnée
objet_dans_case::Coord->Environnement->Maybe Objet
objet_dans_case coord env = (Map.lookup coord (emplacements env))>>=(\oid->Map.lookup oid (objets env))

--Vérifie si l'écran de l'environnement est valide
prop_inv_env1::Environnement->Bool
prop_inv_env1 e = (prop_inv_final_ecran4 (ecran e))

--Vérifie si les objets placés sont dans la liste objet et inversement.
prop_inv_env2::Environnement->Bool
prop_inv_env2 e = (Map.keys (objets e)) == (Map.elems (emplacements e))

--Vérifie qu'une case non-libre ne contient rien.
prop_inv_env3::Environnement->Bool
prop_inv_env3 e = Map.foldrWithKey step True (emplacements e)
                    where step key _ True = case (Map.lookup key (cases (ecran e))) of
                                                Nothing -> False
                                                Just(x) -> if(x==Plateforme||x==Metal) then False else True 
                          step _ _ False = False

--vérifie si toutes les coordonnées de emplacements sont valides par rapport à l'écran.
prop_inv_env4::Environnement->Bool
prop_inv_env4 (Env e _ _ emp) = Map.foldrWithKey step True (emp) where
                                step (C abs ord) _ True = (abs>=0) && (abs<(hauteur e))&&(ord>=0)&&(ord<(largeur e))
                                step _ _ False = False 

--Vérifie qu'une case contenant un trésor est au dessus d'une case non-libre
prop_inv_env5::Environnement->Bool
prop_inv_env5 e = Map.foldrWithKey step True (emplacements e)
                    where step c@(C abs ord) _ True = case (objet_dans_case c e) of
                                                      Just(Tresor)->case (Map.lookup (C (abs) (ord-1)) (cases (ecran e))) of
                                                                        Just(x)-> if (x==Metal||x==Plateforme) then True else False
                                                      _->True
                          step _ _ False = False

--Invariant final pour les environnements
prop_inv_final_env6::Environnement->Bool
prop_inv_final_env6 e = prop_inv_env1 e && prop_inv_env2 e && prop_inv_env3 e && prop_inv_env4 e && prop_inv_env5 e

{-data Environnement = Env {
                    ecran::Ecran,
                    nbObjets::Integer,
                    objets:: Map ObjetID Objet,
                    emplacements::Map Coord ObjetID 
                    }
-}

--initialise un environnement avec un écran de longueur et de largeur données 
initEnv::Integer->Integer->Maybe Environnement
initEnv h l |h>0&&l>0 = Just(Env (fromJust (initEcran h l)) 0 Map.empty Map.empty)
            |otherwise = Nothing


{-ajouterObjet::Environnement->Objet-> 


supprimerObjet::



-}



--Monad (Etat Ecran)
--do dans Maybe ? 

