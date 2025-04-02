module Environnement where

import Data.Map
import qualified Data.Map as Map
import Deplacement
import Ecran

data Objet = Perso Personnage | Tresor 

newtype ObjetID = OID Integer deriving(Eq)

data Environnement = Env {
                    ecran::Ecran,
                    objets:: Map ObjetID Objet,
                    emplacements::Map Coord ObjetID 
                    }

--Vérifie si l'écran est valide
prop_inv_env1::Environnement->Bool
prop_inv_env1 e = (prop_inv_final_ecran4 (ecran e))

--Vérifie si les objets placés sont dans la liste objet et inversement.
prop_inv_env2::Environnement->Bool
prop_inv_env2 e = (Map.keys (objets e)) == (Map.elems (emplacements e))

--Prop : si toutes les coordonnées de emplacements sont valides par rapport à l'écran.

--Vérifie qu'une case non-libre ne contient rien.
prop_inv_env3::Environnement->Bool
prop_inv_env3 e = Map.foldrWithKey step True (emplacements e)
                    where step key _ True = case (Map.lookup key (cases (ecran e))) of
                                                Nothing -> False
                                                Just(x) -> if(x==Plateforme||x==Metal) then False else True 
                          step _ _ False = False



--Vérifie qu'une case contenant un trésor est au dessus d'une case non-libre
{-prop_inv_env4::Environnement->Bool
prop_inv_env4 e = Map.foldrWithKey step True (emplacements e)
                    where step key _ True = case (Map.lookup key (cases (ecran e))) of
                                                Nothing -> False
                                                Just(x) -> if case (Map.lookup key (cases (ecran e))) of
                                                            Nothing -> False
                                                J           ust(x) -> if(x==Plateforme||x==Metal) then False else True
                          step _ _ False = False
-}

