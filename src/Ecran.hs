module Ecran where

import Data.Map(Map)
import qualified Data.Map as Map
import Data.Set
import qualified Data.Set as Set


data Case = Vide | Plateforme | Trou | Echelle | Rail | Metal deriving (Eq,Show)

data Coord = C Integer Integer deriving (Eq,Show)

instance Ord Coord where
    (C x1 y1) <= (C x2 y2) = (x1 < x2) || (x1 == x2 && y1 < y2)

data Ecran = Ecran {
                    hauteur :: Integer,
                    largeur :: Integer,
                    cases :: Map Coord Case
                    } deriving (Show)

--initialise un écran à partir d'une longueur et d'une largeur.
initEcran::Integer->Integer->Maybe Ecran
initEcran h l | h>0&&l>0 = Just (Ecran h l (Map.fromList [(C abs ord,Vide)|abs<-[0..(h-1)],ord<-[0..(l-1)]]))
              | otherwise = Nothing
              
--Tests qui créent des écrans au hasard etc...
--Toujours vérifier si on peut utiliser les typeclasses genre Monade, Monoid, Functor, etc...


--Invariant vérifiant que la hauteur et la largeur sont plus grandes que 0.
prop_inv_ecran1::Ecran->Bool
prop_inv_ecran1 e = (hauteur e)>0&&(largeur e)>0

--Invariant vérifiant que toutes les coordonnées C(i j) telles que 0<=i<hauteurEcran et 0<=j<largeurEcran sont bien dans la table d'association.
prop_inv_coord_ecran2::Ecran->Bool
prop_inv_coord_ecran2 (Ecran h l c)= Map.keys c == [(C abs ord)|abs<-[0..(h-1)],ord<-[0..(l-1)]]

--Invariant vérifiant si toutes les coordonnées de la forme C(x y) ont bien 0<=x<hauteurEcran et 0<=y<largeurEcran
prop_inv_coord_ecran3::Ecran->Bool
prop_inv_coord_ecran3 e = Map.foldrWithKey step True (cases e) where
                                step (C abs ord) _ True = (abs>=0) && (abs<(hauteur e))&&(ord>=0)&&(ord<(largeur e))
                                step _ _ False = False 

--Invariant final pour un écran
prop_inv_final_ecran4::Ecran->Bool
prop_inv_final_ecran4 e = (prop_inv_ecran1 e)&&(prop_inv_coord_ecran2 e)&&(prop_inv_coord_ecran3 e) 

--Test d'un écran
creerEcran :: Ecran
creerEcran = Ecran {
    hauteur = 2,  -- Hauteur de l'écran
    largeur = 2,  -- Largeur de l'écran
    cases = Map.fromList [
        (C 0 1, Plateforme),
        (C 0 0, Trou),
        (C 1 0, Echelle),
        (C 1 1, Rail)
      ]
}

--Faut gérer le Nothing ?? Genre quand y'a Nothing, on renvoit une erreur ou juste l'écran de base
--fonction qui à partir d'un écran et d'une coordonnée c, renvoit ce même écran dans lequel la case c devient un trou si possible.
creuse::Ecran->Coord->Ecran
creuse e c = let rep = (Map.insert c Trou (cases e)) in if Map.lookup c (cases e) == Just(Plateforme) then (Ecran (hauteur e) (largeur e) rep) else e

creuse2::Ecran->Coord->Ecran
creuse2 e c =case(Map.lookup c (cases e)) of
            Just(Plateforme)->Ecran (hauteur e) (largeur e) (Map.insert c Trou (cases e))
            _->e 

--préconditions fonction creuse

--Vérifie que la coordonnée est bien une clé de la table d'association
prop_pre_creuse1::Ecran->Coord->Bool
prop_pre_creuse1 e c = case(Map.lookup c (cases e)) of
                        Nothing-> False
                        _->True

--postconditions fonction creuse


--Ecrire fonction rebouche

--Preuve (Pas obligatoire ?) et Ecran fini



