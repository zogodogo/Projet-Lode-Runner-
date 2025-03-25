module Ecran where

import Data.Map(Map)
import qualified Data.Map as Map


data Case = Vide | Plateforme | Trou | Echelle | Rail | Metal deriving Eq

data Coord = C Integer Integer deriving Eq

instance Ord Coord where
    (C x1 y1) <= (C x2 y2) = (x1 < x2) || (x1 == x2 && y1 < y2)

data Ecran = Ecran {
                    hauteur :: Integer,
                    largeur :: Integer,
                    cases :: Map Coord Case
                    }

--Ecrire des invariants pour l'écran + des tests qui créent des écrans au hasard etc...
--Pas oublier de faire l'invariant qui fusionne tous les invariants.
--Toujours vérifier si on peut utiliser les typeclasses genre Monade, Monoid, Functor, etc...


--Invariant vérifiant que la hauteur et la largeur sont plus grands que 0.
prop_inv_ecran1::Ecran->Bool
prop_inv_ecran1 e = (hauteur e)>0&&(largeur e)>0

--Invariant de la question 1.1 
prop_inv_coord_ecran2::Ecran->Bool
prop_inv_coord_ecran2 = undefined

--Invariant vérifiant si toutes les coordonnées de la forme  C(x y) ont bien 0<=x<hauteurEcran et 0<=y<largeurEcran
prop_inv_ecran3_coord::Ecran->Bool
prop_inv_ecran3_coord e = Map.foldrWithKey step True (cases e) where
                                step (C abs ord) _ True = (abs>=0) && (abs<(hauteur e))&&(ord>=0)&&(ord<(largeur e))
                                step _ _ False = False 


--Test d'un écran
creerEcran :: Ecran
creerEcran = Ecran {
    hauteur = 2,  -- Hauteur de l'écran
    largeur = 2,  -- Largeur de l'écran
    cases = Map.fromList [
        (C 0 0, Plateforme),
        (C 0 1, Trou),
        (C 1 0, Echelle),
        (C 1 1, Rail)
      ]
}

--préconditions et postconditions fct creuse à écrire.
--On peut peut-être utiliser les monades ici pour utiliser directement l'intérieur du Maybe du lookup???

--Faut gérer le Nothing ??

creuse::Ecran->Coord->Ecran
creuse e c = let rep = (Map.insert c Trou (cases e)) in if Map.lookup c (cases e) == Just(Plateforme) then (Ecran (hauteur e) (largeur e) rep) else e


creuse2::Ecran->Coord->Ecran
creuse2 e c =case(Map.lookup c (cases e)) of
            Just(Plateforme)->Ecran (hauteur e) (largeur e)    (Map.insert c Trou (cases e))
            _->e


--Ecrire fonction rebouche

--Tests + Constructeurs intelligent + Preuve (Pas obligatoire ?) et Ecran fini