module Deplacement where

import Ecran
import Data.Map(Map)
import qualified Data.Map as Map

--Il faut check que Coord pas négatif ?? dans Personnage et aussi dans changeCoord ?? 
--Invariants Personnage ?

data TypePersonnage = Joueur | Garde

data Personnage = Personnage TypePersonnage Coord

--Modifie les coordonnées du personnage donné
changeCoord::Coord->Personnage->Personnage
changeCoord c' (Personnage t c) = Personnage t c' 

--précondition aGauche et postconditions

--Gérer le Nothing ? -> si le personnage n'est pas dans l'écran
--Vérifie si le personnage n'est pas dans une plateforme ou dans du métal, et bien dans l'écran.
prop_pre_aGauche1::Personnage->Ecran->Bool
prop_pre_aGauche1 (Personnage _ c) e = case (Map.lookup c (cases e)) of
                                        Just(x) -> if (x==Plateforme||x==Metal) then False else True
                                        Nothing -> False


--aGauche::Personnage->Ecran->Personnage






