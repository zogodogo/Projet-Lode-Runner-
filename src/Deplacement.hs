module Deplacement where

import Ecran
import Data.Map(Map)
import qualified Data.Map as Map

import Environnement

data TypePersonnage = Joueur | Garde ObjetID deriving(Eq)

--Vérifie que le personnage soit bien possiblement dans un écran.
prop_inv_personnage::Personnage->Bool
prop_inv_personnage (Personnage _ (C abs ord) ) = abs>=0&&ord>=0

data Personnage = Personnage TypePersonnage Coord deriving(Eq)


--Vérifie que la coordonnée donnée est valide
prop_pre_changeCoord1::Coord->Personnage->Bool
prop_pre_changeCoord1 (C abs ord) _ = abs>=0&&ord>=0

--Modifie les coordonnées du personnage donné
changeCoord::Coord->Personnage->Personnage
changeCoord c' (Personnage t c) = Personnage t c' 

--Vérifie si le personnage n'est pas dans une plateforme ou dans du métal, et bien dans l'écran.
prop_pre_aGauche::Personnage->Ecran->Bool
prop_pre_aGauche (Personnage _ c) e = case (Map.lookup c (cases e)) of
                                        Just(x) -> if (x==Plateforme||x==Metal) then False else True
                                        Nothing -> False
 
aGauche::Personnage->Ecran->Personnage
aGauche pers@(Personnage _ (C abs ord)) e = case (Map.lookup (C (abs-1) ord) (cases e)) of
                                                Nothing -> pers
                                                Just(x) -> if (x==Plateforme||x==Metal) 
                                                            then pers 
                                                           else case (Map.lookup (C (abs) (ord-1)) (cases e)) of
                                                                Nothing-> pers
                                                                Just(y)-> if(y==Metal||y==Plateforme||y==Echelle) 
                                                                            then changeCoord (C (abs-1) ord) pers
                                                                          else case (Map.lookup (C abs ord) (cases e)) of
                                                                                Nothing->pers
                                                                                Just(z)->if(z==Echelle||z==Rail) then changeCoord (C (abs-1) ord) pers else pers

prop_post_aGauche::Personnage->Ecran->Personnage->Bool
prop_post_aGauche p e p'= aGauche p e == p'

aDroite::Personnage->Ecran->Personnage
aDroite pers@(Personnage _ (C abs ord)) e = case (Map.lookup (C (abs+1) ord) (cases e)) of
                                        Nothing -> pers
                                        Just(x) -> if (x==Plateforme||x==Metal) 
                                            then pers 
                                            else case (Map.lookup (C (abs) (ord-1)) (cases e)) of
                                                    Nothing->pers
                                                    Just(y)-> if(y==Metal||y==Plateforme||y==Echelle) then changeCoord (C (abs+1) ord) pers
                                                    else case (Map.lookup (C abs ord) (cases e)) of
                                                        Nothing->pers
                                                        Just(z)->if(z==Echelle||z==Rail) then changeCoord (C (abs+1) ord) pers else pers

enHaut::Personnage->Ecran->Personnage
enHaut pers@(Personnage _ (C abs ord)) e = case (Map.lookup (C abs (ord+1)) (cases e)) of
                                        Nothing -> pers
                                        Just(x) -> if (x==Plateforme || x==Metal) 
                                            then pers 
                                            else case (Map.lookup (C (abs) (ord)) (cases e)) of
                                                    Nothing->pers
                                                    Just(y)-> if(y==Echelle) then changeCoord (C abs (ord+1)) pers
                                                                             else pers      

enBas::Personnage->Ecran->Personnage
enBas pers@(Personnage _ (C abs ord)) e = case (Map.lookup (C abs (ord-1)) (cases e)) of
                                        Nothing -> pers
                                        Just(x) -> if (x==Metal || x==Plateforme) 
                                            then pers 
                                            else changeCoord (C abs (ord-1)) pers 





