module Deplacement where

import Ecran
import qualified Data.Map as Map

data TypePersonnage = J| G deriving(Eq)
data Personnage = Personnage TypePersonnage Coord deriving(Eq)
newtype Move = Move (Personnage->Ecran->Personnage)

--Vérifie que le personnage soit bien possiblement dans un écran.
prop_inv_personnage::Personnage->Bool
prop_inv_personnage (Personnage _ (C abs ord) ) = abs>=0&&ord>=0

--Initialise un personnage à partir de son type et de ses coordonnées
initPersonnage :: TypePersonnage -> Integer -> Integer -> Maybe Personnage
initPersonnage t abs ord | abs>=0&&ord>=0 = Just(Personnage t (C abs ord))
                         | otherwise = Nothing

--Vérifie que la coordonnée donnée est valide
prop_pre_changeCoord1::Coord->Personnage->Bool
prop_pre_changeCoord1 (C abs ord) _ = abs>=0&&ord>=0

--Modifie les coordonnées du personnage donné
changeCoord::Coord->Personnage->Personnage
changeCoord c' pers@(Personnage t _)|prop_pre_changeCoord1 c' pers = Personnage t c' 
                                    |otherwise = pers

--Vérifie si le personnage n'est pas dans une plateforme ou dans du métal, et bien dans l'écran.
prop_pre_aGauche::Personnage->Ecran->Bool
prop_pre_aGauche (Personnage _ c) e = case (Map.lookup c (cases e)) of
                                        Just(x) -> if (x==Plateforme||x==Metal) then False else prop_inv_final_ecran4 e
                                        Nothing -> False

--fonction qui déplace le personnage donné en entrée dans l'écran donné à gauche, si cela est possible.
aGauche::Personnage->Ecran->Personnage
aGauche pers@(Personnage _ (C abs ord)) e | prop_pre_aGauche pers e = 
                                                case (Map.lookup (C (abs-1) ord) (cases e)) of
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
                                        |otherwise = pers

--post-condition de la fonction aGauche
prop_post_aGauche::Personnage->Ecran->Personnage->Bool
prop_post_aGauche p e p'= aGauche p e == p'

--Vérifie si le personnage n'est pas dans une plateforme ou dans du métal, et bien dans l'écran.
prop_pre_aDroite::Personnage->Ecran->Bool
prop_pre_aDroite (Personnage _ c) e = case (Map.lookup c (cases e)) of
                                        Just(x) -> if (x==Plateforme||x==Metal) then False else prop_inv_final_ecran4 e
                                        Nothing -> False

--fonction qui déplace le personnage donné en entrée dans l'écran donné à droite, si cela est possible.
aDroite::Personnage->Ecran->Personnage
aDroite pers@(Personnage _ (C abs ord)) e | prop_pre_aDroite pers e =  
                                        case (Map.lookup (C (abs+1) ord) (cases e)) of
                                        Nothing -> pers
                                        Just(x) -> if (x==Plateforme||x==Metal) 
                                            then pers 
                                            else case (Map.lookup (C (abs) (ord-1)) (cases e)) of
                                                    Nothing->pers
                                                    Just(y)-> if(y==Metal||y==Plateforme||y==Echelle) then changeCoord (C (abs+1) ord) pers
                                                    else case (Map.lookup (C abs ord) (cases e)) of
                                                        Nothing->pers
                                                        Just(z)->if(z==Echelle||z==Rail) then changeCoord (C (abs+1) ord) pers else pers
                                        |otherwise = pers

--Vérifie si le personnage n'est pas dans une plateforme ou dans du métal, et bien dans l'écran.
prop_pre_enHaut::Personnage->Ecran->Bool
prop_pre_enHaut (Personnage _ c) e = case (Map.lookup c (cases e)) of
                                        Just(x) -> if (x==Plateforme||x==Metal) then False else prop_inv_final_ecran4 e
                                        Nothing -> False

--fonction qui déplace le personnage donné en entrée dans l'écran donné en haut, si cela est possible.
enHaut::Personnage->Ecran->Personnage
enHaut pers@(Personnage _ (C abs ord)) e |prop_pre_enHaut pers e =
                                        case (Map.lookup (C abs (ord+1)) (cases e)) of
                                        Nothing -> pers
                                        Just(x) -> if (x==Plateforme || x==Metal) 
                                            then pers 
                                            else case (Map.lookup (C (abs) (ord)) (cases e)) of
                                                    Nothing->pers
                                                    Just(y)-> if(y==Echelle) then changeCoord (C abs (ord+1)) pers
                                                                             else pers     
                                        |otherwise = pers 


--Vérifie si le personnage n'est pas dans une plateforme ou dans du métal, et bien dans l'écran.
prop_pre_enBas::Personnage->Ecran->Bool
prop_pre_enBas (Personnage _ c) e = case (Map.lookup c (cases e)) of
                                        Just(x) -> if (x==Plateforme||x==Metal) then False else prop_inv_final_ecran4 e
                                        Nothing -> False

--fonction qui déplace le personnage donné en entrée dans l'écran donné en bas, si cela est possible.
enBas::Personnage->Ecran->Personnage
enBas pers@(Personnage _ (C abs ord)) e |prop_pre_enBas pers e = 
                                        case (Map.lookup (C abs (ord-1)) (cases e)) of
                                        Nothing -> pers
                                        Just(x) -> if (x==Metal || x==Plateforme) 
                                            then pers 
                                            else changeCoord (C abs (ord-1)) pers 
                                        |otherwise = pers





