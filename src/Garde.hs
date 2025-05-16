module Garde where

import Deplacement
import Environnement
import Ecran
--import Moteur 

import Data.Map(Map)
import qualified Data.Map as Map

dist ::Integer->Integer->Integer
dist a b = abs (a-b)


depGardes::Personnage->Coord->Environnement->Personnage
depGardes pers@(Personnage _ (C abs ord)) cible env@(Env ecran@(Ecran _ _ cases) _ _ _) = 
    case (Map.lookup (C abs ord) cases) of
        Just x -> case x of
            Echelle -> case (Map.lookup (C abs (ord-1)) cases) of
                Nothing -> pers
                Just y -> if (y==Plateforme||y==Metal)  then depDiagonal pers cible ecran 
                            else depEchelle pers cible ecran
            (Trou _) -> depSortTrou pers cible ecran
            Rail -> depHorizontal pers cible ecran
            _ -> case (Map.lookup (C abs (ord-1)) cases) of
                Nothing -> pers
                Just y -> if (y==Plateforme||y==Metal) then depHorizontal pers cible ecran
                            else if (y == Echelle) then depDiagonal pers cible ecran 
                            else enBas pers ecran
        Nothing -> pers



--Quand dans une echelle si perso principal en haut alors monter sinon descendre
-- depEchelle::Personnage->Coord->Ecran->Personnage
-- depEchelle (Personnage _ (C abs ord)) (C _ ord2) ecran = 
--     if (ord2 > ord) then enHaut (Personnage G (C abs ord)) ecran
--     else if (ord2 < ord) then enBas (Personnage G (C abs ord)) ecran
--     else Personnage G (C abs ord) -- Si le joueur est sur la même case, ne pas bouger

depEchelle :: Personnage -> Coord -> Ecran -> Personnage
depEchelle p@(Personnage _ (C abs ord)) (C abs2 ord2) ecran
  | ord2 > ord = enHaut p ecran
  | ord2 < ord = enBas p ecran
  | abs2 > abs = aDroite p ecran  -- Cible à droite
  | abs2 < abs = aGauche p ecran  -- Cible à gauche
  | otherwise = p



--Quand garde dans rail ou sur non libre alors aller en direction de perso
depHorizontal::Personnage->Coord->Ecran->Personnage
depHorizontal (Personnage _ (C abs ord)) (C abs2 ord2) ecran = 
    if (abs2 > abs) then aDroite (Personnage G (C abs ord)) ecran
        else if (abs2 < abs) then aGauche (Personnage G (C abs ord)) ecran
        else Personnage G (C abs ord) -- Si le joueur est sur la même case, ne pas bouger



--Quand garde dans echelle et au dessus de case non libre alors direction perso 
-- si dist x plus petite alors dep horizontal sinon depVertical
depDiagonal::Personnage->Coord->Ecran->Personnage
depDiagonal p@(Personnage _ (C abs ord)) c@(C abs2 ord2) ecran  = 
    if ((dist abs abs2) >= (dist ord ord2)) then depEchelle p c ecran 
    else depHorizontal p c ecran -- Si le joueur est sur la même case, ne pas bouger



--Quand garde dans un trou depuis assez longtemps il sort en direction du perso
depSortTrou::Personnage->Coord->Ecran->Personnage
depSortTrou p@(Personnage _ (C abs ord)) (C abs2 ord2) ecran = p
