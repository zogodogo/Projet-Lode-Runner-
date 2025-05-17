module Garde where

import Deplacement
import Environnement
import Ecran
--import Moteur 

import Data.Map(Map)
import qualified Data.Map as Map

dist ::Integer->Integer->Integer
dist a b = abs (a-b)


prop_pre_depGardes :: Personnage -> Coord -> Environnement -> Bool
prop_pre_depGardes p@(Personnage _ c) cible env =
  prop_inv_personnage p &&
  case Map.lookup cible (cases (ecran env)) of
    Just _ -> prop_inv_final_env7 env
    Nothing -> False


depGardes::Personnage->Coord->Environnement->Personnage
depGardes pers@(Personnage _ (C abs ord)) cible env@(Env ecran@(Ecran _ _ cases) _ _ empl) = 
    case (Map.lookup (C abs ord) cases) of
        Just x -> case x of
            Echelle -> case (Map.lookup (C abs (ord-1)) cases) of
                Nothing -> pers
                Just y -> if (y==Plateforme||y==Metal)  then depDiagonal pers cible ecran 
                            else depEchelle pers cible ecran
            (Trou _) -> depInTrou pers cible ecran
            Rail -> depHorizontal pers cible ecran
            Plateforme -> depSortTrou pers cible
            _ -> case (Map.lookup (C abs (ord-1)) cases) of
                Nothing -> pers
                Just y -> if (y==Plateforme||y==Metal) then depHorizontal pers cible ecran
                            else if (y == Echelle) then depDiagonal pers cible ecran 
                            else if (case y of Trou _->True;_->False) then if (Map.lookup (C abs (ord-1)) empl)==Nothing then enBas (Personnage (G 10) (C abs ord)) ecran else depHorizontal pers cible ecran
                            else enBas pers ecran
        Nothing -> pers


prop_post_depGardes :: Personnage -> Coord -> Environnement -> Bool
prop_post_depGardes p cible env =
  let Personnage _ c = depGardes p cible env
  in case c of
    C x y -> x >= 0 && y >= 0



prop_pre_depEchelle :: Personnage -> Coord -> Ecran -> Bool
prop_pre_depEchelle (Personnage _ c) cible e =
  Map.lookup c (cases e) == Just Echelle && prop_inv_final_ecran4 e

depEchelle :: Personnage -> Coord -> Ecran -> Personnage
depEchelle p@(Personnage _ (C abs ord)) (C abs2 ord2) ecran
  | ord2 > ord = enHaut p ecran
  | ord2 < ord = enBas p ecran
  | abs2 > abs = aDroite p ecran  -- Cible à droite
  | abs2 < abs = aGauche p ecran  -- Cible à gauche
  | otherwise = p

prop_post_depEchelle :: Personnage -> Coord -> Ecran -> Bool
prop_post_depEchelle p@(Personnage _ (C x1 y1)) cible e =
  let Personnage _ (C x2 y2) = depEchelle p cible e
  in abs (x1 - x2) <= 1 && abs (y1 - y2) <= 1


--Quand garde dans rail ou sur non libre alors aller en direction de perso
depHorizontal::Personnage->Coord->Ecran->Personnage
depHorizontal (Personnage _ (C abs ord)) (C abs2 ord2) ecran
    | abs2 > abs = aDroite (Personnage (G 0) (C abs ord)) ecran
    | abs2 < abs = aGauche (Personnage (G 0) (C abs ord)) ecran
    |otherwise = Personnage (G 0)(C abs ord) -- Si le joueur est sur la même case, ne pas bouger
    
prop_post_depHorizontal :: Personnage -> Coord -> Ecran -> Bool
prop_post_depHorizontal p@(Personnage _ (C x1 y1)) cible e =
  let Personnage _ (C x2 y2) = depHorizontal p cible e
  in abs (x1 - x2) <= 1 && y1 == y2


--Quand garde dans echelle et au dessus de case non libre alors direction perso 
-- si dist x plus petite alors dep horizontal sinon depVertical
depDiagonal::Personnage->Coord->Ecran->Personnage
depDiagonal p@(Personnage _ (C abs ord)) c@(C abs2 ord2) ecran  = 
    if ((dist abs abs2) <= (dist ord ord2)) then depEchelle p c ecran 
    else depHorizontal p c ecran -- Si le joueur est sur la même case, ne pas bouger

prop_post_depDiagonal :: Personnage -> Coord -> Ecran -> Bool
prop_post_depDiagonal (Personnage _ (C x1 y1)) cible e =
  let Personnage _ (C x2 y2) = depDiagonal (Personnage (G 0) (C x1 y1)) cible e
      dx = abs (x2 - x1)
      dy = abs (y2 - y1)
  in (dx == 0 && dy <= 1) || (dy == 0 && dx <= 1)



prop_pre_depInTrou :: Personnage -> Ecran -> Bool
prop_pre_depInTrou (Personnage _ c) e = Map.member c (cases e)

depInTrou::Personnage->Coord->Ecran->Personnage
depInTrou p@(Personnage (G tempsRestant) (C abs ord)) c ecran = case (Map.lookup (C abs ord) (cases ecran)) of
    Just (Trou _) -> if tempsRestant==1 then depSortTrou p c else Personnage (G (tempsRestant-1)) (C abs ord)
    Just Plateforme -> depSortTrou p c
    _ -> p

prop_post_depInTrou :: Personnage -> Coord -> Ecran -> Bool
prop_post_depInTrou p cible e =
  let Personnage _ (C x y) = depInTrou p cible e
  in x >= 0 && y >= 0


--Quand garde dans un trou depuis assez longtemps il sort en direction du perso
depSortTrou :: Personnage -> Coord -> Personnage
depSortTrou (Personnage t (C abs ord)) (C abs2 ord2)
    | abs2 > abs = Personnage t (C (abs + 1) (ord + 1))
    | abs2 < abs = Personnage t (C (abs - 1) (ord + 1))
    | otherwise  = Personnage t (C abs (ord + 1))

prop_post_depSortTrou :: Personnage -> Coord -> Bool
prop_post_depSortTrou (Personnage _ (C x1 y1)) cible =
  let Personnage _ (C x2 y2) = depSortTrou (Personnage (G 0) (C x1 y1)) cible
  in abs (x1 - x2) <= 1 && y2 == y1 + 1
