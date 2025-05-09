module Garde where

import Deplacement
import Environnement
import Ecran
--import Moteur 

import Data.Map(Map)
import qualified Data.Map as Map

dist ::Integer->Integer->Integer
dist a b = abs (a-b)

-- getCoordJoueur :: Moteur -> Maybe Coord
-- getCoordJoueur moteur = do
--     env <- environnement moteur
--     let objetsMap = objets env
--     case Map.lookup (OID 1) objetsMap of
--         Just (Perso (Personnage _ coord)) -> Just coord
--         _ -> Nothing

depGardes::Personnage->Coord->Environnement->Personnage
depGardes pers@(Personnage _ (C abs ord)) cible env@(Env ecran@(Ecran _ _ cases) _ _ _) = 
    case (Map.lookup (C abs ord) cases) of
        Just x -> case x of
            Echelle -> case (Map.lookup (C abs (ord-1)) cases) of
                Nothing -> pers
                Just y -> if (y==Plateforme||y==Metal)  then depDiagonal pers cible env 
                            else depEchelle pers cible env
            Trou -> depSortTrou pers cible env
            Rail -> depHorizontal pers cible env
            _ -> case (Map.lookup (C abs (ord-1)) cases) of
                Nothing -> pers
                Just y -> if (y==Plateforme||y==Metal) then depHorizontal pers cible env
                            else enBas pers ecran
        Nothing -> pers



--Quand dans une echelle si perso principal en haut alors monter sinon descendre
depEchelle::Personnage->Coord->Environnement->Personnage
depEchelle (Personnage _ (C abs ord)) (C _ ord2) (Env ecran _ _ _) = 
    if (ord2 > ord) then enHaut (Personnage G (C abs ord)) ecran
    else if (ord2 < ord) then enBas (Personnage G (C abs ord)) ecran
    else Personnage G (C abs ord) -- Si le joueur est sur la même case, ne pas bouger



--Quand garde dans rail ou sur non libre alors aller en direction de perso
depHorizontal::Personnage->Coord->Environnement->Personnage
depHorizontal (Personnage _ (C abs ord)) (C abs2 ord2) (Env ecran _ _ _) = 
    if (abs2 > abs) then enHaut (Personnage G (C abs ord)) ecran
        else if (abs2 < abs) then enBas (Personnage G (C abs ord)) ecran
        else Personnage G (C abs ord) -- Si le joueur est sur la même case, ne pas bouger



--Quand garde dans echelle et au dessus de case non libre alors direction perso 
-- si dist x plus petite alors dep horizontal sinon depVertical
depDiagonal::Personnage->Coord->Environnement->Personnage
depDiagonal p@(Personnage _ (C abs ord)) c@(C abs2 ord2) e@(Env ecran _ _ _) = 
    if ((dist abs abs2) >= (dist ord ord2)) then depEchelle p c e 
    else depHorizontal p c e -- Si le joueur est sur la même case, ne pas bouger



--Quand garde dans un trou depuis assez longtemps il sort en direction du perso
depSortTrou::Personnage->Coord->Environnement->Personnage
depSortTrou p@(Personnage _ (C abs ord)) (C abs2 ord2) (Env ecran _ _ _) = p











{-

Tentative de mettre a jour les gardes directement ici mais pour l'instant plus simle depuis moteur
Donc potetiellement a supprimer

-}

--fmap :: (Maybe a -> b) -> Maybe a -> Maybe b
-- myfmap2 :: (Environnement -> Environnement) -> Environnement -> Environnement
-- myfmap2 f env = case f env of
--     Just newEnv -> newEnv
--     Nothing -> env

-- reflexion :: ((Map ObjetID Objet)->(Map ObjetID Objet))->Environnement-> Environnement
-- reflexion f env@(Env ecran nbObjets annuaireObj emp) = env {objets = f annuaireObj,  }
--     --traverser annuaireObj et si c'est un garde alors changer la coordonnée de l'objet

-- MoveGardesEnvironnement :: Environnement -> Environnement
-- MoveGardesEnvironnement env@(Env ecran nbObjets annuaireObj emp) = env

-- mafct :: (Objet -> Moteur -> Objet) -> (Map ObjetID Objet)-> Moteur ->(Map ObjetID Objet)
-- mafct annuaireObj m = Map.map updateGardesObj annuaireObj
    

-- updateGardesObj :: Objet -> Moteur -> Objet
-- updateGardesObj p@(Perso (Personnage G _)) m@( _ _ _ e) = Perso (depGardes p (getCoordJoueur m) e) -- Mettre à jour la coordonnée du garde
-- updateGardesObj (Perso (Personnage J c)) _ = Perso (Personnage J c) -- Ne pas modifier le personnage principal
-- updateGardesObj tresor = tresor -- Ne pas modifier les autres objets


-- updateGardesEmp ::(Map Coord ObjetID) -> (Map ObjetID Objet)-> (Map Coord ObjetID)
-- updateGardesEmp emp listeObj = 
--     case Map.lookup oldc emp of
--         Just oid -> case Map.lookup oid listeObj of
--             Just (Perso (Personnage G _)) -> let tmp = Map.delete oldc emp 
--                                              in Map.insert newC oid tmp
--             otherwise -> emp
--         Nothing -> emp
    
-- isGarde :: Objet -> Bool
-- isGarde (Perso (Personnage G _)) = True
-- isGarde _ = False
    












